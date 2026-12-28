//! One sign-in for every Vector Strike site, and sessions that stay alive
//! while they are used.
//!
//! Two cookies carry a session id:
//!
//! * `session` -- host-only, this bfdb's own. What every bfdb set before, and
//!   what a bfdb without `--cookie-domain` still sets.
//! * `shared_session` -- set by the *auth home* (the campaign bfdb, started
//!   with `--cookie-domain vectorstrike.org`) on the parent domain, so the
//!   browser also sends it to every other `*.vectorstrike.org` host.
//!
//! A bfdb started with `--auth-peer https://api.vectorstrike.org` (the range
//! box) keeps its own logins in `session`, and accepts a `shared_session` it
//! does not know by asking the auth home's `/api/auth/me` who it belongs to.
//! The answer is kept as a *mirror* session under the same id (stored hashed,
//! like every session) for [`MIRROR_SECS`], then asked again, so a logout or a
//! revoke at the home reaches the peer within that time. A mirror is always a
//! plain player: admin rights come only from a login on the box itself.
//!
//! Player sessions slide: `/api/auth/me` and `/api/range/me` push the expiry
//! back to [`PLAYER_SESSION_SECS`] from now (at most once a day), so anyone
//! who visits at least that often stays signed in. Admin sessions keep their
//! fixed 12 hours, since their roles are read only at login.

use crate::db::{SessionData, StatsDb};
use std::{
    collections::HashMap,
    sync::{Mutex, OnceLock},
    time::{Duration, Instant},
};
use uuid::Uuid;

/// Cookie names. See the module docs.
pub(crate) const OWN: &str = "session";
pub(crate) const SHARED: &str = "shared_session";

/// A player session lasts this long after the last visit.
pub(crate) const PLAYER_SESSION_SECS: i64 = 30 * 24 * 3600;
/// ... and is pushed back at most this often (each push is a db write and a
/// Set-Cookie).
const RENEW_EVERY_SECS: i64 = 24 * 3600;
/// How long a peer trusts the auth home's answer before asking again.
const MIRROR_SECS: i64 = 3600;
/// A shared cookie the home said nothing about is not asked about again for
/// this long.
const REJECT_SECS: u64 = 300;
/// After the home failed to answer, no lookups at all for this long: a page
/// load fires a dozen requests, and each would otherwise wait out a timeout.
const PEER_DOWN_SECS: u64 = 30;
/// Bound on the remembered rejections.
const MAX_REJECTED: usize = 10_000;

struct Cfg {
    /// Parent domain for the shared cookie, e.g. `vectorstrike.org`.
    domain: Option<String>,
    /// The auth home's base URL, without a trailing slash. Set on peers only.
    peer: Option<String>,
    db: Option<StatsDb>,
    /// --cors-origin given: cookies are SameSite=None; Secure.
    cross_origin: bool,
}

static CFG: OnceLock<Cfg> = OnceLock::new();

fn cfg() -> Option<&'static Cfg> {
    CFG.get()
}

/// Checks `--cookie-domain`: a bare registrable domain the API host sits
/// under. Returns it lower-cased, without a leading dot.
pub(crate) fn parse_domain(raw: &str, public_api_url: &str) -> anyhow::Result<String> {
    let d = raw.trim().trim_start_matches('.').to_ascii_lowercase();
    if d.is_empty()
        || !d.contains('.')
        || !d.chars().all(|c| c.is_ascii_alphanumeric() || c == '-' || c == '.')
    {
        anyhow::bail!(
            "--cookie-domain {raw:?}: give a bare domain like vectorstrike.org"
        );
    }
    let host = public_api_url
        .split("://")
        .nth(1)
        .unwrap_or(public_api_url)
        .split(['/', ':'])
        .next()
        .unwrap_or("")
        .to_ascii_lowercase();
    if host != d && !host.ends_with(&format!(".{d}")) {
        anyhow::bail!(
            "--cookie-domain {d} does not contain this API's host {host:?} \
             (--public-api-url); browsers would refuse the cookie"
        );
    }
    Ok(d)
}

/// Checks `--auth-peer`: https, or plain http to this machine (for testing).
pub(crate) fn parse_peer(raw: &str) -> anyhow::Result<String> {
    let p = raw.trim().trim_end_matches('/').to_string();
    let local =
        ["http://127.0.0.1", "http://localhost", "http://[::1]"].iter().any(|l| {
            p == *l || p.starts_with(&format!("{l}:")) || p.starts_with(&format!("{l}/"))
        });
    if !(p.starts_with("https://") || local) {
        anyhow::bail!(
            "--auth-peer {raw:?}: must be an https:// URL (or http to localhost)"
        );
    }
    Ok(p)
}

/// Called once at startup. Without it (tests, an unconfigured bfdb) both
/// cookies are read as this bfdb's own and only `session` is ever set.
pub(crate) fn configure(
    domain: Option<String>,
    peer: Option<String>,
    db: StatsDb,
    cross_origin: bool,
) {
    match (&domain, &peer) {
        (Some(d), None) => log::info!(
            "shared login: this bfdb is the auth home; logins set {SHARED} on .{d}"
        ),
        (_, Some(p)) => log::info!(
            "shared login: accepting {SHARED} from {p} (mirrored as player sessions for {MIRROR_SECS}s)"
        ),
        (None, None) => {}
    }
    let _ = CFG.set(Cfg { domain, peer, db: Some(db), cross_origin });
}

/// Whether cookies are cross-origin (for handlers not handed the flag).
pub(crate) fn cross_origin() -> bool {
    cfg().is_some_and(|c| c.cross_origin)
}

/// The ids in a `Cookie:` header: (`session`, `shared_session`).
pub(crate) fn parse(header: &str) -> (Option<Uuid>, Option<Uuid>) {
    let mut own = None;
    let mut shared = None;
    for part in header.split(';') {
        let part = part.trim();
        if let Some(v) = part.strip_prefix("session=") {
            own = own.or_else(|| v.parse().ok());
        } else if let Some(v) = part.strip_prefix("shared_session=") {
            shared = shared.or_else(|| v.parse().ok());
        }
    }
    (own, shared)
}

/// Whether a `Cookie:` header carries either session cookie (for the CSRF
/// policy: either one is an ambient credential).
pub(crate) fn has_cookie(header: &str) -> bool {
    header
        .split(';')
        .map(str::trim)
        .any(|p| p.starts_with("session=") || p.starts_with("shared_session="))
}

/// The session id a request carries, or `None`. On a peer this may ask the
/// auth home (see the module docs); everywhere else it only parses.
pub(crate) async fn resolve(header: &str) -> Option<Uuid> {
    let (own, shared) = parse(header);
    let Some(c) = cfg().filter(|c| c.peer.is_some()) else {
        return own.or(shared);
    };
    let db = c.db.as_ref()?;
    if let Some(id) = own {
        // A range login wins over the shared one -- unless it has ended, when
        // the shared one still counts.
        let live = tokio::task::block_in_place(|| db.get_session(id)).ok().flatten();
        if live.is_some() || shared.is_none() {
            return Some(id);
        }
    }
    mirror(c, db, shared?).await
}

#[derive(Default)]
struct PeerState {
    rejected: HashMap<Uuid, Instant>,
    down_until: Option<Instant>,
}

static PEER: Mutex<Option<PeerState>> = Mutex::new(None);
/// One lookup at a time: a page load sends many requests with the same new
/// cookie, and only the first should reach the auth home.
static LOOKUP: tokio::sync::Mutex<()> = tokio::sync::Mutex::const_new(());

fn peer_state<R>(f: impl FnOnce(&mut PeerState) -> R) -> R {
    let mut g = PEER.lock().unwrap_or_else(|e| e.into_inner());
    f(g.get_or_insert_with(PeerState::default))
}

async fn mirror(c: &Cfg, db: &StatsDb, id: Uuid) -> Option<Uuid> {
    let have = || tokio::task::block_in_place(|| db.get_session(id)).ok().flatten();
    if have().is_some() {
        return Some(id);
    }
    let now = Instant::now();
    let skip = peer_state(|s| {
        s.down_until.is_some_and(|t| now < t)
            || s.rejected.get(&id).is_some_and(|t| now < *t)
    });
    if skip {
        return None;
    }
    let _one = LOOKUP.lock().await;
    if have().is_some() {
        return Some(id);
    }
    let peer = c.peer.as_deref()?;
    match ask_home(peer, id).await {
        Ok(Some(user)) => {
            let data = SessionData {
                discord_id: user.discord_id,
                username: user.username,
                avatar: user.avatar,
                is_admin: false,
                expires: chrono::Utc::now() + chrono::Duration::seconds(MIRROR_SECS),
                roles: 0,
            };
            match tokio::task::block_in_place(|| db.create_session(id, data)) {
                Ok(()) => Some(id),
                Err(e) => {
                    log::warn!("shared login: storing a mirrored session: {e:#}");
                    None
                }
            }
        }
        Ok(None) => {
            peer_state(|s| {
                if s.rejected.len() >= MAX_REJECTED {
                    s.rejected.retain(|_, t| now < *t);
                    if s.rejected.len() >= MAX_REJECTED {
                        s.rejected.clear();
                    }
                }
                s.rejected.insert(id, now + Duration::from_secs(REJECT_SECS));
            });
            None
        }
        Err(e) => {
            log::warn!("shared login: {peer} did not answer ({e:#}); retrying in {PEER_DOWN_SECS}s");
            peer_state(|s| {
                s.down_until = Some(now + Duration::from_secs(PEER_DOWN_SECS))
            });
            None
        }
    }
}

#[derive(serde::Deserialize)]
struct HomeUser {
    discord_id: String,
    username: String,
    avatar: Option<String>,
}

#[derive(serde::Deserialize)]
struct HomeMe {
    user: Option<HomeUser>,
}

/// Who the auth home says `id` is. `Ok(None)`: nobody (or a local admin
/// login, which is a machine credential for that box only).
async fn ask_home(peer: &str, id: Uuid) -> anyhow::Result<Option<HomeUser>> {
    let res = crate::botlink::http_client()
        .get(format!("{peer}/api/auth/me"))
        .header("cookie", format!("{SHARED}={id}"))
        .send()
        .await?
        .error_for_status()?;
    let me: HomeMe = res.json().await?;
    Ok(me
        .user
        .filter(|u| !u.discord_id.is_empty() && !u.discord_id.starts_with("local:")))
}

fn attrs(cross_origin: bool) -> &'static str {
    crate::routes::auth::session_cookie_attrs(cross_origin)
}

/// The Set-Cookie for a session this bfdb issues: the shared cookie on the
/// auth home, `session` everywhere else.
pub(crate) fn issue(id: Uuid, max_age: i64, cross_origin: bool) -> Vec<String> {
    let a = attrs(cross_origin);
    match cfg().filter(|c| c.peer.is_none()).and_then(|c| c.domain.as_deref()) {
        Some(d) => vec![
            format!(
                "{SHARED}={id}; Domain={d}; Path=/; HttpOnly; {a}; Max-Age={max_age}"
            ),
            // The host-only cookie of an earlier login would otherwise be
            // read first.
            format!("{OWN}=; Path=/; HttpOnly; {a}; Max-Age=0"),
        ],
        None => vec![format!("{OWN}={id}; Path=/; HttpOnly; {a}; Max-Age={max_age}")],
    }
}

/// The host-only `session` cookie, whatever the configuration: the local
/// password login, a credential for this box alone.
pub(crate) fn issue_own(id: Uuid, max_age: i64, cross_origin: bool) -> String {
    format!("{OWN}={id}; Path=/; HttpOnly; {}; Max-Age={max_age}", attrs(cross_origin))
}

/// Set-Cookies ending every session cookie this bfdb can see. Signing out on
/// any site signs the browser out of all of them.
pub(crate) fn clear(cross_origin: bool) -> Vec<String> {
    let a = attrs(cross_origin);
    let mut v = vec![format!("{OWN}=; Path=/; HttpOnly; {a}; Max-Age=0")];
    if let Some(d) = cfg().and_then(|c| c.domain.as_deref()) {
        v.push(format!("{SHARED}=; Domain={d}; Path=/; HttpOnly; {a}; Max-Age=0"));
    }
    v
}

/// What to do with a session seen at a `/me` endpoint.
#[derive(Debug, PartialEq, Eq)]
pub(crate) enum Renewal {
    /// Leave it.
    Keep,
    /// Re-send the cookie with this Max-Age; `extend` also pushes the stored
    /// expiry to that far from now.
    Reissue { max_age: i64, extend: bool },
}

/// The sliding-session rule, for a session read from `header`.
pub(crate) fn renewal(
    header: &str,
    id: Uuid,
    s: &SessionData,
    now: chrono::DateTime<chrono::Utc>,
) -> Renewal {
    let (own, shared) = parse(header);
    let c = cfg();
    let peer = c.is_some_and(|c| c.peer.is_some());
    let home_domain = c.filter(|c| c.peer.is_none()).and_then(|c| c.domain.as_deref());
    let via_own = own == Some(id);
    let via_shared = !via_own && shared == Some(id);
    // A mirror belongs to the auth home, which renews it there.
    if peer && via_shared {
        return Renewal::Keep;
    }
    let left = (s.expires - now).num_seconds().max(0);
    let player = !s.is_admin && s.roles == 0 && !s.discord_id.starts_with("local:");
    let extend = player && left < PLAYER_SESSION_SECS - RENEW_EVERY_SECS;
    // On the auth home, a session still in the old host-only cookie moves to
    // the shared one.
    let migrate = home_domain.is_some() && via_own && !s.discord_id.starts_with("local:");
    match (extend, migrate) {
        (true, _) => Renewal::Reissue { max_age: PLAYER_SESSION_SECS, extend: true },
        (false, true) if left > 0 => Renewal::Reissue { max_age: left, extend: false },
        _ => Renewal::Keep,
    }
}

/// Applies [`renewal`]: stores the new expiry and returns the Set-Cookies.
/// Failures only cost the renewal.
pub(crate) fn renew(
    db: &StatsDb,
    header: Option<&str>,
    id: Uuid,
    s: &SessionData,
    cross_origin: bool,
) -> Vec<String> {
    let now = chrono::Utc::now();
    match renewal(header.unwrap_or(""), id, s, now) {
        Renewal::Keep => Vec::new(),
        Renewal::Reissue { max_age, extend } => {
            if extend {
                let mut s = s.clone();
                s.expires = now + chrono::Duration::seconds(max_age);
                if let Err(e) = tokio::task::block_in_place(|| db.create_session(id, s)) {
                    log::warn!("renewing a session: {e:#}");
                    return Vec::new();
                }
            }
            issue(id, max_age, cross_origin)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn session(admin: bool, left_secs: i64) -> SessionData {
        SessionData {
            discord_id: "123".into(),
            username: "u".into(),
            avatar: None,
            is_admin: admin,
            expires: chrono::Utc::now() + chrono::Duration::seconds(left_secs),
            roles: if admin { crate::admin::Role::ALL } else { 0 },
        }
    }

    #[test]
    fn parses_both_cookies() {
        let a = Uuid::new_v4();
        let b = Uuid::new_v4();
        let h = format!("theme=dark; shared_session={b}; session={a}");
        assert_eq!(parse(&h), (Some(a), Some(b)));
        assert_eq!(parse("session=nope"), (None, None));
        // "shared_session=" must not be read as "session=".
        assert_eq!(parse(&format!("shared_session={b}")), (None, Some(b)));
        assert!(has_cookie(&format!("x=1; shared_session={b}")));
        assert!(!has_cookie("x=1; mysession=2"));
    }

    #[test]
    fn players_slide_admins_do_not() {
        let id = Uuid::new_v4();
        let h = format!("session={id}");
        let now = chrono::Utc::now();
        // A fresh player session is left alone; one more than a day old slides.
        assert_eq!(
            renewal(&h, id, &session(false, PLAYER_SESSION_SECS - 60), now),
            Renewal::Keep
        );
        assert_eq!(
            renewal(&h, id, &session(false, 7 * 24 * 3600), now),
            Renewal::Reissue { max_age: PLAYER_SESSION_SECS, extend: true }
        );
        // Admins keep their fixed lifetime.
        assert_eq!(renewal(&h, id, &session(true, 3600), now), Renewal::Keep);
    }

    #[test]
    fn checks_flags() {
        assert_eq!(
            parse_domain(".VectorStrike.org", "https://api.vectorstrike.org").unwrap(),
            "vectorstrike.org"
        );
        assert!(parse_domain("vectorstrike.org", "https://api.example.com").is_err());
        assert!(parse_domain("org", "https://api.vectorstrike.org").is_err());
        assert!(parse_domain("https://vectorstrike.org", "https://api.vectorstrike.org")
            .is_err());
        assert_eq!(
            parse_peer("https://api.vectorstrike.org/").unwrap(),
            "https://api.vectorstrike.org"
        );
        assert!(parse_peer("http://localhost:8880").is_ok());
        assert!(parse_peer("http://api.vectorstrike.org").is_err());
        assert!(parse_peer("http://localhost.evil.com").is_err());
    }
}
