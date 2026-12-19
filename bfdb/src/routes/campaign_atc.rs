//! The campaign's military ATC on the dashboard: the transcript, kept audio
//! and live feed of the caller's own coalition's controllers (see
//! `milatc::campaign`), as the range's are on its site (`range::api`).
//!
//! Fog of war: each side's controllers keep their own board
//! (`"<instance>/blue"`, `"<instance>/red"`), and a caller only ever gets
//! their own side's. A dashboard admin may look at either with `?side=`.
//! Everything goes through `worker::hub`, so it works whether the voice
//! services run in bfdb or in the worker.

use crate::*;
use dcso3::coalition::Side;

/// Whose ATC a caller gets.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct AtcSeat {
    /// milatc's board key, `"<instance>/<side>"`.
    pub(crate) board: String,
    /// "blue" or "red".
    pub(crate) side: &'static str,
    /// May pick the side (`?side=`): a dashboard admin.
    pub(crate) can_switch: bool,
}

fn side_name(side: Side) -> &'static str {
    if side == Side::Red {
        "red"
    } else {
        "blue"
    }
}

/// The caller's coalition board. A player gets their own side whatever they
/// ask for; an admin gets `?side=` if given, else their own (or Blue).
pub(crate) async fn seat(
    query: &Q,
    session_id: Option<Uuid>,
    db: &StatsDb,
    bot_cfg: &Arc<Option<BotLinkConfig>>,
    inst: &Inst,
) -> std::result::Result<AtcSeat, Error> {
    let c = require_coalition(query, session_id, db, bot_cfg, inst).await?;
    let admin = c.session.is_admin;
    let side = if admin {
        query.get("side").and_then(|s| parse_side(s)).unwrap_or(c.side)
    } else {
        c.side
    };
    let side = side_name(side);
    Ok(AtcSeat { board: format!("{}/{side}", inst.id), side, can_switch: admin })
}

/// GET /api/atc -- the caller's side's ATC transcript: `{side, can_switch,
/// stations, lines}`. `?since=<unix ms>` returns only the lines newer than
/// that. Stations carry the field, position, name and frequency.
pub(crate) async fn api_atc(
    session_id: Option<Uuid>,
    query: Q,
    db: StatsDb,
    bot_cfg: Arc<Option<BotLinkConfig>>,
    inst: Inst,
) -> std::result::Result<impl warp::Reply, Error> {
    let s = seat(&query, session_id, &db, &bot_cfg, &inst).await?;
    let since =
        query.get("since").and_then(|v| v.trim().parse::<i64>().ok()).unwrap_or(0);
    let mut v = crate::worker::hub::atc_transcript(&s.board, since).await;
    if let Some(o) = v.as_object_mut() {
        o.insert("side".into(), serde_json::json!(s.side));
        o.insert("can_switch".into(), serde_json::json!(s.can_switch));
    }
    Ok(warp::reply::json(&v))
}

/// GET /api/atc/audio/<id> -- one kept transmission of the caller's side, as
/// WAV. Ids are looked up on the caller's own board only, so another side's
/// id is simply not found.
pub(crate) async fn api_atc_audio(
    id: u64,
    session_id: Option<Uuid>,
    query: Q,
    db: StatsDb,
    bot_cfg: Arc<Option<BotLinkConfig>>,
    inst: Inst,
) -> std::result::Result<Response, Error> {
    let s = seat(&query, session_id, &db, &bot_cfg, &inst).await?;
    match crate::worker::hub::atc_audio(&s.board, id).await {
        Some(w) => {
            let mut r = Response::new((*w).clone().into());
            let h = r.headers_mut();
            h.insert(
                warp::http::header::CONTENT_TYPE,
                warp::http::HeaderValue::from_static("audio/wav"),
            );
            // one side's radio: never from a shared cache
            h.insert(
                warp::http::header::CACHE_CONTROL,
                warp::http::HeaderValue::from_static("private, max-age=86400"),
            );
            Ok(r)
        }
        None => {
            Err(websec::not_found("that transmission's audio is no longer kept").into())
        }
    }
}

/// How often an open live feed checks its listener's side again: a new
/// round can move a pilot to the other coalition.
const RECHECK: std::time::Duration = std::time::Duration::from_secs(60);

/// GET /api/atc/live (WebSocket) -- the caller's side's frequencies as they
/// are spoken, LiveATC style: `?station=` is a station id, several
/// comma-separated, or `all`. Same frames as `/api/range/atc/live`.
#[allow(clippy::too_many_arguments)]
pub(crate) async fn api_atc_live(
    ws: warp::ws::Ws,
    ip: std::net::IpAddr,
    session_id: Option<Uuid>,
    query: Q,
    db: StatsDb,
    bot_cfg: Arc<Option<BotLinkConfig>>,
    inst: Inst,
) -> Response {
    let s = match seat(&query, session_id, &db, &bot_cfg, &inst).await {
        Ok(s) => s,
        Err(e) => return e.into_response(),
    };
    let Some(ip_slot) = websec::ws_slot(ip) else {
        return websec::ws_refused(
            warp::http::StatusCode::TOO_MANY_REQUESTS,
            "too many open connections",
        );
    };
    let Some(slot) = crate::milatc::live::Slot::take() else {
        return websec::ws_refused(
            warp::http::StatusCode::SERVICE_UNAVAILABLE,
            "too many listeners on the ATC feed",
        );
    };
    let tuned = tuned(query.get("station").map(|s| s.as_str()).unwrap_or("all"));
    ws.on_upgrade(move |socket| async move {
        let _slot = slot;
        let _ip_slot = ip_slot;
        let again = move || {
            let (query, db, bot_cfg, inst) =
                (query.clone(), db.clone(), bot_cfg.clone(), inst.clone());
            async move { seat(&query, session_id, &db, &bot_cfg, &inst).await.ok() }
        };
        live_feed(socket, s, tuned, again).await
    })
    .into_response()
}

/// The stations a listener tuned: `None` for all of them.
pub(crate) fn tuned(station: &str) -> Option<std::collections::HashSet<String>> {
    let station = station.trim();
    (!station.is_empty() && station != "all").then(|| {
        station
            .split(',')
            .map(|s| s.trim().to_string())
            .filter(|s| !s.is_empty())
            .collect()
    })
}

async fn live_feed<F, Fut>(
    ws: warp::ws::WebSocket,
    seat: AtcSeat,
    tuned: Option<std::collections::HashSet<String>>,
    again: F,
) where
    F: Fn() -> Fut,
    Fut: std::future::Future<Output = Option<AtcSeat>>,
{
    use crate::milatc::live::{self, Wire};
    use warp::ws::Message;
    let (mut sink, mut stream) = ws.split();
    let mut rx = live::subscribe(&seat.board);
    // In external mode the worker plays the feed only while bfdb asks for it.
    let keep = |board: String| {
        tokio::spawn(async move { crate::worker::hub::atc_listen(&board).await });
    };
    keep(seat.board.clone());
    // proxies close a silent socket: keep it warm between transmissions
    let mut ping = tokio::time::interval(std::time::Duration::from_secs(20));
    ping.tick().await;
    let mut recheck = tokio::time::interval(RECHECK);
    recheck.tick().await;
    loop {
        tokio::select! {
            f = rx.recv() => match f {
                Ok(f) => {
                    if tuned.as_ref().is_some_and(|t| !t.contains(f.station())) {
                        continue;
                    }
                    let m = match live::wire(&f) {
                        Wire::Text(t) => Message::text(t),
                        Wire::Binary(b) => Message::binary(b),
                    };
                    if sink.send(m).await.is_err() {
                        break;
                    }
                }
                Err(tokio::sync::broadcast::error::RecvError::Lagged(_)) => continue,
                Err(_) => break,
            },
            m = stream.next() => match m {
                Some(Ok(m)) if m.is_close() => break,
                Some(Ok(_)) => {}
                _ => break,
            },
            _ = ping.tick() => {
                keep(seat.board.clone());
                if sink.send(Message::ping(Vec::<u8>::new())).await.is_err() {
                    break;
                }
            }
            _ = recheck.tick() => {
                // Logged out, or on the other side now: this feed is not
                // theirs any more.
                if again().await.as_ref() != Some(&seat) {
                    let _ = sink.send(Message::close_with(1008u16, "coalition changed")).await;
                    break;
                }
            }
        }
    }
}

/// `/api/atc`, `/api/atc/audio/<id>` and `/api/atc/live`, as one boxed filter
/// (GETs and the WebSocket only).
pub(crate) fn routes(
    db: StatsDb,
    bot_cfg: Arc<Option<BotLinkConfig>>,
) -> warp::filters::BoxedFilter<(Response,)> {
    let transcript = warp::path!("api" / "atc")
        .and(warp::get())
        .and(extract_session_cookie())
        .and(warp::query::<Q>())
        .and(with_db(db.clone()))
        .and(with_bot_link_cfg(bot_cfg.clone()))
        .and(with_instance(db.clone()))
        .then(api_atc)
        .map(warp::Reply::into_response);
    let audio = warp::path!("api" / "atc" / "audio" / u64)
        .and(warp::get())
        .and(extract_session_cookie())
        .and(warp::query::<Q>())
        .and(with_db(db.clone()))
        .and(with_bot_link_cfg(bot_cfg.clone()))
        .and(with_instance(db.clone()))
        .then(api_atc_audio)
        .map(warp::Reply::into_response);
    let live = warp::path!("api" / "atc" / "live")
        .and(websec::ws_limited())
        .and(extract_session_cookie())
        .and(warp::query::<Q>())
        .and(with_db(db.clone()))
        .and(with_bot_link_cfg(bot_cfg))
        .and(with_instance(db))
        .then(api_atc_live);
    // the WebSocket first: a plain GET of /api/atc/live is not a transcript
    live.or(transcript).unify().or(audio).unify().boxed()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn tuning() {
        assert!(tuned("all").is_none());
        assert!(tuned("").is_none());
        let t = tuned("3:tower, 3:ground,,").unwrap();
        assert_eq!(t.len(), 2);
        assert!(t.contains("3:tower") && t.contains("3:ground"));
    }
}
