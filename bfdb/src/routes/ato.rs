//! The ATO tab: sorties with flight callsigns for the voice GCI
//! (`crate::ato`). Locked to the caller's coalition like the Planner.

use crate::*;

/// Sortie saves per Discord user.
pub(crate) static ATO_WRITES: std::sync::LazyLock<
    websec::RateLimiter<std::string::String>,
> = std::sync::LazyLock::new(|| {
    websec::RateLimiter::new(
        60,
        std::time::Duration::from_secs(600),
        std::time::Duration::from_secs(300),
    )
});

/// Saves check for clashes against every sortie and then write: one at a
/// time, so two saves can't both pass the check.
static ATO_SAVE: std::sync::Mutex<()> = std::sync::Mutex::new(());

fn caller_ucid(c: &Caller) -> Option<std::string::String> {
    c.ucid().map(|u| u.to_string())
}

pub(crate) fn sortie_json(s: &ato::Stored, c: &Caller) -> serde_json::Value {
    let me = caller_ucid(c);
    let position = me
        .as_deref()
        .and_then(|u| s.sortie.members.iter().find(|m| m.ucid == u))
        .map(|m| m.position);
    serde_json::json!({
        "id":       s.id.to_string(),
        "side":     s.side,
        "by_name":  s.by_name,
        "created":  s.created.to_rfc3339(),
        "updated":  s.updated.to_rfc3339(),
        "mine":     c.session.is_admin || s.by == c.session.discord_id,
        "position": position,
        "sortie":   s.sortie,
        "dtc":      s.dtc,
        "drafted_by": s.drafted_by,
        "cycle":    s.cycle,
        "coop_paid": s.coop_paid.len(),
        "log":      s.log,
        "report":   s.report,
        "seats":    if s.sortie.open {
            ato::MAX_MEMBERS.saturating_sub(s.sortie.members.len())
        } else {
            0
        },
    })
}

/// May the caller share the flight's cartridge: its maker, a pilot in it,
/// or an admin.
fn may_share(s: &ato::Stored, c: &Caller) -> bool {
    c.session.is_admin
        || s.by == c.session.discord_id
        || caller_ucid(c).is_some_and(|u| s.sortie.members.iter().any(|m| m.ucid == u))
}

#[derive(Deserialize)]
pub(crate) struct DtcPutBody {
    pub(crate) id: std::string::String,
    #[serde(default)]
    pub(crate) filename: std::string::String,
    pub(crate) text: std::string::String,
}

/// POST /api/ato/dtc {id, filename, text} -- attach the flight's cartridge,
/// or replace it with a newer one (customised in DCS and uploaded again).
pub(crate) async fn api_ato_dtc_put(
    session_id: Option<Uuid>,
    query: std::collections::HashMap<std::string::String, std::string::String>,
    body: DtcPutBody,
    db: StatsDb,
    bot_cfg: Arc<Option<BotLinkConfig>>,
    inst: Inst,
) -> std::result::Result<impl warp::Reply, Error> {
    let c = require_coalition(&query, session_id, &db, &bot_cfg, &inst).await?;
    if !c.session.is_admin && !ATO_WRITES.hit(&c.session.discord_id) {
        return Err(websec::too_many("too many uploads; wait a few minutes").into());
    }
    let checked = ato::check_dtc(&body.filename, &body.text)
        .map_err(|e| websec::bad_request(e.to_string()))?;
    let s = task::block_in_place(|| -> std::result::Result<ato::Stored, Error> {
        let _one = ATO_SAVE.lock().unwrap_or_else(|e| e.into_inner());
        let mut s = sortie_for_caller(&db, &inst, &c, &body.id)?;
        if !may_share(&s, &c) {
            return Err(websec::forbidden(
                "only the flight's pilots and the pilot who made it can share its cartridge",
            )
            .into());
        }
        let by_name = c
            .ucid()
            .and_then(|u| db.pilot_name(u))
            .unwrap_or_else(|| c.session.username.clone());
        let now = chrono::Utc::now();
        s.dtc = Some(ato::DtcMeta {
            filename: checked.filename.clone(),
            aircraft: checked.aircraft.clone(),
            terrain: checked.terrain.clone(),
            bytes: checked.text.len(),
            by_name,
            at: now,
        });
        s.updated = now;
        db.ato().put_dtc(&inst.id, &s.id, &checked.text)?;
        db.ato().put(&inst.id, &s)?;
        Ok(s)
    })?;
    Ok(warp::reply::json(&sortie_json(&s, &c)))
}

/// GET /api/ato/dtc/{id} -- the flight's cartridge, {filename, text}, for
/// anyone on its side.
pub(crate) async fn api_ato_dtc_get(
    id: std::string::String,
    session_id: Option<Uuid>,
    query: std::collections::HashMap<std::string::String, std::string::String>,
    db: StatsDb,
    bot_cfg: Arc<Option<BotLinkConfig>>,
    inst: Inst,
) -> std::result::Result<impl warp::Reply, Error> {
    let c = require_coalition(&query, session_id, &db, &bot_cfg, &inst).await?;
    let s = sortie_for_caller(&db, &inst, &c, &id)?;
    let (Some(meta), Some(text)) =
        (s.dtc, task::block_in_place(|| db.ato().get_dtc(&inst.id, &s.id))?)
    else {
        return Err(websec::not_found("this flight has no cartridge").into());
    };
    Ok(warp::reply::json(&serde_json::json!({ "filename": meta.filename, "text": text })))
}

/// POST /api/ato/dtc/delete {id} -- take the cartridge off the flight.
pub(crate) async fn api_ato_dtc_delete(
    session_id: Option<Uuid>,
    query: std::collections::HashMap<std::string::String, std::string::String>,
    body: IntelDeleteBody,
    db: StatsDb,
    bot_cfg: Arc<Option<BotLinkConfig>>,
    inst: Inst,
) -> std::result::Result<impl warp::Reply, Error> {
    let c = require_coalition(&query, session_id, &db, &bot_cfg, &inst).await?;
    let s = task::block_in_place(|| -> std::result::Result<ato::Stored, Error> {
        let _one = ATO_SAVE.lock().unwrap_or_else(|e| e.into_inner());
        let mut s = sortie_for_caller(&db, &inst, &c, &body.id)?;
        if !may_share(&s, &c) {
            return Err(websec::forbidden(
                "only the flight's pilots and the pilot who made it can remove its cartridge",
            )
            .into());
        }
        s.dtc = None;
        s.updated = chrono::Utc::now();
        db.ato().delete_dtc(&inst.id, &s.id)?;
        db.ato().put(&inst.id, &s)?;
        Ok(s)
    })?;
    Ok(warp::reply::json(&sortie_json(&s, &c)))
}

fn sortie_for_caller(
    db: &StatsDb,
    inst: &InstanceState,
    c: &Caller,
    id: &str,
) -> std::result::Result<ato::Stored, Error> {
    let id: Uuid = id.parse().map_err(|e| websec::bad_request(format!("bad id: {e}")))?;
    let s = task::block_in_place(|| db.ato().get(&inst.id, &id))?
        .ok_or_else(|| websec::not_found("sortie not found"))?;
    if !c.god_mode && s.side != side_name(c.side) {
        return Err(websec::not_found("sortie not found").into());
    }
    Ok(s)
}

/// The engine's HQ view for `side` ("blue"/"red"), at most 30 s old: the
/// ATO list asks on every refresh, so viewers share one engine call. None
/// when the engine doesn't answer (or has no HQ).
async fn hq_view(db: &StatsDb, inst: &Inst, side: &str) -> Option<serde_json::Value> {
    use netidx::publisher::Value;
    type Cache = std::collections::HashMap<
        (std::string::String, std::string::String),
        (std::time::Instant, serde_json::Value),
    >;
    static CACHE: std::sync::LazyLock<std::sync::Mutex<Cache>> =
        std::sync::LazyLock::new(Default::default);
    let key = (inst.id.to_string(), side.to_string());
    if let Some((at, v)) = CACHE.lock().unwrap_or_else(|e| e.into_inner()).get(&key) {
        if at.elapsed() < std::time::Duration::from_secs(30) {
            return Some(v.clone());
        }
    }
    let args = vec![
        ("side", Value::from(side.to_string())),
        ("ucid", Value::from(std::string::String::new())),
    ];
    let raw = tokio::time::timeout(
        std::time::Duration::from_secs(10),
        call_engine_rpc_str(db, inst, "query-hq", args),
    )
    .await
    .ok()?
    .ok()?;
    let v: serde_json::Value = serde_json::from_str(&raw).ok()?;
    CACHE
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .insert(key, (std::time::Instant::now(), v.clone()));
    Some(v)
}

/// GET /api/ato -- the caller's coalition's sorties by start time, and the
/// callsign the GCI calls the caller by right now, if any.
pub(crate) async fn api_ato_list(
    session_id: Option<Uuid>,
    query: std::collections::HashMap<std::string::String, std::string::String>,
    db: StatsDb,
    bot_cfg: Arc<Option<BotLinkConfig>>,
    inst: Inst,
) -> std::result::Result<impl warp::Reply, Error> {
    let c = require_coalition(&query, session_id, &db, &bot_cfg, &inst).await?;
    let side = side_name(c.side);
    let now = chrono::Utc::now();
    let all = task::block_in_place(|| db.ato().list(&inst.id, Some(side)))?;
    let callsign = c.ucid().and_then(|u| ato::live_callsigns(&all, side, now).remove(u));
    let mut sorties: Vec<_> = all
        .iter()
        // finished ones stay listed for a few hours, then drop off the tab
        .filter(|s| s.sortie.end + chrono::Duration::hours(6) > now)
        .map(|s| sortie_json(s, &c))
        .collect();
    // the HQ's AI air ops fly in the same frag
    let arg = if side == "Red" { "red" } else { "blue" };
    if let Some(hq) = hq_view(&db, &inst, arg).await {
        sorties.extend(crate::ato_ai::ai_flights(&hq, side, now));
    }
    Ok(warp::reply::json(&serde_json::json!({
        "side": side,
        "ucid": caller_ucid(&c),
        "callsign": callsign,
        "sorties": sorties,
    })))
}

#[derive(Deserialize)]
pub(crate) struct SortieSaveBody {
    /// Absent to create a sortie, set to change one the caller made.
    pub(crate) id: Option<std::string::String>,
    pub(crate) sortie: ato::Sortie,
}

/// POST /api/ato {id?, sortie} -- create a sortie, or change one (its
/// creator or an admin). Fixed to the side it was made on.
pub(crate) async fn api_ato_save(
    session_id: Option<Uuid>,
    query: std::collections::HashMap<std::string::String, std::string::String>,
    body: SortieSaveBody,
    db: StatsDb,
    bot_cfg: Arc<Option<BotLinkConfig>>,
    inst: Inst,
) -> std::result::Result<impl warp::Reply, Error> {
    let c = require_coalition(&query, session_id, &db, &bot_cfg, &inst).await?;
    if !c.session.is_admin && !ATO_WRITES.hit(&c.session.discord_id) {
        return Err(websec::too_many("too many sortie saves; wait a few minutes").into());
    }
    let now = chrono::Utc::now();
    let mut sortie = ato::validate(body.sortie, now)
        .map_err(|e| websec::bad_request(e.to_string()))?;
    // Names come from bfdb's own records: a pilot has to have flown here.
    for m in &mut sortie.members {
        let u: dcso3::net::Ucid =
            m.ucid.parse().map_err(|_| websec::bad_request("unknown pilot"))?;
        m.name = task::block_in_place(|| db.pilot_name(&u)).ok_or_else(|| {
            websec::bad_request("one of those pilots hasn't flown on this server")
        })?;
    }
    if let Some(pid) = sortie.plan_id {
        let p = task::block_in_place(|| db.flight_plans().get(&inst.id, &pid))?;
        if !p.is_some_and(|p| p.side == side_name(c.side)) {
            return Err(websec::bad_request(
                "that flight plan isn't one of your coalition's",
            )
            .into());
        }
    }
    let stored = task::block_in_place(|| -> std::result::Result<ato::Stored, Error> {
        let _one = ATO_SAVE.lock().unwrap_or_else(|e| e.into_inner());
        let stored = match &body.id {
            Some(id) => {
                let mut s = sortie_for_caller(&db, &inst, &c, id)?;
                if !c.session.is_admin && s.by != c.session.discord_id {
                    return Err(websec::forbidden(
                        "only the pilot who made this sortie or an admin can change it",
                    )
                    .into());
                }
                // the Cell's route stays the flight's default, whatever was sent
                s.sortie =
                    ato::Sortie { default_plan_id: s.sortie.default_plan_id, ..sortie };
                s.updated = now;
                s
            }
            None => {
                let side = side_name(c.side);
                db.ato()
                    .check_quota(&inst.id, side, &c.session.discord_id, now)
                    .map_err(|e| websec::bad_request(e.to_string()))?;
                ato::Stored {
                    id: Uuid::new_v4(),
                    side: side.into(),
                    by: c.session.discord_id.clone(),
                    by_name: c
                        .ucid()
                        .and_then(|u| db.pilot_name(u))
                        .unwrap_or_else(|| c.session.username.clone()),
                    created: now,
                    updated: now,
                    sortie,
                    dtc: None,
                    drafted_by: None,
                    coop_paid: vec![],
                    log: Default::default(),
                    report: None,
                    seen: None,
                    handed_to_ai: None,
                    cycle: None,
                }
            }
        };
        let all = db.ato().list(&inst.id, None)?;
        if let Some(why) = ato::conflict(&stored, &all) {
            return Err(websec::bad_request(why).into());
        }
        // The Cell's routes of flights gone off the ATO go with them; a
        // pilot's own plans stay theirs.
        for old in db.ato().prune(&inst.id, now)? {
            for pid in
                [old.sortie.plan_id, old.sortie.default_plan_id].into_iter().flatten()
            {
                if db
                    .flight_plans()
                    .get(&inst.id, &pid)?
                    .is_some_and(|p| p.by == crate::ato_gen::BY)
                {
                    db.flight_plans().delete(&inst.id, &pid)?;
                }
            }
        }
        db.ato().put(&inst.id, &stored)?;
        Ok(stored)
    })?;
    Ok(warp::reply::json(&sortie_json(&stored, &c)))
}

/// POST /api/ato/delete {id} -- remove a sortie (its creator or an admin).
pub(crate) async fn api_ato_delete(
    session_id: Option<Uuid>,
    query: std::collections::HashMap<std::string::String, std::string::String>,
    body: IntelDeleteBody,
    db: StatsDb,
    bot_cfg: Arc<Option<BotLinkConfig>>,
    inst: Inst,
) -> std::result::Result<impl warp::Reply, Error> {
    let c = require_coalition(&query, session_id, &db, &bot_cfg, &inst).await?;
    let s = sortie_for_caller(&db, &inst, &c, &body.id)?;
    if !c.god_mode && !c.session.is_admin && s.by != c.session.discord_id {
        return Err(websec::forbidden(
            "only the pilot who made this sortie or an admin can delete it",
        )
        .into());
    }
    task::block_in_place(|| db.ato().delete(&inst.id, &s.id))?;
    Ok(warp::reply::json(&serde_json::json!({"ok": true})))
}

/// POST /api/ato/leave {id} -- take yourself out of a sortie someone put you
/// in. The last pilot out takes the sortie with them.
pub(crate) async fn api_ato_leave(
    session_id: Option<Uuid>,
    query: std::collections::HashMap<std::string::String, std::string::String>,
    body: IntelDeleteBody,
    db: StatsDb,
    bot_cfg: Arc<Option<BotLinkConfig>>,
    inst: Inst,
) -> std::result::Result<impl warp::Reply, Error> {
    let c = require_coalition(&query, session_id, &db, &bot_cfg, &inst).await?;
    let me = caller_ucid(&c)
        .ok_or_else(|| websec::bad_request("you aren't in that sortie"))?;
    task::block_in_place(|| -> std::result::Result<(), Error> {
        let _one = ATO_SAVE.lock().unwrap_or_else(|e| e.into_inner());
        let mut s = sortie_for_caller(&db, &inst, &c, &body.id)?;
        let before = s.sortie.members.len();
        s.sortie.members.retain(|m| m.ucid != me);
        if s.sortie.members.len() == before {
            return Err(websec::bad_request("you aren't in that sortie").into());
        }
        // an open flight stays up for someone else to claim
        if s.sortie.members.is_empty() && !s.sortie.open {
            db.ato().delete(&inst.id, &s.id)?;
        } else {
            s.updated = chrono::Utc::now();
            db.ato().put(&inst.id, &s)?;
        }
        Ok(())
    })?;
    Ok(warp::reply::json(&serde_json::json!({"ok": true})))
}

/// POST /api/ato/claim {id} -- take the first free seat in an open flight on
/// your side. Claiming one nobody is in yet makes it yours to change.
pub(crate) async fn api_ato_claim(
    session_id: Option<Uuid>,
    query: std::collections::HashMap<std::string::String, std::string::String>,
    body: IntelDeleteBody,
    db: StatsDb,
    bot_cfg: Arc<Option<BotLinkConfig>>,
    inst: Inst,
) -> std::result::Result<impl warp::Reply, Error> {
    let c = require_coalition(&query, session_id, &db, &bot_cfg, &inst).await?;
    if !c.session.is_admin && !ATO_WRITES.hit(&c.session.discord_id) {
        return Err(websec::too_many("too many changes; wait a few minutes").into());
    }
    let ucid = c.ucid().ok_or_else(|| {
        websec::bad_request("link your DCS pilot to your Discord account to claim a seat")
    })?;
    let name = task::block_in_place(|| db.pilot_name(ucid))
        .ok_or_else(|| websec::bad_request("you haven't flown on this server yet"))?;
    let me = ucid.to_string();
    let s = task::block_in_place(|| -> std::result::Result<ato::Stored, Error> {
        let _one = ATO_SAVE.lock().unwrap_or_else(|e| e.into_inner());
        let mut s = sortie_for_caller(&db, &inst, &c, &body.id)?;
        let now = chrono::Utc::now();
        let drafted = s.by == crate::ato_gen::BY;
        ato::claim(&mut s, &me, &name, &c.session.discord_id, &name, now)
            .map_err(|e| websec::bad_request(e.to_string()))?;
        let all = db.ato().list(&inst.id, None)?;
        if let Some(why) = ato::conflict(&s, &all) {
            return Err(websec::bad_request(why).into());
        }
        // Taking over a flight the cell drafted takes its route too, so the
        // new lead can change it in the Planner. A flight that keeps the
        // Cell's route as its default leaves it the Cell's: the Planner
        // changes a copy, and "Default plan" can go back to it.
        if let (true, Some(pid)) = (
            drafted && s.by != crate::ato_gen::BY && s.sortie.default_plan_id.is_none(),
            s.sortie.plan_id,
        ) {
            if let Some(mut p) = db.flight_plans().get(&inst.id, &pid)? {
                if p.by == crate::ato_gen::BY {
                    p.by = s.by.clone();
                    p.by_name = s.by_name.clone();
                    p.updated = now;
                    db.flight_plans().put(&inst.id, &p)?;
                }
            }
        }
        db.ato().put(&inst.id, &s)?;
        Ok(s)
    })?;
    Ok(warp::reply::json(&sortie_json(&s, &c)))
}

/// POST /api/ato/checkin {id} -- a pilot in the flight says they are on
/// their way: the package sees it on the ATO.
pub(crate) async fn api_ato_checkin(
    session_id: Option<Uuid>,
    query: std::collections::HashMap<std::string::String, std::string::String>,
    body: IntelDeleteBody,
    db: StatsDb,
    bot_cfg: Arc<Option<BotLinkConfig>>,
    inst: Inst,
) -> std::result::Result<impl warp::Reply, Error> {
    let c = require_coalition(&query, session_id, &db, &bot_cfg, &inst).await?;
    if !c.session.is_admin && !ATO_WRITES.hit(&c.session.discord_id) {
        return Err(websec::too_many("too many changes; wait a few minutes").into());
    }
    let me = caller_ucid(&c).ok_or_else(|| {
        websec::bad_request("link your DCS pilot to your Discord account to check in")
    })?;
    let s = task::block_in_place(|| -> std::result::Result<ato::Stored, Error> {
        let _one = ATO_SAVE.lock().unwrap_or_else(|e| e.into_inner());
        let mut s = sortie_for_caller(&db, &inst, &c, &body.id)?;
        ato::check_in(&mut s, &me, chrono::Utc::now())
            .map_err(|e| websec::bad_request(e.to_string()))?;
        db.ato().put(&inst.id, &s)?;
        Ok(s)
    })?;
    Ok(warp::reply::json(&sortie_json(&s, &c)))
}

/// Follow every live flight on `inst`, once a minute: where its pilots are
/// comes from the engine (`query-player`), its objective from
/// `query-objective`. That keeps each flight's log ([`ato::track`]), pays
/// the co-op bonus ([`ato::coop_due`], through `add-points`) and, once a
/// window has closed, files the flight's mission report ([`ato::report`]).
pub(crate) async fn coop_poller(db: StatsDb, inst: Inst) {
    use netidx::publisher::Value;
    let mut tick = tokio::time::interval(std::time::Duration::from_secs(60));
    tick.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Delay);
    // When each pilot was last paid; lost on a restart, which only shortens
    // one cooldown.
    let mut last_paid: std::collections::HashMap<
        std::string::String,
        chrono::DateTime<chrono::Utc>,
    > = Default::default();
    let cooldown = chrono::Duration::minutes(ato::COOP_COOLDOWN_MIN);
    loop {
        tick.tick().await;
        let now = chrono::Utc::now();
        last_paid.retain(|_, at| now - *at < cooldown);
        let all = match task::block_in_place(|| db.ato().list(&inst.id, None)) {
            Ok(all) => all,
            Err(e) => {
                log::warn!("[{}] ato tracker: reading sorties: {e:#}", inst.id);
                continue;
            }
        };
        file_reports(&db, &inst, &all, now);
        let live: Vec<&ato::Stored> = all
            .iter()
            .filter(|s| s.sortie.is_live(now) && !s.sortie.members.is_empty())
            .collect();
        if live.is_empty() {
            continue;
        }
        let mut fixes: std::collections::HashMap<std::string::String, ato::Fix> =
            Default::default();
        for m in live.iter().flat_map(|s| s.sortie.members.iter()) {
            if fixes.contains_key(&m.ucid) {
                continue;
            }
            let args = vec![("player", Value::from(m.ucid.clone()))];
            let Ok(json) = call_engine_rpc_str(&db, &inst, "query-player", args).await
            else {
                continue;
            };
            let Ok(v) = serde_json::from_str::<serde_json::Value>(&json) else {
                continue;
            };
            let pos = v["position"]
                .as_array()
                .and_then(|a| Some((a.first()?.as_f64()?, a.get(1)?.as_f64()?)));
            let in_air = v["in_air"].as_bool().unwrap_or(false);
            fixes.insert(m.ucid.clone(), ato::Fix { in_air, pos });
        }
        // each objective once a tick
        let mut targets: std::collections::HashMap<
            std::string::String,
            Option<(f64, f64)>,
        > = Default::default();
        let mut states: std::collections::HashMap<std::string::String, ato::TargetState> =
            Default::default();
        for s in &live {
            let Some(l) = &s.sortie.link else { continue };
            if l.objective.is_empty() || targets.contains_key(&l.objective) {
                continue;
            }
            let args = vec![("name", Value::from(l.objective.clone()))];
            let v = match call_engine_rpc_str(&db, &inst, "query-objective", args).await {
                Ok(json) => serde_json::from_str::<serde_json::Value>(&json).ok(),
                Err(_) => None,
            };
            let target = v.as_ref().and_then(|v| {
                let a = v["pos"].as_array()?;
                Some((a.first()?.as_f64()?, a.get(1)?.as_f64()?))
            });
            if let Some(st) =
                v.as_ref().and_then(|v| ato::TargetState::from_engine(v, now))
            {
                states.insert(l.objective.clone(), st);
            }
            targets.insert(l.objective.clone(), target);
        }
        let target_of = |s: &ato::Stored| {
            s.sortie
                .link
                .as_ref()
                .and_then(|l| targets.get(&l.objective).copied().flatten())
        };
        let state_of = |s: &ato::Stored| {
            s.sortie.link.as_ref().and_then(|l| states.get(&l.objective))
        };
        // a flight's log, and the target as it stood when it got there
        let step = |s: &mut ato::Stored| {
            let moved = ato::track(s, &fixes, target_of(s), now);
            let seen = state_of(s).is_some_and(|st| ato::note_seen(s, st));
            moved || seen
        };
        for s in &live {
            let mut probe = (*s).clone();
            if !step(&mut probe) {
                continue;
            }
            let r = task::block_in_place(|| -> anyhow::Result<()> {
                let _one = ATO_SAVE.lock().unwrap_or_else(|e| e.into_inner());
                let Some(mut fresh) = db.ato().get(&inst.id, &s.id)? else {
                    return Ok(());
                };
                if step(&mut fresh) {
                    db.ato().put(&inst.id, &fresh)?;
                }
                Ok(())
            });
            if let Err(e) = r {
                log::warn!("[{}] ato tracker: logging {}: {e:#}", inst.id, s.id);
            }
        }
        for ((side, task_id), objective, flights) in ato::live_packages(&all, now) {
            let Some(target) = targets.get(&objective).copied().flatten() else {
                continue;
            };
            for (id, ucid) in ato::coop_due(&flights, &fixes, target) {
                if last_paid.contains_key(&ucid) {
                    continue;
                }
                // marked paid first: a lost reply costs a pilot the bonus,
                // never pays it twice
                let marked = task::block_in_place(
                    || -> anyhow::Result<Option<std::string::String>> {
                        let _one = ATO_SAVE.lock().unwrap_or_else(|e| e.into_inner());
                        let Some(mut s) = db.ato().get(&inst.id, &id)? else {
                            return Ok(None);
                        };
                        if s.coop_paid.contains(&ucid) {
                            return Ok(None);
                        }
                        s.coop_paid.push(ucid.clone());
                        db.ato().put(&inst.id, &s)?;
                        let what = s
                            .sortie
                            .link
                            .as_ref()
                            .map(|l| l.title.clone())
                            .unwrap_or_else(|| task_id.clone());
                        Ok(Some(format!("package co-op, {} ({what})", s.sortie.flight())))
                    },
                );
                let reason = match marked {
                    Ok(Some(r)) => r,
                    Ok(None) => continue,
                    Err(e) => {
                        log::warn!("[{}] ato co-op: marking {id} paid: {e:#}", inst.id);
                        continue;
                    }
                };
                let args = vec![
                    ("player", Value::from(ucid.clone())),
                    ("amount", Value::I32(ato::COOP_BONUS_POINTS)),
                    ("reason", Value::from(reason.clone())),
                ];
                last_paid.insert(ucid.clone(), now);
                match call_engine_rpc_str(&db, &inst, "add-points", args).await {
                    Ok(_) => log::info!(
                        "[{}] ato co-op: {ucid} ({side}) +{} for {reason}",
                        inst.id,
                        ato::COOP_BONUS_POINTS
                    ),
                    Err(e) => log::warn!(
                        "[{}] ato co-op: add-points for {ucid} failed: {}",
                        inst.id,
                        e.0
                    ),
                }
            }
        }
    }
}

/// Write the mission report of every flight in `all` whose window has
/// closed ([`ato::report_due`]).
fn file_reports(
    db: &StatsDb,
    inst: &Inst,
    all: &[ato::Stored],
    now: chrono::DateTime<chrono::Utc>,
) {
    let due: Vec<&ato::Stored> = all.iter().filter(|s| ato::report_due(s, now)).collect();
    // filed reports still waiting on their package's BDA flight
    let bda: Vec<(uuid::Uuid, ato::Bda)> = all
        .iter()
        .filter(|s| s.report.as_ref().is_some_and(|r| r.bda.is_none()))
        .filter_map(|s| Some((s.id, ato::bda_for(s, all)?)))
        .collect();
    // filed reports still inside the time photos of their target count
    let photo_due: Vec<&ato::Stored> = all
        .iter()
        .filter(|s| {
            s.report.is_some()
                && s.sortie.link.is_some()
                && now <= s.sortie.end + chrono::Duration::hours(ato::PHOTO_AFTER_H)
        })
        .collect();
    if due.is_empty() && bda.is_empty() && photo_due.is_empty() {
        return;
    }
    let r = task::block_in_place(|| -> anyhow::Result<usize> {
        // the instance's captures this round and last
        let mut captures = vec![];
        for (_, rid, _) in db.latest_rounds_for(&inst.id)?.iter().take(2) {
            for c in db.recent_captures(*rid, 2_000)? {
                captures.push((
                    c.time,
                    c.objective_name,
                    http::side_name(c.side).to_string(),
                ));
            }
        }
        // the round's placed recon photos, for the BDA imagery
        let photos: Vec<(
            uuid::Uuid,
            std::string::String,
            std::string::String,
            chrono::DateTime<chrono::Utc>,
            f64,
            f64,
        )> = if due.is_empty() && photo_due.is_empty() {
            vec![]
        } else {
            match db.latest_rounds_for(&inst.id)?.iter().find(|(_, _, r)| r.end.is_none())
            {
                Some((_, rid, _)) => db
                    .intel_list(*rid, None)?
                    .into_iter()
                    .filter(|(_, c)| c.placed)
                    .map(|(id, c)| {
                        (
                            id,
                            http::side_name(c.side).to_string(),
                            c.uploaded_by_name,
                            c.captured_at.unwrap_or(c.uploaded_at),
                            c.lat,
                            c.lon,
                        )
                    })
                    .collect(),
                None => vec![],
            }
        };
        let since = |s: &ato::Stored| {
            s.seen.as_ref().map(|t| t.at).or(s.report.as_ref().and_then(|r| r.on_target))
        };
        let mut flown: std::collections::HashMap<std::string::String, Vec<ato::Flown>> =
            Default::default();
        for m in due.iter().flat_map(|s| s.sortie.members.iter()) {
            if flown.contains_key(&m.ucid) {
                continue;
            }
            let Ok(u) = m.ucid.parse::<dcso3::net::Ucid>() else {
                continue;
            };
            let v = db
                .pilot_sortie_stats(&u)?
                .into_iter()
                .map(|f| ato::Flown {
                    takeoff: f.takeoff,
                    outcome: f.outcome.to_string(),
                    aircraft: f.aircraft,
                    air_kills: f.air_kills,
                    ground_kills: f.ground_kills,
                })
                .collect();
            flown.insert(m.ucid.clone(), v);
        }
        let _one = ATO_SAVE.lock().unwrap_or_else(|e| e.into_inner());
        let mut n = 0;
        for s in &due {
            let Some(mut fresh) = db.ato().get(&inst.id, &s.id)? else { continue };
            if !ato::report_due(&fresh, now) {
                continue;
            }
            let mut r = ato::report(&fresh, &flown, &captures, now);
            r.bda = ato::bda_for(&fresh, all);
            r.photos = ato::bda_photos(&fresh, since(&fresh), &photos);
            fresh.report = Some(r);
            db.ato().put(&inst.id, &fresh)?;
            n += 1;
        }
        for s in &photo_due {
            let got = ato::bda_photos(s, since(s), &photos);
            if s.report.as_ref().is_some_and(|r| r.photos == got) {
                continue;
            }
            let Some(mut fresh) = db.ato().get(&inst.id, &s.id)? else { continue };
            let Some(r) = fresh.report.as_mut() else { continue };
            if r.photos != got {
                r.photos = got;
                db.ato().put(&inst.id, &fresh)?;
            }
        }
        for (id, b) in &bda {
            let Some(mut fresh) = db.ato().get(&inst.id, id)? else { continue };
            let Some(r) = fresh.report.as_mut() else { continue };
            if r.bda.is_none() {
                r.bda = Some(b.clone());
                db.ato().put(&inst.id, &fresh)?;
            }
        }
        Ok(n)
    });
    match r {
        Ok(0) => (),
        Ok(n) => log::info!("[{}] ato: filed {n} mission report(s)", inst.id),
        Err(e) => log::warn!("[{}] ato: filing mission reports: {e:#}", inst.id),
    }
}

/// The Cell's flights whose window opened with nobody in them go to the
/// HQ's AI (`ato_gen::handoffs`): one `hq-command` request per package and
/// kind, on the admin channel, and the HQ's answer kept on each flight.
async fn hand_to_ai(
    db: &StatsDb,
    inst: &Inst,
    side: &'static str,
    arg: &str,
    rep: &bfprotocols::situation::SituationReport,
    now: chrono::DateTime<chrono::Utc>,
) {
    use crate::ato_gen;
    use netidx::publisher::Value;
    let all = match task::block_in_place(|| db.ato().list(&inst.id, Some(side))) {
        Ok(all) => all,
        Err(_) => return,
    };
    let reqs = ato_gen::handoffs(&all, side, rep, now);
    if reqs.is_empty() {
        return;
    }
    // objective names to the engine's ids
    let live = crate::engine::engine_objectives(db, inst).await;
    let Some(list) = live.as_ref().as_ref().ok().and_then(|j| {
        serde_json::from_str::<Vec<bfprotocols::api::ObjectiveInfo>>(j).ok()
    }) else {
        return;
    };
    let ids: std::collections::HashMap<std::string::String, u64> =
        list.into_iter().map(|o| (o.name.to_string(), o.id.inner() as u64)).collect();
    for r in reqs {
        let Some(id) = ids.get(&r.objective) else { continue };
        let cmd = serde_json::json!({
            "kind": "request", "request": r.request, "objective": id, "flight": r.flight,
        })
        .to_string();
        let reply = call_engine_rpc_str(
            db,
            inst,
            "hq-command",
            vec![
                ("side", Value::from(arg.to_string())),
                ("ucid", Value::from("")),
                ("cmd", Value::from(cmd)),
            ],
        )
        .await;
        let (ok, message) = match reply {
            Ok(raw) => {
                let v: serde_json::Value = serde_json::from_str(&raw).unwrap_or_default();
                (
                    v["ok"].as_bool().unwrap_or(false),
                    v["message"].as_str().unwrap_or("").to_string(),
                )
            }
            // the engine is busy or away: try again next tick
            Err(_) => continue,
        };
        let h = ato::Handoff { at: now, ok, message };
        let res = task::block_in_place(|| -> anyhow::Result<()> {
            let _one = ATO_SAVE.lock().unwrap_or_else(|e| e.into_inner());
            for fid in &r.flights {
                let Some(mut fresh) = db.ato().get(&inst.id, fid)? else { continue };
                if fresh.handed_to_ai.is_none() && fresh.sortie.members.is_empty() {
                    fresh.handed_to_ai = Some(h.clone());
                    db.ato().put(&inst.id, &fresh)?;
                }
            }
            Ok(())
        });
        match res {
            Ok(()) => log::info!(
                "[{}] ato cell: {} handed to the {side} HQ ({}): {}",
                inst.id,
                r.flight,
                r.request,
                h.message
            ),
            Err(e) => log::warn!(
                "[{}] ato cell: handing {} to the AI: {e:#}",
                inst.id,
                r.flight
            ),
        }
    }
}

/// The Air Tasking Cell (`crate::ato_gen`): every five minutes, draft each
/// side's ATO for the periods due from the engine's situation report, and
/// take away the drafted flights nobody claimed once they lapse.
/// Each side's objective map from the Cell's last situation report, for the
/// F10 picture's kill boxes and front axis (`ato::map`).
static LAST_MAP: std::sync::LazyLock<
    std::sync::Mutex<
        std::collections::HashMap<
            (std::string::String, &'static str),
            Vec<bfprotocols::situation::MapObjective>,
        >,
    >,
> = std::sync::LazyLock::new(Default::default);

/// Push the ATO's picture onto the F10 map every minute: flight routes near
/// their window, CAP stations and kill boxes, each for its own coalition.
async fn ato_map_pusher(db: StatsDb, inst: Inst) {
    use dcso3::coalition::Side;
    use netidx::publisher::Value;
    let mut tick = tokio::time::interval(std::time::Duration::from_secs(60));
    tick.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Delay);
    loop {
        tick.tick().await;
        let now = chrono::Utc::now();
        let payload = task::block_in_place(|| -> anyhow::Result<std::string::String> {
            let flights = db.ato().list(&inst.id, None)?;
            let plans = db.flight_plans().list(&inst.id, None)?;
            let by_id: std::collections::HashMap<_, _> =
                plans.iter().map(|p| (p.id, &p.plan)).collect();
            let maps = LAST_MAP.lock().unwrap_or_else(|e| e.into_inner()).clone();
            let mut marks = Vec::new();
            for (side, name) in [(Side::Blue, "Blue"), (Side::Red, "Red")] {
                let map = maps
                    .get(&(inst.id.to_string(), name))
                    .map(Vec::as_slice)
                    .unwrap_or_default();
                marks.extend(ato::map::marks(side, &flights, &by_id, map, now));
            }
            Ok(serde_json::json!({ "marks": marks }).to_string())
        });
        let payload = match payload {
            Ok(p) => p,
            Err(e) => {
                log::warn!("[{}] ato-marks: building the picture: {e:#}", inst.id);
                continue;
            }
        };
        let _ = tokio::time::timeout(
            std::time::Duration::from_secs(5),
            call_engine_rpc_str(
                &db,
                &inst,
                "ato-marks",
                vec![("data", Value::from(payload))],
            ),
        )
        .await;
    }
}

pub(crate) async fn ato_cell(db: StatsDb, inst: Inst) {
    use crate::ato_gen;
    use netidx::publisher::Value;
    tokio::spawn(ato_map_pusher(db.clone(), inst.clone()));
    let mut tick = tokio::time::interval(std::time::Duration::from_secs(300));
    tick.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Delay);
    // (side, period) drafted this run, so a flight deleted by hand stays gone
    let mut drafted: std::collections::HashSet<(
        &'static str,
        chrono::DateTime<chrono::Utc>,
    )> = Default::default();
    loop {
        tick.tick().await;
        for (side, arg) in [("Blue", "blue"), ("Red", "red")] {
            let now = chrono::Utc::now();
            let raw = match tokio::time::timeout(
                std::time::Duration::from_secs(15),
                call_engine_rpc_str(
                    &db,
                    &inst,
                    "query-situation",
                    vec![("side", Value::from(arg))],
                ),
            )
            .await
            {
                Ok(Ok(raw)) => raw,
                // engine down or between missions: try again next tick
                _ => continue,
            };
            let mut rep: bfprotocols::situation::SituationReport =
                match serde_json::from_str(&raw) {
                    Ok(r) => r,
                    Err(e) => {
                        log::warn!("[{}] ato cell: situation for {side}: {e}", inst.id);
                        continue;
                    }
                };
            if rep.map.is_empty() {
                continue;
            }
            LAST_MAP
                .lock()
                .unwrap_or_else(|e| e.into_inner())
                .insert((inst.id.to_string(), side), rep.map.clone());
            // The HQ's strategy decides what the Cell drafts first: its main
            // effort, then what it defends; nothing on what it avoids.
            let hq = hq_view(&db, &inst, arg).await;
            if let Some(hq) = &hq {
                let d = crate::ato_ai::directive(hq);
                let keys: Vec<(std::string::String, std::string::String)> = rep
                    .tasking
                    .iter()
                    .map(|t| {
                        let kind = serde_json::to_value(t.kind)
                            .ok()
                            .and_then(|v| v.as_str().map(std::string::String::from))
                            .unwrap_or_default();
                        (kind, t.objective.clone().unwrap_or_default())
                    })
                    .collect();
                let order = crate::ato_ai::order_tasks(&keys, &d);
                let tasks = std::mem::take(&mut rep.tasking);
                rep.tasking = order.into_iter().map(|i| tasks[i].clone()).collect();
            }
            // what lapsed
            let res = task::block_in_place(|| -> anyhow::Result<usize> {
                let _one = ATO_SAVE.lock().unwrap_or_else(|e| e.into_inner());
                let all = db.ato().list(&inst.id, Some(side))?;
                let gone = ato_gen::lapsed(&all, side, &rep, now);
                for (id, plan) in &gone {
                    db.ato().delete(&inst.id, id)?;
                    if let Some(pid) = plan {
                        if db
                            .flight_plans()
                            .get(&inst.id, pid)?
                            .is_some_and(|p| p.by == ato_gen::BY)
                        {
                            db.flight_plans().delete(&inst.id, pid)?;
                        }
                    }
                }
                Ok(gone.len())
            });
            match res {
                Ok(0) => (),
                Ok(n) => log::info!(
                    "[{}] ato cell: {n} unclaimed {side} flight(s) lapsed",
                    inst.id
                ),
                Err(e) => {
                    log::warn!("[{}] ato cell: lapsing {side} flights: {e:#}", inst.id)
                }
            }
            hand_to_ai(&db, &inst, side, arg, &rep, now).await;
            for period in ato_gen::periods_due(now) {
                if drafted.contains(&(side, period)) {
                    continue;
                }
                let all = match task::block_in_place(|| db.ato().list(&inst.id, None)) {
                    Ok(all) => all,
                    Err(e) => {
                        log::warn!("[{}] ato cell: reading sorties: {e:#}", inst.id);
                        continue;
                    }
                };
                if all.iter().any(|s| s.side == side && s.cycle == Some(period)) {
                    drafted.insert((side, period));
                    continue;
                }
                let usage = task::block_in_place(|| {
                    let rounds = db.latest_rounds_for(&inst.id).ok()?;
                    let (_, rid, _) = rounds.iter().find(|(_, _, r)| r.end.is_none())?;
                    db.aircraft_usage(*rid).ok()
                })
                .unwrap_or_default();
                let mut out = ato_gen::draft(&rep, side, period, now, &all, &usage);
                if out.is_empty() {
                    // nothing to task yet: look again next tick
                    continue;
                }
                {
                    let mut plans: Vec<_> =
                        out.iter_mut().map(|d| &mut d.plan.plan).collect();
                    ato_gen::fill_ground(&mut plans).await;
                }
                let res = task::block_in_place(|| -> anyhow::Result<bool> {
                    let _one = ATO_SAVE.lock().unwrap_or_else(|e| e.into_inner());
                    let all = db.ato().list(&inst.id, Some(side))?;
                    if all.iter().any(|s| s.cycle == Some(period)) {
                        return Ok(false);
                    }
                    let plans = db.flight_plans().list(&inst.id, Some(side))?;
                    if all.len() + out.len() > ato::MAX_PER_SIDE
                        || plans.len() + out.len() > crate::flightplans::MAX_PER_SIDE
                    {
                        anyhow::bail!("the side's ATO or plan list is full")
                    }
                    for d in &out {
                        db.flight_plans().put(&inst.id, &d.plan)?;
                        db.ato().put(&inst.id, &d.sortie)?;
                    }
                    Ok(true)
                });
                drafted.insert((side, period));
                match res {
                    Ok(true) => log::info!(
                        "[{}] ato cell: ATO {} for {side}: {} flight(s)",
                        inst.id,
                        ato_gen::serial(period),
                        out.len()
                    ),
                    Ok(false) => (),
                    Err(e) => log::warn!("[{}] ato cell: ATO for {side}: {e:#}", inst.id),
                }
            }
        }
    }
}

/// The ATO's routes, boxed: built here rather than in `build_routes`.
pub(crate) fn routes(
    db: StatsDb,
    bot_cfg: Arc<Option<BotLinkConfig>>,
) -> warp::filters::BoxedFilter<(Response,)> {
    type Q = std::collections::HashMap<std::string::String, std::string::String>;
    // warp::path! takes a type as one name, not a path.
    type Id = std::string::String;
    let list = warp::path!("api" / "ato")
        .and(warp::get())
        .and(extract_session_cookie())
        .and(warp::query::<Q>())
        .and(with_db(db.clone()))
        .and(with_bot_link_cfg(bot_cfg.clone()))
        .and(with_instance(db.clone()))
        .then(api_ato_list)
        .map(warp::Reply::into_response);
    let save = warp::path!("api" / "ato")
        .and(warp::post())
        .and(extract_session_cookie())
        .and(warp::query::<Q>())
        .and(warp::body::content_length_limit(JSON_BODY_LIMIT))
        .and(warp::body::json::<SortieSaveBody>())
        .and(with_db(db.clone()))
        .and(with_bot_link_cfg(bot_cfg.clone()))
        .and(with_instance(db.clone()))
        .then(api_ato_save)
        .map(warp::Reply::into_response);
    let delete = warp::path!("api" / "ato" / "delete")
        .and(warp::post())
        .and(extract_session_cookie())
        .and(warp::query::<Q>())
        .and(warp::body::content_length_limit(JSON_BODY_LIMIT))
        .and(warp::body::json::<IntelDeleteBody>())
        .and(with_db(db.clone()))
        .and(with_bot_link_cfg(bot_cfg.clone()))
        .and(with_instance(db.clone()))
        .then(api_ato_delete)
        .map(warp::Reply::into_response);
    let leave = warp::path!("api" / "ato" / "leave")
        .and(warp::post())
        .and(extract_session_cookie())
        .and(warp::query::<Q>())
        .and(warp::body::content_length_limit(JSON_BODY_LIMIT))
        .and(warp::body::json::<IntelDeleteBody>())
        .and(with_db(db.clone()))
        .and(with_bot_link_cfg(bot_cfg.clone()))
        .and(with_instance(db.clone()))
        .then(api_ato_leave)
        .map(warp::Reply::into_response);
    let claim = warp::path!("api" / "ato" / "claim")
        .and(warp::post())
        .and(extract_session_cookie())
        .and(warp::query::<Q>())
        .and(warp::body::content_length_limit(JSON_BODY_LIMIT))
        .and(warp::body::json::<IntelDeleteBody>())
        .and(with_db(db.clone()))
        .and(with_bot_link_cfg(bot_cfg.clone()))
        .and(with_instance(db.clone()))
        .then(api_ato_claim)
        .map(warp::Reply::into_response);
    let checkin = warp::path!("api" / "ato" / "checkin")
        .and(warp::post())
        .and(extract_session_cookie())
        .and(warp::query::<Q>())
        .and(warp::body::content_length_limit(JSON_BODY_LIMIT))
        .and(warp::body::json::<IntelDeleteBody>())
        .and(with_db(db.clone()))
        .and(with_bot_link_cfg(bot_cfg.clone()))
        .and(with_instance(db.clone()))
        .then(api_ato_checkin)
        .map(warp::Reply::into_response);
    let dtc_put = warp::path!("api" / "ato" / "dtc")
        .and(warp::post())
        .and(extract_session_cookie())
        .and(warp::query::<Q>())
        // JSON-escaped (every newline is two bytes), so room for that too
        .and(warp::body::content_length_limit(ato::MAX_DTC_UPLOAD_BYTES as u64 * 2))
        .and(warp::body::json::<DtcPutBody>())
        .and(with_db(db.clone()))
        .and(with_bot_link_cfg(bot_cfg.clone()))
        .and(with_instance(db.clone()))
        .then(api_ato_dtc_put)
        .map(warp::Reply::into_response);
    let dtc_get = warp::path!("api" / "ato" / "dtc" / Id)
        .and(warp::get())
        .and(extract_session_cookie())
        .and(warp::query::<Q>())
        .and(with_db(db.clone()))
        .and(with_bot_link_cfg(bot_cfg.clone()))
        .and(with_instance(db.clone()))
        .then(api_ato_dtc_get)
        .map(warp::Reply::into_response);
    let dtc_delete = warp::path!("api" / "ato" / "dtc" / "delete")
        .and(warp::post())
        .and(extract_session_cookie())
        .and(warp::query::<Q>())
        .and(warp::body::content_length_limit(JSON_BODY_LIMIT))
        .and(warp::body::json::<IntelDeleteBody>())
        .and(with_db(db.clone()))
        .and(with_bot_link_cfg(bot_cfg))
        .and(with_instance(db))
        .then(api_ato_dtc_delete)
        .map(warp::Reply::into_response);
    let cartridge = dtc_delete.or(dtc_put).unify().or(dtc_get).unify().boxed();
    list.or(save)
        .unify()
        .or(delete)
        .unify()
        .or(leave)
        .unify()
        .or(claim)
        .unify()
        .or(checkin)
        .unify()
        .or(cartridge)
        .unify()
        .boxed()
}
