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
    let sorties: Vec<_> = all
        .iter()
        // finished ones stay listed for a few hours, then drop off the tab
        .filter(|s| s.sortie.end + chrono::Duration::hours(6) > now)
        .map(|s| sortie_json(s, &c))
        .collect();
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
                s.sortie = sortie;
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
                }
            }
        };
        let all = db.ato().list(&inst.id, None)?;
        if let Some(why) = ato::conflict(&stored, &all) {
            return Err(websec::bad_request(why).into());
        }
        db.ato().prune(&inst.id, now)?;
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
        if s.sortie.members.is_empty() {
            db.ato().delete(&inst.id, &s.id)?;
        } else {
            s.updated = chrono::Utc::now();
            db.ato().put(&inst.id, &s)?;
        }
        Ok(())
    })?;
    Ok(warp::reply::json(&serde_json::json!({"ok": true})))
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
        .or(cartridge)
        .unify()
        .boxed()
}
