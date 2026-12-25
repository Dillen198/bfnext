//! Multi-instance registry.
//!
//! One bfdb process can front several DCS server instances running on the same
//! machine. Everything that used to be a single `--base` / `--stats-jsonl` /
//! `--engine-config` / UDP-export-port becomes a per-instance record here, and
//! every live-engine query, ingestion loop and round in the DB is tagged with
//! the `InstanceId` it belongs to.
//!
//! Configured with `--instances <file.json>`:
//!
//! ```json
//! {
//!   "default": "vs1",
//!   "instances": [
//!     { "id": "vs1", "label": "Vector Strike #1",
//!       "base": "/local/fowl/vs1",
//!       "stats_jsonl": "C:/.../DCS.vectorstrike_1/Logs/stats.jsonl",
//!       "stats_dir":   "C:/.../DCS.vectorstrike_1/Logs/stats",
//!       "engine_config": "C:/.../DCS.vectorstrike_1/ODFv2_CFG",
//!       "export_port": 42001, "srs_url": "http://127.0.0.1:5002",
//!       "dcs_server_name": "[VS] Vector Strike #1" },
//!     { "id": "vs2", "label": "Vector Strike #2",
//!       "base": "/local/fowl/vs2",
//!       "stats_jsonl": "C:/.../DCS.vectorstrike_2/Logs/stats.jsonl",
//!       "stats_dir":   "C:/.../DCS.vectorstrike_2/Logs/stats",
//!       "engine_config": "C:/.../DCS.vectorstrike_2/ODFv2_CFG",
//!       "export_port": 42002, "srs_url": "http://127.0.0.1:5003",
//!       "dcs_server_name": "[VS] Vector Strike #2" }
//!   ]
//! }
//! ```
//!
//! Without `--instances`, the legacy single-server flags synthesize exactly one
//! instance whose id is [`DEFAULT_INSTANCE`] -- so an existing deployment (and
//! its existing Sled DB, whose rounds carry no instance tag) keeps working
//! unchanged. See `deploy/multi-instance.md`.
use anyhow::{bail, Context, Result};
use netidx::path::Path as NetidxPath;
use serde_derive::{Deserialize, Serialize};
use std::{
    collections::HashSet,
    path::{Path, PathBuf},
    sync::Arc,
};

/// The instance id assumed for data written before multi-instance support, and
/// for a bfdb started with the legacy single-server flags. Rounds in the DB
/// with no `round_instance` entry are treated as belonging to this instance.
pub(crate) const DEFAULT_INSTANCE: &str = "default";

/// Default UDP port the DCS `Export.lua` feed arrives on. Historically
/// hardcoded; now the default for the first instance only -- every additional
/// instance must pick its own (and set the matching `BF_PORT` in its copy of
/// `scripts/Export.lua`).
pub(crate) const DEFAULT_EXPORT_PORT: u16 = 42001;

pub(crate) type InstanceId = Arc<str>;

/// Static, startup-time description of one DCS server instance.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct InstanceCfg {
    /// Stable, short, URL-safe key (`?instance=<id>`). Never change it once a
    /// campaign has run under it -- rounds in the DB are tagged with this.
    pub id: String,
    /// Human-readable name for the dashboard's instance selector. Falls back
    /// to `id`.
    #[serde(default)]
    pub label: Option<String>,
    /// `netidx_base` from this instance's engine CFG. bflib publishes under
    /// `<base>/<sortie>`; two instances MUST NOT share a base.
    #[serde(default)]
    pub base: Option<NetidxPath>,
    /// The netidx client config (`client.json`) to reach this instance's
    /// engine through, when it publishes via a different resolver from the
    /// rest -- a DCS server on another PC running its own resolver. Unset, the
    /// instance shares bfdb's default client config.
    #[serde(default)]
    pub netidx_config: Option<PathBuf>,
    /// Mutual TLS for this instance's netidx connection (deploy/
    /// netidx-tls.md): bfdb's certificate and the resolver's name, applied
    /// over `netidx_config` (or over the default config, replacing
    /// `--netidx-tls` for this instance). Unset, an instance with its own
    /// `netidx_config` uses it as written, and one on the default config
    /// follows `--netidx-tls`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub netidx_tls: Option<fowlbg::netidx::Tls>,
    /// Starting guess for the sortie (netidx path segment) this instance's
    /// bflib publishes under. Leave it unset.
    ///
    /// bfdb asks the netidx resolver what actually exists under `base` and
    /// uses that; this is only what it points at until the first answer
    /// arrives, and a value that disagrees is logged and ignored. It is NOT a
    /// display name -- that is `label`.
    #[serde(default)]
    pub sortie: Option<String>,
    /// This instance's `Logs/stats.jsonl`.
    #[serde(default)]
    pub stats_jsonl: Option<PathBuf>,
    /// This instance's `Logs/stats` netidx-archive directory.
    #[serde(default)]
    pub stats_dir: Option<PathBuf>,
    /// UDP port this instance's `Export.lua` sends live unit positions to.
    #[serde(default)]
    pub export_port: Option<u16>,
    /// This instance's engine CFG json, for the admin config editor.
    #[serde(default)]
    pub engine_config: Option<PathBuf>,
    /// SRS client list (URL to proxy, or a local CLIENT_EXPORT_FILE_PATH).
    #[serde(default)]
    pub srs_url: Option<String>,
    /// Live GCI config json for this instance. Each instance needs its own
    /// (its own SRS port, frequencies and callsigns).
    #[serde(default)]
    pub gci_config: Option<PathBuf>,
    /// The DCSServerBot server name this instance corresponds to. Purely
    /// informational to bfdb; the fowlengine plugin uses it to map a Discord
    /// command on a given DCS server to the right `?instance=`.
    #[serde(default)]
    pub dcs_server_name: Option<String>,
    /// What the two sides are called in the war diary.
    ///
    /// Per instance rather than per bfdb, because the belligerents are a
    /// property of the campaign, not of the server process: one instance can
    /// be running a modern coalition war and another the 2008 Caucasus.
    ///
    /// These are an *override*. Left unset, the diary works out who the two
    /// sides are from the ground they started the campaign holding: the
    /// objectives' own coordinates say which real country each one stands in
    /// (see `geo.rs`), so a side holding Incirlik and Adana is Turkey and one
    /// holding Aleppo is Syria, with no configuration at all. Set them when
    /// the scenario's belligerents are not the countries the fighting is on --
    /// an expeditionary coalition, a civil war, a fictional pairing.
    ///
    /// `*_faction` is the noun the dispatch uses for the side itself
    /// ("Russia now holds 33 objectives"); `*_adjective` is the form that
    /// modifies a noun ("Russian forces took Gori"). The adjective falls back
    /// to the name when unset, which reads acceptably for a coalition name
    /// that is already adjectival ("NATO forces").
    #[serde(default)]
    pub blue_faction: Option<String>,
    #[serde(default)]
    pub red_faction: Option<String>,
    #[serde(default)]
    pub blue_adjective: Option<String>,
    #[serde(default)]
    pub red_adjective: Option<String>,
    /// Where and when this campaign's war is, for the war diary's pictures
    /// (`news_image.rs`) -- e.g. "the August 2008 Russo-Georgian war in the
    /// Caucasus". Unset, it is worked out from the scenario name and the
    /// theatre the objectives sit in.
    #[serde(default)]
    pub news_image_setting: Option<String>,
    /// The look of this instance's diary pictures, replacing the global
    /// `--news-image-style`. The safety rules (no text, no real people, no
    /// flags, no gore) are appended whatever this says.
    #[serde(default)]
    pub news_image_style: Option<String>,
    /// This campaign's look and voice, by theme id. Unset is the Vector
    /// Strike dashboard and the war diary's usual wire-service voice.
    ///
    /// The dashboard dresses itself from it (`GET /api/instances` carries
    /// it): `"desert"` (Levant Ablaze) and `"curtain"` (Germany '91) are
    /// looks it wears itself; any other id falls back to the server profile
    /// for this instance id in `shared/servers/profiles.ts`, then to the
    /// desert. With `brand_name` and `art` that is all a new campaign needs
    /// to look like itself; only a new palette needs code.
    ///
    /// `"redstorm"` (the 1985 Southern Flank campaign) also changes the war
    /// diary, and sends the dashboard to its own app: the diary is written twice -- a
    /// 1985 Western wire dispatch and a Soviet front communiqué on the same
    /// facts (`news_llm::Voice`) -- and the diary's pictures use 1985
    /// equipment unless `news_image_setting` says otherwise. An id this bfdb
    /// does not know reads as unset.
    #[serde(default)]
    pub theme: Option<String>,
    /// What the dashboard and the Discord posts call this campaign
    /// ("Southern Flank 1985"). Unset, it goes by the bfdb-wide campaign
    /// name. Not `label`: that names the server in the selector, this names
    /// the campaign on its masthead.
    #[serde(default)]
    pub brand_name: Option<String>,
    /// The battle art behind the dashboard's mastheads and login, as a URL
    /// (`/media/germany91.jpg`, served from bfweb's `public/`, or an
    /// absolute https URL). Unset, the theme's own: the desert's picture,
    /// or none for a look drawn without one.
    #[serde(default)]
    pub art: Option<String>,
    /// Whether this instance is part of the *public* picture. Default true.
    ///
    /// A `false` instance -- a test/staging server -- is:
    ///   * left out of `GET /api/instances` for anyone who isn't a dashboard
    ///     admin, so it never appears in the public server selector, and
    ///   * excluded from the all-time pilot totals: the leaderboard, a pilot's
    ///     lifetime profile, and `/api/stats` global counters are computed as
    ///     if its rounds did not exist, so messing about on the test server
    ///     cannot inflate anyone's record.
    ///
    /// Its rounds are still recorded normally and an admin can select it and
    /// use every per-instance view (TACMAP, objectives, engine log, commander).
    ///
    /// This is a visibility and accounting rule, NOT an authorization boundary:
    /// a caller who knows the id can still read that instance's per-round data
    /// on the public routes. The routes that actually expose sensitive things
    /// (`/ws/units`, `/api/admin/*`, `/api/commander/*`, the coalition-locked
    /// intel and briefing) keep their own admin/coalition gates regardless.
    #[serde(default = "default_true")]
    pub public: bool,
    /// What this instance runs: a campaign (bflib, the default) or a training
    /// range (bfrange). A range instance still feeds identity stats through
    /// `stats_jsonl`, but its results come from `range_jsonl`, it never counts
    /// toward campaign lifetime totals, it is left out of the campaign
    /// dashboard's selector, and the campaign-only background loops (TACMAP,
    /// war diary, intel marks, unit database) are not started for it. See
    /// `deploy/range.md`.
    #[serde(default)]
    pub kind: InstanceKind,
    /// A range instance's `Logs/range.jsonl`. Unset, it is the `range.jsonl`
    /// next to `stats_jsonl` -- see [`InstanceCfg::range_jsonl_path`].
    #[serde(default)]
    pub range_jsonl: Option<PathBuf>,
    /// Folder holding this instance's Tacview `.acmi` recordings: the source
    /// of the dashboard's flight replay (`src/replay`) and of the range
    /// site's "download Tacview" link. Unset disables both.
    #[serde(default)]
    pub tacview_dir: Option<PathBuf>,
    /// Seconds after a recording ends before anyone but an admin can replay
    /// or download it. On a PvP server a fresh recording shows where the
    /// other side is right now. 0 (the default) = straight away.
    #[serde(default)]
    pub replay_delay_secs: u64,
}

/// Which engine an instance runs. Serialized lowercase: `"campaign"` /
/// `"range"`.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
#[serde(rename_all = "lowercase")]
pub(crate) enum InstanceKind {
    #[default]
    Campaign,
    Range,
}

fn default_true() -> bool {
    true
}

/// The theme id of the 1985 Red Storm campaign.
pub(crate) const THEME_REDSTORM: &str = "redstorm";

/// Whether a theme id names the Red Storm campaign. Case and surrounding
/// space are forgiven: it is typed by hand into a JSON file.
pub(crate) fn is_redstorm(theme: Option<&str>) -> bool {
    theme.is_some_and(|t| t.trim().eq_ignore_ascii_case(THEME_REDSTORM))
}

impl InstanceCfg {
    pub(crate) fn label(&self) -> &str {
        self.label.as_deref().unwrap_or(&self.id)
    }

    /// Whether this instance's activity counts toward the all-time pilot
    /// totals (leaderboard, lifetime profile, global counters). A private
    /// (`public: false`) instance never does, and neither does a training
    /// range: flying the range must not pad anyone's campaign record. This is
    /// the *accounting* rule only -- selector visibility still follows
    /// `public` (and `kind`, in `GET /api/instances`).
    pub(crate) fn counts_toward_totals(&self) -> bool {
        self.public && self.kind == InstanceKind::Campaign
    }

    pub(crate) fn is_range(&self) -> bool {
        self.kind == InstanceKind::Range
    }

    /// The theme id as configured, trimmed; `None` when unset or blank.
    pub(crate) fn theme(&self) -> Option<&str> {
        self.theme.as_deref().map(str::trim).filter(|s| !s.is_empty())
    }

    /// Whether this is the 1985 Red Storm campaign (`theme: "redstorm"`).
    pub(crate) fn is_redstorm(&self) -> bool {
        is_redstorm(self.theme())
    }

    /// The campaign's own name, trimmed; `None` when unset or blank.
    pub(crate) fn brand_name(&self) -> Option<&str> {
        self.brand_name.as_deref().map(str::trim).filter(|s| !s.is_empty())
    }

    /// The masthead art's URL, trimmed; `None` when unset or blank, and for
    /// anything but a site path or an http(s) URL (it lands in CSS `url()`).
    pub(crate) fn art(&self) -> Option<&str> {
        self.art
            .as_deref()
            .map(str::trim)
            .filter(|s| !s.is_empty())
            .filter(|s| {
                s.starts_with('/')
                    || s.starts_with("https://")
                    || s.starts_with("http://")
            })
            .filter(|s| {
                !s.chars().any(|c| {
                    matches!(c, '"' | '\'' | '(' | ')' | '\\') || c.is_whitespace()
                })
            })
    }

    /// Where a range instance's engine writes its graded results: the
    /// configured `range_jsonl`, else `range.jsonl` beside `stats_jsonl`.
    pub(crate) fn range_jsonl_path(&self) -> Option<PathBuf> {
        self.range_jsonl.clone().or_else(|| {
            self.stats_jsonl.as_ref().map(|p| p.with_file_name("range.jsonl"))
        })
    }
}

/// On-disk shape of `--instances <file.json>`.
#[derive(Debug, Deserialize, Serialize)]
pub(crate) struct InstancesFile {
    /// Which instance answers a request that names none. Defaults to the first
    /// entry in `instances`.
    #[serde(default)]
    pub default: Option<String>,
    pub instances: Vec<InstanceCfg>,
}

/// The resolved set of instances this bfdb fronts, in configured order.
#[derive(Debug, Clone)]
pub(crate) struct Registry {
    instances: Vec<Arc<InstanceCfg>>,
    default: InstanceId,
}

impl Registry {
    /// Build from a parsed `--instances` file, validating the invariants that
    /// silently corrupt data if broken: duplicate ids, shared netidx bases,
    /// shared stats files, and shared UDP export ports.
    ///
    /// An instance that breaks one is left out (logged at ERROR) and the rest
    /// are served; the instance listed first keeps the contested id, base,
    /// port or file. Failing the whole load instead took every campaign's
    /// dashboard and the bot's bfdb calls down for three hours on 31 Oct,
    /// over a port clash in a new instance that was not even running yet.
    pub(crate) fn new(file: InstancesFile) -> Result<Self> {
        if file.instances.is_empty() {
            bail!("instances file lists no instances");
        }
        let mut ids: HashSet<String> = HashSet::new();
        let mut bases: HashSet<String> = HashSet::new();
        let mut ports: HashSet<u16> = HashSet::new();
        let mut jsonls: HashSet<PathBuf> = HashSet::new();
        let mut kept: Vec<InstanceCfg> = Vec::with_capacity(file.instances.len());
        for i in file.instances {
            let base = i.base.as_ref().map(|b| format!("{b}"));
            let problem = if i.id.is_empty() {
                Some("an instance has an empty id".to_string())
            } else if !i
                .id
                .chars()
                .all(|c| c.is_ascii_alphanumeric() || c == '-' || c == '_')
            {
                Some(format!(
                    "instance id {:?} must be ASCII alphanumeric, '-' or '_' (it appears in URLs and DB keys)",
                    i.id
                ))
            } else if ids.contains(&i.id) {
                Some(format!("duplicate instance id {:?}", i.id))
            } else if let Some(b) = base.as_ref().filter(|b| bases.contains(*b)) {
                Some(format!(
                    "instance {:?} reuses netidx base {b} -- each DCS instance needs its own \
                     `netidx_base` in its engine CFG, or their stats and RPCs will cross",
                    i.id
                ))
            } else if let Some(p) = i.export_port.filter(|p| ports.contains(p)) {
                Some(format!(
                    "instance {:?} reuses UDP export port {p} -- give each instance its own \
                     port and set the matching BF_PORT in its Export.lua",
                    i.id
                ))
            } else if let Some(p) = i.stats_jsonl.as_ref().filter(|p| jsonls.contains(*p))
            {
                Some(format!(
                    "instance {:?} reuses stats.jsonl {} -- each instance writes its own",
                    i.id,
                    p.display()
                ))
            } else {
                None
            };
            if let Some(problem) = problem {
                log::error!("{problem}; not serving this instance until that is fixed");
                continue;
            }
            ids.insert(i.id.clone());
            bases.extend(base);
            ports.extend(i.export_port);
            jsonls.extend(i.stats_jsonl.clone());
            kept.push(i);
        }
        if kept.is_empty() {
            bail!("no usable instance in the instances file (each one's problem is logged above)");
        }
        let default: InstanceId = match &file.default {
            Some(d) if ids.contains(d.as_str()) => Arc::from(d.as_str()),
            Some(d) => {
                log::error!(
                    "default instance {d:?} is not among the instances being served; \
                     defaulting to {:?}",
                    kept[0].id
                );
                Arc::from(kept[0].id.as_str())
            }
            None => Arc::from(kept[0].id.as_str()),
        };
        Ok(Self { instances: kept.into_iter().map(Arc::new).collect(), default })
    }

    /// Load and validate `--instances <path>`.
    pub(crate) fn load(path: &Path) -> Result<Self> {
        let txt = std::fs::read_to_string(path)
            .with_context(|| format!("reading instances file {}", path.display()))?;
        let file: InstancesFile = serde_json::from_str(&txt)
            .with_context(|| format!("parsing instances file {}", path.display()))?;
        Self::new(file)
    }

    /// The legacy single-server shape: one instance built from the flat CLI
    /// flags, so an existing deployment is untouched.
    pub(crate) fn single(cfg: InstanceCfg) -> Self {
        let default: InstanceId = Arc::from(cfg.id.as_str());
        Self { instances: vec![Arc::new(cfg)], default }
    }

    pub(crate) fn all(&self) -> &[Arc<InstanceCfg>] {
        &self.instances
    }

    /// True when at least one instance does not count toward the all-time
    /// totals (non-public, or a training range), i.e. the all-time stats have
    /// to be filtered. Lets the common all-public campaign case keep using the
    /// pre-aggregated pilot totals instead of re-summing per round.
    pub(crate) fn has_private(&self) -> bool {
        self.instances.iter().any(|i| !i.counts_toward_totals())
    }

    /// True when this bfdb fronts exactly one instance -- the legacy shape,
    /// where `?instance=` can be ignored entirely.
    pub(crate) fn is_single(&self) -> bool {
        self.instances.len() == 1
    }

    pub(crate) fn default_id(&self) -> &InstanceId {
        &self.default
    }

    pub(crate) fn get(&self, id: &str) -> Option<&Arc<InstanceCfg>> {
        self.instances.iter().find(|i| i.id == id)
    }

    /// Resolve a `?instance=` query value. `None` (or an empty string) picks
    /// the default instance; an unknown id is an error rather than a silent
    /// fallback, so a stale bookmark doesn't quietly show the wrong server.
    ///
    /// `"all"` also resolves to the default instance. It is not a real
    /// instance -- it is the aggregate mode of the handful of routes that
    /// support one (`/api/rounds`), and those read the raw query themselves.
    /// Resolving it here rather than erroring keeps `with_instance` usable on
    /// those routes without a second, separate filter.
    pub(crate) fn resolve(&self, requested: Option<&str>) -> Result<&Arc<InstanceCfg>> {
        match requested.map(str::trim).filter(|s| !s.is_empty() && *s != "all") {
            None => self
                .get(&self.default)
                .ok_or_else(|| anyhow::anyhow!("default instance missing")),
            Some(id) => {
                self.get(id).ok_or_else(|| anyhow::anyhow!("unknown instance {id:?}"))
            }
        }
    }

    /// Find the instance that owns a DCSServerBot server name.
    pub(crate) fn by_dcs_server_name(&self, name: &str) -> Option<&Arc<InstanceCfg>> {
        self.instances.iter().find(|i| i.dcs_server_name.as_deref() == Some(name))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn theme_and_brand_are_optional() {
        // An instances file written before themes existed still parses.
        let old: InstanceCfg = serde_json::from_str(r#"{"id": "vs1"}"#).unwrap();
        assert_eq!((old.theme(), old.brand_name()), (None, None));
        assert!(!old.is_redstorm());
        assert_eq!(old.art(), None);

        // Art is a site path or an http(s) URL, and nothing that could
        // break out of the CSS url() it lands in.
        let art = |a: &str| {
            serde_json::from_str::<InstanceCfg>(
                &serde_json::json!({"id": "g", "art": a}).to_string(),
            )
            .unwrap()
            .art()
            .map(str::to_string)
        };
        assert_eq!(
            art(" /media/germany91.jpg ").as_deref(),
            Some("/media/germany91.jpg")
        );
        assert_eq!(
            art("https://cdn.example/a.jpg").as_deref(),
            Some("https://cdn.example/a.jpg")
        );
        assert_eq!(art("javascript:alert(1)"), None);
        assert_eq!(art("/a.jpg) , url(/b.jpg"), None);
        assert_eq!(art("/a\".jpg"), None);

        let rs: InstanceCfg = serde_json::from_str(
            r#"{"id": "rsr", "theme": "redstorm", "brand_name": "Southern Flank 1985",
                "blue_faction": "NATO", "red_faction": "the Soviet Union",
                "blue_adjective": "NATO", "red_adjective": "Soviet"}"#,
        )
        .unwrap();
        assert_eq!(rs.theme(), Some("redstorm"));
        assert_eq!(rs.brand_name(), Some("Southern Flank 1985"));
        assert!(rs.is_redstorm());

        // Blank is unset; case and padding are forgiven.
        let blank: InstanceCfg =
            serde_json::from_str(r#"{"id": "x", "theme": " ", "brand_name": ""}"#)
                .unwrap();
        assert_eq!((blank.theme(), blank.brand_name()), (None, None));
        assert!(is_redstorm(Some(" RedStorm ")));
        assert!(!is_redstorm(Some("vector")) && !is_redstorm(None));
    }

    fn file(json: &str) -> InstancesFile {
        serde_json::from_str(json).unwrap()
    }

    #[test]
    fn a_clashing_instance_is_left_out_not_fatal() {
        // 31 Oct: redstorm reused vs1's export port and bfdb refused to start.
        let reg = Registry::new(file(
            r#"{"instances": [
                {"id": "vs1", "export_port": 42002, "stats_jsonl": "a.jsonl"},
                {"id": "vs2", "export_port": 42003, "stats_jsonl": "b.jsonl"},
                {"id": "redstorm", "export_port": 42002, "stats_jsonl": "c.jsonl"}
            ]}"#,
        ))
        .unwrap();
        let ids: Vec<&str> = reg.all().iter().map(|i| i.id.as_str()).collect();
        assert_eq!(ids, ["vs1", "vs2"]);

        // A skipped instance claims nothing: its other values stay free.
        let reg = Registry::new(file(
            r#"{"instances": [
                {"id": "vs1", "export_port": 42002},
                {"id": "bad", "export_port": 42002, "stats_jsonl": "x.jsonl"},
                {"id": "ok", "export_port": 42003, "stats_jsonl": "x.jsonl"},
                {"id": "vs1", "export_port": 42004},
                {"id": "no spaces", "export_port": 42005}
            ]}"#,
        ))
        .unwrap();
        let ids: Vec<&str> = reg.all().iter().map(|i| i.id.as_str()).collect();
        assert_eq!(ids, ["vs1", "ok"]);
    }

    #[test]
    fn default_falls_back_when_its_instance_is_left_out() {
        let reg = Registry::new(file(
            r#"{"default": "redstorm", "instances": [
                {"id": "vs1", "export_port": 42002},
                {"id": "redstorm", "export_port": 42002}
            ]}"#,
        ))
        .unwrap();
        assert_eq!(reg.resolve(None).unwrap().id, "vs1");

        assert!(Registry::new(file(r#"{"instances": [{"id": ""}]}"#)).is_err());
        assert!(Registry::new(file(r#"{"instances": []}"#)).is_err());
    }
}
