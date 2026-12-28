"""
Process manager for the Fowl Engine sidecar stack (bfdb.exe + the netidx
resolver), owned by the FowlEngine DCSServerBot plugin.

This replaces bfsystem.ps1: instead of an admin RDPing in and running an
interactive PowerShell launcher, the bot starts bfdb + the resolver as child
processes, renders gci.json from the plugin's own YAML, health-checks bfdb and
relaunches it on crash/hang, and swaps in a staged bfdb.exe on the next
(re)start.

Everything is driven from the `bfdb:` and `gci:` blocks in fowlengine.yaml --
see fowlengine.sample.yaml for the full key list.
"""
from __future__ import annotations

import asyncio
import json
import os
import re
import shlex
import shutil
import signal
import socket
import subprocess
import time
from datetime import datetime, timezone
from typing import Awaitable, Callable, Optional

import aiohttp

from .icons import icon

__all__ = [
    "Procman", "BFDB_HEALTH_CHECK_SECS", "INSTANCE_KINDS", "instance_kind",
    "effective_instance_gci", "default_range_jsonl", "sha256_of", "sha256_cached",
]

# How often the supervising task calls health_ok().
BFDB_HEALTH_CHECK_SECS = 30

NETIDX_RESOLVER_PORT = 4564

# bfdb's own listeners. Loopback by default: the dashboard/site are published
# through Caddy / a tunnel on the same box, and a LAN/Internet-facing bfdb is
# something to opt into (bfdb.listen_address / site_address), not a default.
DEFAULT_LISTEN_ADDRESS = "127.0.0.1:8880"
DEFAULT_SITE_ADDRESS = "127.0.0.1:8766"

# How bfdb is stopped: Ctrl-Break to its process group (bfdb flushes sled and
# exits), then the loopback-only admin shutdown endpoint, then -- only if both
# were ignored -- a hard kill. A hard kill mid-write is what tears sled pages.
BFDB_STOP_TIMEOUT_SECS = 15.0
# How long a killed bfdb.exe gets to actually exit (and drop its DB lock)
# before procman gives up on launching the next one this round.
BFDB_KILL_WAIT_SECS = 30.0
BFDB_SHUTDOWN_PATH = "/api/admin/shutdown"
# `bfdb.worker: true`: GCI/ATC/range ATC, the HQ strategist and the war
# diary's model calls run in a second process, `bfdb.exe --worker`, that
# connects to bfdb's loopback worker link here (bfdb/src/worker).
DEFAULT_WORKER_LISTEN = "127.0.0.1:8890"
# A worker that died is relaunched at most this often.
WORKER_RESTART_COOLDOWN_SECS = 30.0
# Restoring the DB on its own when bfdb says its files are damaged: at most
# once in this long, so a backup that is damaged too does not loop.
AUTO_DB_RESTORE_COOLDOWN_SECS = 3600.0
# The secrets only the worker needs once it runs the model and voice calls.
_WORKER_ONLY_ENV = ("BFDB_NEWS_LLM_KEY", "BFDB_ATC_LLM_KEY", "BFDB_ATC_TTS_KEY", "BFDB_NEWS_IMAGE_KEY")

# Any `--something-key/-secret/-password/-token` flag's value is a secret and
# never goes into a log line (the bot log is archived and shown on the OPS page).
_SECRET_FLAG_RE = re.compile(r"^--[a-z0-9-]*(key|secret|password|token)$", re.IGNORECASE)

# gci.yaml (snake_case) -> gci.json (camelCase, matches bfdb/src/gci.rs GciConfig).
# `enabled` is consumed by procman itself and never written to the file.
_GCI_KEY_MAP = {
    "srs_host": "srsHost",
    "srs_port": "srsPort",
    "opus_dll_path": "opusDllPath",
    "blue_freq_mhz": "blueFreqMhz",
    "red_freq_mhz": "redFreqMhz",
    # Multi-band form: a list of {mhz, modulation} the controller transmits on
    # simultaneously (UHF + VHF + FM). Wins over blue_freq_mhz/red_freq_mhz.
    "blue_freqs": "blueFreqs",
    "red_freqs": "redFreqs",
    "modulation": "modulation",
    "blue_controller_callsign": "blueControllerCallsign",
    "red_controller_callsign": "redControllerCallsign",
    "blue_eam_password": "blueEamPassword",
    "red_eam_password": "redEamPassword",
    "blue_bullseye_name": "blueBullseyeName",
    "red_bullseye_name": "redBullseyeName",
    "piper_exe": "piperExe",
    "piper_model": "piperModel",
    "blue_piper_model": "bluePiperModel",
    "red_piper_model": "redPiperModel",
    "tts_voice": "ttsVoice",
    "blue_tts_voice": "blueTtsVoice",
    "red_tts_voice": "redTtsVoice",
    "whisper_exe": "whisperExe",
    "whisper_model": "whisperModel",
    "whisper_server_url": "whisperServerUrl",
    "discord_webhook_url": "discordWebhookUrl",
    "blue_discord_webhook_url": "blueDiscordWebhookUrl",
    "red_discord_webhook_url": "redDiscordWebhookUrl",
    "discord_tag_instance": "discordTagInstance",
    "units": "units",
    "reference": "reference",
    "sam_threat_calls": "samThreatCalls",
    "splash_calls": "splashCalls",
    "chute_calls": "chuteCalls",
    "tumbleweed_calls": "tumbleweedCalls",
    "support_calls": "supportCalls",
    "support_interval_secs": "supportIntervalSecs",
    "threat_range_nm": "threatRangeNm",
    "threat_repeat_secs": "threatRepeatSecs",
    "calls_require_srs": "callsRequireSrs",
    "group_cooldown_secs": "groupCooldownSecs",
    "per_player_cooldown_secs": "perPlayerCooldownSecs",
    "picture_interval_secs": "pictureIntervalSecs",
    "poll_secs": "pollSecs",
    "inter_call_gap_secs": "interCallGapSecs",
}
# The `atc:` sub-block (spoken tower + ATIS). Rendered as a nested object under
# gci.json's "atc" key -- see bfdb/src/atc.rs AtcConfig.
_ATC_KEY_MAP = {
    "enabled": "enabled",
    "tower_base_mhz": "towerBaseMhz",
    "tower_step_mhz": "towerStepMhz",
    "tower_modulation": "towerModulation",
    "atis_base_mhz": "atisBaseMhz",
    "atis_step_mhz": "atisStepMhz",
    "atis_modulation": "atisModulation",
    "atis_interval_secs": "atisIntervalSecs",
    "poll_secs": "pollSecs",
    "pattern_altitude_ft": "patternAltitudeFt",
    # Per-field frequency overrides and ATIS exclusions. `fields` is keyed by
    # the campaign's field name and its inner keys (tower/atis/mhz/modulation/
    # label) are already single words, so it passes through untouched.
    "fields": "fields",
    "atis_exclude": "atisExclude",
}

# The `range_atc:` sub-block (the training range's military ATC: Clearance,
# Ground, Tower, Departure, Approach, PAR Final). Rendered under gci.json's
# "rangeAtc" key -- see bfdb/src/milatc/mod.rs RangeAtcConfig. Only a
# `kind: range` instance runs it.
_RANGE_ATC_KEY_MAP = {
    "enabled": "enabled",
    "coalition": "coalition",
    "poll_ms": "pollMs",
    # [{builtin: andersen | data: path, positions: {tower: [{mhz: 340.2}]}}]
    # -- inner keys are single words and pass through.
    "fields": "fields",
    "handoff_out": "handoffOut",  # {name: Overlord, mhz: 251.5}
    "require_clearance": "requireClearance",
    "gca_interval_secs": "gcaIntervalSecs",
    "atis_interval_secs": "atisIntervalSecs",
    # players' own voices on the range site's ATC radio page (off: text only)
    "publish_pilot_audio": "publishPilotAudio",
    "carrier_atc": "carrierAtc",  # Marshal / Approach / Paddles on every carrier
    "tanker_atc": "tankerAtc",    # a crew voice on every tanker's frequency
    # {cvn71: {marshal: [{mhz: 305.0}], approach: [{mhz: 305.5}]}}
    # -- inner keys are single words and pass through.
    "carriers": "carriers",
}
_RANGE_CONTROL_KEY_MAP = {
    "enabled": "enabled",
    "name": "name",
    "freqs": "freqs",  # [{mhz: 348.6}]
    "slot_minutes": "slotMinutes",
}
_RANGE_ATC_LLM_KEY_MAP = {
    "enabled": "enabled",
    "url": "url",
    "model": "model",
    "timeout_ms": "timeoutMs",
}
_RANGE_ATC_VOICE_KEY_MAP = {
    "piper_model": "piperModel",
    "tts_voice": "ttsVoice",
    "speaker": "speaker",  # a speaker of a multi-speaker Piper model
    "speed": "speed",      # 1 = normal
    "voice": "voice",      # a voice of the speech service (tts:)
}
# tts: a speech service for voices that sound like people. The key is never
# written here: it reaches bfdb as BFDB_ATC_TTS_KEY (bfdb.atc_tts_key).
_RANGE_ATC_TTS_KEY_MAP = {
    "engine": "engine",  # openai | elevenlabs | kokoro
    "url": "url",
    "model": "model",
    "voices": "voices",
    "when": "when",      # always | audience
    "pilots": "pilots",
}


def _map_range_atc(src: dict) -> dict:
    """`range_atc:` YAML -> the camelCase "rangeAtc" object. The language
    model's API key is never written here: it reaches bfdb as
    BFDB_ATC_LLM_KEY (see Procman._bfdb_env)."""
    out = {camel: src[snake] for snake, camel in _RANGE_ATC_KEY_MAP.items()
           if snake in src and src[snake] != ""}
    llm = src.get("llm")
    if isinstance(llm, dict):
        out["llm"] = {camel: llm[snake] for snake, camel in _RANGE_ATC_LLM_KEY_MAP.items()
                      if snake in llm and llm[snake] != ""}
    tts = src.get("tts")
    if isinstance(tts, dict):
        out["tts"] = {camel: tts[snake] for snake, camel in _RANGE_ATC_TTS_KEY_MAP.items()
                      if snake in tts and tts[snake] != ""}
    rc = src.get("range_control")
    if isinstance(rc, dict):
        out["rangeControl"] = {camel: rc[snake] for snake, camel in _RANGE_CONTROL_KEY_MAP.items()
                               if snake in rc and rc[snake] != ""}
    voices = src.get("voices")
    if isinstance(voices, dict):
        out["voices"] = {
            pos: {camel: v[snake] for snake, camel in _RANGE_ATC_VOICE_KEY_MAP.items()
                  if snake in v and v[snake] != ""}
            for pos, v in voices.items() if isinstance(v, dict)
        }
    return out


# The `campaign_atc:` sub-block (the military ATC at every field a coalition
# holds, plus each side's Control). Rendered under gci.json's "campaignAtc"
# key -- see bfdb/src/milatc/campaign.rs CampaignAtcConfig. When enabled it
# replaces the `atc:` tower.
_CAMPAIGN_ATC_KEY_MAP = {
    "enabled": "enabled",
    "sides": "sides",          # [blue, red]; default both
    "poll_ms": "pollMs",
    "positions": "positions",  # [atis, clearance, ground, tower, departure, approach, final]
    "data_dir": "dataDir",     # airfield files (taxi routes)
    # {Incirlik: {off: true | callsign: .. | data: path | positions: {tower: [{mhz: 360.1}]}}}
    # -- inner keys are single words and pass through.
    "fields": "fields",
    "fobs": "fobs",            # a Tower at every FOB, for helicopters (default on)
    "clearance_limit": "clearanceLimit",
    "handoff_to_gci": "handoffToGci",
    "require_clearance": "requireClearance",
    "gca_interval_secs": "gcaIntervalSecs",
    "atis_interval_secs": "atisIntervalSecs",
    "publish_pilot_audio": "publishPilotAudio",
}
_CAMPAIGN_FREQ_PLAN_KEY_MAP = {
    "base_mhz": "baseMhz",
    "field_step_mhz": "fieldStepMhz",
    "offsets": "offsets",        # {tower: 0.3}
    "modulation": "modulation",
    "real_world": "realWorld",   # Tower on DCS's tower radio, real-world VHF on the rest (default on)
    "reserved": "reserved",      # [mhz] no real-world frequency may take
}
_CAMPAIGN_CONTROL_KEY_MAP = {
    "enabled": "enabled",
    "blue_callsign": "blueCallsign",  # Sentry
    "red_callsign": "redCallsign",    # Bastion
    "blue_freqs": "blueFreqs",        # [{mhz: 299.0}]
    "red_freqs": "redFreqs",          # [{mhz: 298.0}]
    "handoff_nm": "handoffNm",
    "advisory_nm": "advisoryNm",
}


def _pick(src: dict, keys: dict) -> dict:
    return {camel: src[snake] for snake, camel in keys.items()
            if snake in src and src[snake] != ""}


def _map_campaign_atc(src: dict) -> dict:
    """`campaign_atc:` YAML -> the camelCase "campaignAtc" object. As with
    range_atc, the language model's key travels only in the environment."""
    out = _pick(src, _CAMPAIGN_ATC_KEY_MAP)
    for snake, camel, keys in (
        ("freq_plan", "freqPlan", _CAMPAIGN_FREQ_PLAN_KEY_MAP),
        ("control", "control", _CAMPAIGN_CONTROL_KEY_MAP),
        ("llm", "llm", _RANGE_ATC_LLM_KEY_MAP),
        ("tts", "tts", _RANGE_ATC_TTS_KEY_MAP),
    ):
        sub_src = src.get(snake)
        if isinstance(sub_src, dict):
            out[camel] = _pick(sub_src, keys)
    voices = src.get("voices")
    if isinstance(voices, dict):
        out["voices"] = {pos: _pick(v, _RANGE_ATC_VOICE_KEY_MAP)
                         for pos, v in voices.items() if isinstance(v, dict)}
    return out


def range_atc_on(merged: dict) -> bool:
    """Is the military ATC switched on in an instance's effective `gci:`?"""
    r = merged.get("range_atc")
    return isinstance(r, dict) and bool(r.get("enabled", True))


# Which rendered keys are secrets (masked by gci_effective(mask=True)).
_GCI_SECRET_KEYS = {
    "blueEamPassword",
    "redEamPassword",
    "discordWebhookUrl",
    "blueDiscordWebhookUrl",
    "redDiscordWebhookUrl",
}

# gci.json keys whose empty-string value should still be omitted so bfdb's serde
# defaults apply (everything except explicit booleans / numbers).
_GCI_OMIT_IF_EMPTY = True


def _map_gci(src: dict, mask: bool = False) -> dict:
    """snake_case YAML -> camelCase gci.json.

    Flat keys come from _GCI_KEY_MAP; `atc:` is mapped through _ATC_KEY_MAP into
    a nested object. Empty strings are dropped so bfdb's serde defaults apply
    rather than a blank overriding them.
    """
    out: dict = {}
    for snake, camel in _GCI_KEY_MAP.items():
        if snake not in src:
            continue
        val = src[snake]
        if _GCI_OMIT_IF_EMPTY and isinstance(val, str) and val == "":
            continue
        if mask and camel in _GCI_SECRET_KEYS and val:
            val = "***"
        out[camel] = val
    atc = src.get("atc")
    if isinstance(atc, dict):
        mapped = {}
        for snake, camel in _ATC_KEY_MAP.items():
            if snake not in atc:
                continue
            val = atc[snake]
            if _GCI_OMIT_IF_EMPTY and isinstance(val, str) and val == "":
                continue
            mapped[camel] = val
        if mapped:
            out["atc"] = mapped
    range_atc = src.get("range_atc")
    if isinstance(range_atc, dict):
        out["rangeAtc"] = _map_range_atc(range_atc)
    campaign_atc = src.get("campaign_atc")
    if isinstance(campaign_atc, dict):
        out["campaignAtc"] = _map_campaign_atc(campaign_atc)
    return out


def _expand(val) -> Optional[str]:
    """Expand %ENV% in a YAML path value; empty/missing -> None."""
    if val in (None, ""):
        return None
    return os.path.expandvars(val)


def _tls_under(name: str, domain: str) -> bool:
    """`name` is `domain` or a name under it (whole labels): what netidx needs
    to offer an identity filed under `domain` to a server called `name`."""
    return bool(domain) and (name == domain or name.endswith("." + domain))


def _opt_int(val) -> Optional[str]:
    """A whole-number YAML value as a flag argument; empty/missing/garbage -> None
    (bfdb's own default then applies)."""
    if val in (None, "") or isinstance(val, bool):
        return None
    try:
        return str(int(val))
    except (TypeError, ValueError):
        return None


# What a `bfdb.instances:` entry runs. "campaign" is bflib (the default, and
# every instance that predates the training range); "range" is bfrange.
INSTANCE_KINDS = ("campaign", "range")


def instance_kind(inst: Optional[dict]) -> str:
    """The normalised `kind` of one instance entry (YAML or rendered JSON).
    Missing/blank -> "campaign". An unknown value also reads as "campaign" --
    _render_instances() is what reports it."""
    raw = str((inst or {}).get("kind") or "").strip().lower()
    return raw if raw in INSTANCE_KINDS else "campaign"


def effective_instance_gci(global_gci: Optional[dict], inst: Optional[dict]) -> dict:
    """One instance's effective `gci:` block: its own overrides merged over the
    shared top-level one.

    `atc:` is merged key by key, so a per-instance block that only overrides
    the frequencies keeps the shared ATIS settings.

    A `kind: range` instance never inherits `enabled: true` from the shared
    block: the range has no campaign picture for a controller to call, and a
    stray AWACS keyed up on the shared frequencies would talk over the
    campaign's. GCI is on for a range instance only if that instance's own
    `gci:` says `enabled: true`."""
    global_gci = dict(global_gci or {})
    inst = inst or {}
    inst_gci = inst.get("gci") or {}
    merged = dict(global_gci)
    merged.update(inst_gci)
    if isinstance(global_gci.get("atc"), dict) and isinstance(inst_gci.get("atc"), dict):
        merged_atc = dict(global_gci["atc"])
        merged_atc.update(inst_gci["atc"])
        merged["atc"] = merged_atc
    if isinstance(global_gci.get("range_atc"), dict) and isinstance(inst_gci.get("range_atc"), dict):
        merged_ratc = dict(global_gci["range_atc"])
        merged_ratc.update(inst_gci["range_atc"])
        merged["range_atc"] = merged_ratc
    if isinstance(global_gci.get("campaign_atc"), dict) and isinstance(inst_gci.get("campaign_atc"), dict):
        merged_catc = dict(global_gci["campaign_atc"])
        merged_catc.update(inst_gci["campaign_atc"])
        merged["campaign_atc"] = merged_catc
    if instance_kind(inst) == "range" and "enabled" not in inst_gci:
        merged["enabled"] = False
    return merged


def default_range_jsonl(stats_jsonl: Optional[str]) -> Optional[str]:
    """bfrange writes Logs/range.jsonl next to Logs/stats.jsonl."""
    if not stats_jsonl:
        return None
    return os.path.join(os.path.dirname(stats_jsonl), "range.jsonl")


def _now_tag() -> str:
    return datetime.now(timezone.utc).strftime("%Y%m%d-%H%M%S")


def sha256_of(path: str) -> Optional[str]:
    import hashlib

    try:
        h = hashlib.sha256()
        with open(path, "rb") as fh:
            for chunk in iter(lambda: fh.read(1 << 20), b""):
                h.update(chunk)
        return h.hexdigest()
    except OSError:
        return None


_SHA_CACHE: dict = {}


def sha256_cached(path: str) -> Optional[str]:
    """sha256_of, remembered per (path, size, mtime) -- the Ops page asks for
    the hash of 50 MB binaries every few seconds."""
    try:
        st = os.stat(path)
    except OSError:
        return None
    key = (os.path.normcase(path), st.st_size, st.st_mtime)
    hit = _SHA_CACHE.get(key)
    if hit:
        return hit
    val = sha256_of(path)
    if val:
        if len(_SHA_CACHE) > 64:
            _SHA_CACHE.clear()
        _SHA_CACHE[key] = val
    return val


def _port_listening(host: str, port: int, timeout: float = 1.0) -> bool:
    try:
        with socket.create_connection((host, port), timeout=timeout):
            return True
    except OSError:
        return False


def drop_unsupported_flags(args: list, supported: Optional[set]) -> tuple:
    """Remove `--flag value` pairs the target exe doesn't list. Every flag
    procman builds takes exactly one value, so pairs are dropped together.
    Returns (args, dropped flag names). `supported` None = keep everything."""
    if not supported:
        return list(args), []
    out, dropped, i = [], [], 0
    while i < len(args):
        a = args[i]
        if isinstance(a, str) and a.startswith("--") and a not in supported:
            if a not in dropped:
                dropped.append(a)
            i += 2
            continue
        out.append(a)
        i += 1
    return out, dropped


class Procman:
    """Owns the bfdb.exe + netidx resolver child processes for one node.

    Constructed once by the FowlEngine cog. `config` is the plugin's merged
    config dict (self.get_config()); `notify` is an async callback used for
    ops-channel notices (crash relaunch, staged-binary swap).
    """

    def __init__(self, log, config: dict, notify: Callable[[str], Awaitable[None]]):
        self.log = log
        self._notify = notify
        self.cfg = (config or {}).get("bfdb", {}) or {}
        self.gci_cfg = (config or {}).get("gci", {}) or {}
        self.ops_key = ((config or {}).get("ops_api") or {}).get("api_key") or None
        # `bfdb.instances:` -- one entry per DCS server this bfdb fronts. Empty
        # (the default) keeps the old single-server shape, where the flat
        # netidx_base/stats_jsonl/... keys above describe the only server.
        self.instances_cfg = list(self.cfg.get("instances") or [])
        # Top-level, not under bfdb: the bot's own range links read it too.
        self.range_site_url = (config or {}).get("range_site_url") or None

        self._bfdb: Optional[subprocess.Popen] = None
        self._resolver: Optional[subprocess.Popen] = None
        # The `bfdb --worker` child (bfdb.worker: true), and what it was
        # started with, for a relaunch on its own.
        self._worker: Optional[subprocess.Popen] = None
        self._worker_launch: Optional[tuple] = None
        self._worker_last_start = 0.0
        self.worker_relaunches = 0
        self.worker_last_exit_code: Optional[int] = None
        # One lock around every stop -> swap -> start sequence (restart, bfdb
        # rollback, stats rebuild, fresh DB). Taken separately by stop() and
        # start(), two triggers (an OPS restart, a BFBinaries nudge per DCS
        # server, the updater's apply, the health supervisor) could interleave
        # and start a bfdb between another one's stop and swap.
        self._op_lock = asyncio.Lock()
        # A restart already waiting on _op_lock: a second request while one is
        # queued would only restart bfdb twice in a row, so it is folded in.
        self._restart_queued = False
        # The admin password of the last start(), for the graceful-shutdown
        # request when stop() is called without one (bot shutdown).
        self._admin_password: Optional[str] = None

        # health-supervision state (mirrors the old commands.py fields)
        self._fail_count = 0
        self._first_fail: Optional[float] = None
        self._last_restart = 0.0
        # "bfdb is not installed" was said; quiet until an exe appears
        self._missing_exe_noted = False
        # "bfdb is stuck" (a killed one won't exit) was said; quiet until it clears
        self._stuck_noted = False
        # The port the resolver listens on, from its config (see
        # _resolver_config); what the "is it up" checks probe.
        self._resolver_port = NETIDX_RESOLVER_PORT
        self._last_swap_note: Optional[str] = None

        # For the Ops page: when bfdb last came up, how often it has been
        # relaunched, and how the last one ended.
        self.started_at: Optional[float] = None
        self.relaunches = 0
        self._last_auto_db_restore = 0.0
        self.last_exit_code: Optional[int] = None

        # A freshly swapped bfdb.exe is on probation until it has answered
        # /api/health for `probation_minutes`. If it dies, or never comes up,
        # the previous exe and the pre-swap DB snapshot are put back. Persisted
        # so a bot restart mid-probation keeps watching.
        self.probation: Optional[dict] = None
        # Hooks the cog wires to the auto-updater: on_swapped(sidecar) and
        # on_rollback(tag, why). Both optional.
        self.on_swapped: Optional[Callable[[dict], None]] = None
        self.on_rollback: Optional[Callable[[Optional[str], str], None]] = None
        # probation / snapshot tuning (the cog copies these from autoupdate:)
        self.probation_minutes = 10.0
        self.unhealthy_minutes = 15.0
        self.db_snapshots_keep = 3
        self._load_probation()

    def reload_config(self, config: dict) -> None:
        """Pick up edited YAML (e.g. after a config upload) without recreating
        the manager. Takes effect on the next start()/restart()."""
        self.cfg = (config or {}).get("bfdb", {}) or {}
        self.gci_cfg = (config or {}).get("gci", {}) or {}
        self.ops_key = ((config or {}).get("ops_api") or {}).get("api_key") or None
        self.instances_cfg = list(self.cfg.get("instances") or [])
        self.range_site_url = (config or {}).get("range_site_url") or None

    # ---- config helpers ---------------------------------------------------

    @property
    def enabled(self) -> bool:
        return bool(self.cfg.get("manage"))

    @property
    def exe(self) -> str:
        return os.path.expandvars(self.cfg.get("exe", ""))

    @property
    def home(self) -> str:
        return os.path.expandvars(self.cfg.get("home", ""))

    @property
    def staging_dir(self) -> str:
        return os.path.expandvars(
            self.cfg.get("staging_dir") or os.path.join(self.home, "_staging")
        )

    @property
    def worker_enabled(self) -> bool:
        """`bfdb.worker: true`: run the voice/model services in their own
        `bfdb --worker` process. Off by default -- bfdb runs them itself."""
        return bool(self.cfg.get("worker"))

    @property
    def worker_listen(self) -> str:
        return str(self.cfg.get("worker_listen") or DEFAULT_WORKER_LISTEN)

    @property
    def gci_json_path(self) -> str:
        return os.path.join(self.home, "gci.json")

    @property
    def multi_instance(self) -> bool:
        """True when `bfdb.instances:` lists the DCS servers explicitly."""
        return bool(self.instances_cfg)

    @property
    def instances_json_path(self) -> str:
        return os.path.join(self.home, "instances.json")

    def _instance_gci_path(self, inst_id: str) -> str:
        return os.path.join(self.home, f"gci.{inst_id}.json")

    @property
    def api_url(self) -> str:
        # health checks always go to the loopback listener, not a public origin
        addr = self.cfg.get("listen_address") or DEFAULT_LISTEN_ADDRESS
        port = addr.rsplit(":", 1)[-1]
        return f"http://127.0.0.1:{port}"

    def _resolved(self, key: str) -> Optional[str]:
        val = self.cfg.get(key)
        if val in (None, ""):
            return None
        return os.path.expandvars(val)

    # ---- gci.json rendering --------------------------------------------------

    def gci_enabled(self) -> bool:
        return bool(self.gci_cfg.get("enabled"))

    def gci_effective(self, mask: bool = False) -> dict:
        """The dict that will be written to gci.json (camelCase)."""
        return _map_gci(self.gci_cfg, mask=mask)

    def _render_gci(self) -> bool:
        """Write (or remove) home/gci.json. Returns True if the file exists after."""
        path = self.gci_json_path
        if not self.gci_enabled():
            if os.path.exists(path):
                try:
                    os.remove(path)
                    self.log.info(f"FowlEngine/procman: GCI disabled -- removed {path}")
                except OSError as ex:
                    self.log.error(f"FowlEngine/procman: could not remove {path}: {ex}")
            return False
        payload = self.gci_effective(mask=False)
        payload["_generated"] = (
            f"rendered by FowlEngine/procman from fowlengine.yaml at {_now_tag()} UTC "
            f"-- do not edit by hand, edit the plugin YAML instead"
        )
        try:
            os.makedirs(self.home, exist_ok=True)
            tmp = path + ".tmp"
            with open(tmp, "w", encoding="utf-8") as fh:
                json.dump(payload, fh, indent=2)
            os.replace(tmp, path)
            self.log.info(f"FowlEngine/procman: rendered {path} from YAML")
            return True
        except OSError as ex:
            self.log.error(f"FowlEngine/procman: failed to write {path}: {ex}")
            return os.path.exists(path)

    def _render_gci_for(self, inst: dict) -> Optional[str]:
        """Render one instance's gci.json from its own `gci:` block, merged over
        the top-level one so shared settings (piper/whisper paths, units,
        brevity toggles) are written once and only the per-server bits --
        SRS port, frequencies, callsigns, EAM passwords -- are repeated.

        Returns the file path if GCI is on for this instance, else None (and
        removes any file left from a previous run with it enabled)."""
        inst_id = inst.get("id")
        path = self._instance_gci_path(inst_id)
        # Instance overrides merged over the shared block (`atc:` key by key).
        # An instance-level `enabled:` wins; otherwise inherit the global one
        # -- except on a `kind: range` instance, which is off unless its own
        # `gci:` turns it on (see effective_instance_gci).
        merged = effective_instance_gci(self.gci_cfg, inst)
        if (instance_kind(inst) == "range" and self.gci_cfg.get("enabled")
                and "enabled" not in (inst.get("gci") or {})):
            self.log.info(
                f"FowlEngine/procman: instance {inst_id} is kind: range -- not inheriting "
                f"gci.enabled from the shared block (set `gci: {{enabled: true}}` on the "
                f"instance to run a controller there)"
            )
        # A range's voice service is the military ATC, which needs the file
        # (SRS, whisper, Piper) whether or not GCI is on there.
        is_range = instance_kind(inst) == "range"
        if not merged.get("enabled") and not (is_range and range_atc_on(merged)):
            if os.path.exists(path):
                try:
                    os.remove(path)
                    self.log.info(f"FowlEngine/procman: GCI off for {inst_id} -- removed {path}")
                except OSError as ex:
                    self.log.error(f"FowlEngine/procman: could not remove {path}: {ex}")
            return None
        # bfdb's GciConfig has no defaults for the frequencies: a file without
        # them is rejected outright and GCI silently stays off for that server.
        # Catch it here, where we can say which instance is misconfigured.
        for single, multi in (("blue_freq_mhz", "blue_freqs"), ("red_freq_mhz", "red_freqs")):
            if is_range:
                break  # no GCI on a range: the controller frequencies are unused
            if merged.get(single) is None and not merged.get(multi):
                self.log.error(
                    f"FowlEngine/procman: instance {inst_id} has gci.enabled but neither "
                    f"`{single}` nor `{multi}` (set one in the top-level `gci:` block or this "
                    f"instance's override) -- bfdb will refuse the file and run this server "
                    f"without GCI"
                )
        payload = _map_gci(merged)
        payload["_generated"] = (
            f"rendered by FowlEngine/procman from fowlengine.yaml (instance {inst_id}) "
            f"at {_now_tag()} UTC -- do not edit by hand, edit the plugin YAML instead"
        )
        try:
            os.makedirs(self.home, exist_ok=True)
            tmp = path + ".tmp"
            with open(tmp, "w", encoding="utf-8") as fh:
                json.dump(payload, fh, indent=2)
            os.replace(tmp, path)
            self.log.info(f"FowlEngine/procman: rendered {path} from YAML")
            return path
        except OSError as ex:
            self.log.error(f"FowlEngine/procman: failed to write {path}: {ex}")
            return path if os.path.exists(path) else None

    def _validate_instance_kind(self, inst: dict) -> tuple[str, Optional[str]]:
        """(kind, range_jsonl) for one `bfdb.instances:` entry, logging what an
        operator would otherwise only find out from bfdb or an empty feed."""
        inst_id = inst.get("id")
        raw_kind = str(inst.get("kind") or "").strip().lower()
        if raw_kind and raw_kind not in INSTANCE_KINDS:
            self.log.error(
                f"FowlEngine/procman: instance {inst_id} has kind: {inst.get('kind')!r} -- "
                f"expected one of {', '.join(INSTANCE_KINDS)}; treating it as a campaign"
            )
        kind = instance_kind(inst)
        range_jsonl = _expand(inst.get("range_jsonl"))
        stats_jsonl = _expand(inst.get("stats_jsonl"))
        if kind == "range" and not range_jsonl:
            derived = default_range_jsonl(stats_jsonl)
            if derived:
                self.log.warning(
                    f"FowlEngine/procman: range instance {inst_id} has no `range_jsonl` -- "
                    f"using {derived} (next to its stats_jsonl, where bfrange writes it). "
                    f"Set range_jsonl explicitly to silence this."
                )
                range_jsonl = derived
            else:
                self.log.error(
                    f"FowlEngine/procman: range instance {inst_id} has neither `range_jsonl` "
                    f"nor `stats_jsonl` -- bfdb has nothing to ingest graded results from"
                )
        elif kind == "campaign" and range_jsonl:
            self.log.warning(
                f"FowlEngine/procman: instance {inst_id} sets range_jsonl but is not "
                f"kind: range -- passed through, but a campaign engine never writes one"
            )
        return kind, range_jsonl

    def _netidx_config_for(self, inst: dict) -> Optional[str]:
        """The netidx client config bfdb uses for one instance, or None for the
        shared default. `netidx_config:` names an existing file; `netidx_resolver:
        <ip>:<port>` has one rendered as <home>/netidx.<id>.json."""
        explicit = _expand(inst.get("netidx_config"))
        if explicit:
            return explicit
        resolver = str(inst.get("netidx_resolver") or "").strip()
        if not resolver:
            return None
        inst_id = inst.get("id")
        host, _, port = resolver.rpartition(":")
        if not host or not port.isdigit():
            self.log.error(
                f"FowlEngine/procman: instance {inst_id} has netidx_resolver: {resolver!r} -- "
                f"expected <LAN ip>:<port>, e.g. 192.168.1.60:4564; using the shared resolver"
            )
            return None
        if host in ("127.0.0.1", "localhost", "0.0.0.0"):
            self.log.error(
                f"FowlEngine/procman: instance {inst_id} has netidx_resolver: {resolver!r} -- "
                f"it must be the other PC's LAN address; using the shared resolver"
            )
            return None
        path = os.path.join(self.home, f"netidx.{inst_id}.json")
        client = {"base": "/", "addrs": [[resolver, "Anonymous"]], "default_auth": "Anonymous"}
        try:
            os.makedirs(self.home, exist_ok=True)
            tmp = path + ".tmp"
            with open(tmp, "w", encoding="utf-8") as fh:
                json.dump(client, fh, indent=2)
            os.replace(tmp, path)
        except OSError as ex:
            self.log.error(f"FowlEngine/procman: failed to write {path}: {ex}")
            return path if os.path.exists(path) else None
        return path

    def _warn_unreachable_paths(self, inst_id, entry: dict) -> None:
        """A network path bfdb cannot open is only ever an empty feed on the
        site; say so where an operator looks."""
        for key in ("stats_jsonl", "range_jsonl", "tacview_dir"):
            p = entry.get(key)
            if not p or not p.startswith(("\\\\", "//")):
                continue
            target = p if key == "tacview_dir" else os.path.dirname(p)
            if not os.path.isdir(target):
                self.log.error(
                    f"FowlEngine/procman: instance {inst_id}: {key} {p} is not reachable from "
                    f"this PC as the bot's account -- check the share on the DCS PC and the "
                    f"account's saved credentials (cmdkey). See deploy/range.md."
                )

    def _render_instances(self) -> Optional[str]:
        """Write home/instances.json from `bfdb.instances:` and return its path,
        or None in single-server mode (where the flat flags are used instead).

        Validation -- duplicate ids, shared netidx bases or shared UDP export
        ports -- is left to bfdb, which leaves out the later of two clashing
        instances, logs exactly which key clashed, and serves the rest.
        Rendering here only maps YAML keys onto the file's schema."""
        if not self.multi_instance:
            # Clean up a stale file so a downgrade to single-server mode can't
            # silently keep using the old instance list.
            if os.path.exists(self.instances_json_path):
                try:
                    os.remove(self.instances_json_path)
                except OSError:
                    pass
            return None
        entries = []
        for inst in self.instances_cfg:
            inst_id = inst.get("id")
            if not inst_id:
                self.log.error("FowlEngine/procman: an entry in bfdb.instances has no `id` -- skipped")
                continue
            gci_path = self._render_gci_for(inst)
            kind, range_jsonl = self._validate_instance_kind(inst)
            entry = {
                "id": inst_id,
                "label": inst.get("label") or inst_id,
                "base": inst.get("netidx_base") or None,
                "sortie": inst.get("sortie") or None,
                "stats_jsonl": _expand(inst.get("stats_jsonl")),
                "stats_dir": _expand(inst.get("stats_dir")),
                "engine_config": _expand(inst.get("engine_config")),
                "export_port": inst.get("export_port"),
                "srs_url": inst.get("srs_url") or None,
                "gci_config": gci_path,
                # The DCSServerBot server name, so the plugin can address this
                # instance as ?server=<name> without knowing bfdb's own ids.
                "dcs_server_name": inst.get("dcs_server_name") or None,
                # public: false -> a test/staging server. Hidden from the
                # dashboard's server selector for everyone but an admin, and
                # its rounds are left out of the all-time pilot totals so
                # testing can't inflate the public leaderboard.
                "public": bool(inst.get("public", True)),
                # Who the two sides are, for the war diary. Per instance
                # because the belligerents belong to the campaign, not to the
                # bfdb process. Unset -> bfdb names each side after the
                # country it started the campaign holding.
                "blue_faction": inst.get("blue_faction") or None,
                "red_faction": inst.get("red_faction") or None,
                "blue_adjective": inst.get("blue_adjective") or None,
                "red_adjective": inst.get("red_adjective") or None,
                # The war diary's pictures: where/when the war is, and the
                # look (over bfdb.news_image_style). Unset -> worked out from
                # the scenario / the default war-photo style.
                "news_image_setting": inst.get("news_image_setting") or None,
                "news_image_style": inst.get("news_image_style") or None,
                # The campaign's look: the dashboard theme ("redstorm") and
                # the name its masthead and the Discord posts carry. Unset ->
                # the Vector Strike look and the bfdb-wide name.
                "theme": inst.get("theme") or None,
                "brand_name": inst.get("brand_name") or None,
                # "campaign" (bflib) or "range" (bfrange). A range instance's
                # graded results come from range_jsonl (bfrange's
                # Logs/range.jsonl); its stats_jsonl still carries the
                # identity events. tacview_dir is where that server's Tacview
                # recordings land, for the debrief links on the range site.
                "kind": kind,
                "range_jsonl": range_jsonl,
                "tacview_dir": _expand(inst.get("tacview_dir")),
                # A DCS server on another PC with its own netidx resolver:
                # bfdb reaches that engine through this client config instead
                # of the shared one. See deploy/range.md, "Range on a second PC".
                "netidx_config": self._netidx_config_for(inst),
            }
            # Mutual TLS for that resolver, only with netidx_tls_resolver and
            # bfdb.netidx_tls both set (deploy/netidx-tls.md); absent, the
            # entry is what it always was.
            inst_tls = self._instance_tls(inst)
            if inst_tls:
                entry["netidx_tls"] = inst_tls
            self._warn_unreachable_paths(inst_id, entry)
            entries.append(entry)
        payload = {
            "_generated": (
                f"rendered by FowlEngine/procman from fowlengine.yaml at {_now_tag()} UTC "
                f"-- do not edit by hand, edit the plugin YAML instead"
            ),
            "default": self.cfg.get("default_instance") or (entries[0]["id"] if entries else None),
            "instances": entries,
        }
        try:
            os.makedirs(self.home, exist_ok=True)
            tmp = self.instances_json_path + ".tmp"
            with open(tmp, "w", encoding="utf-8") as fh:
                json.dump(payload, fh, indent=2)
            os.replace(tmp, self.instances_json_path)
            self.log.info(
                f"FowlEngine/procman: rendered {self.instances_json_path} "
                f"({len(entries)} instance(s))"
            )
            return self.instances_json_path
        except OSError as ex:
            self.log.error(f"FowlEngine/procman: failed to write {self.instances_json_path}: {ex}")
            return self.instances_json_path if os.path.exists(self.instances_json_path) else None

    # ---- staged binary swap ------------------------------------------------

    # `staging_dir=` below: bfdb.exe is staged once, in the global
    # bfdb.staging_dir (one bfdb per box). An engine DLL is staged per DCS
    # instance, in that instance's own BFBinaries staging_dir -- callers pass
    # it; None keeps the global directory (the old behaviour).

    def _pending_path(self, name: str, staging_dir: Optional[str] = None) -> str:
        return os.path.join(staging_dir or self.staging_dir, f"{name}.pending")

    def pending_info(self, name: str, staging_dir: Optional[str] = None) -> Optional[dict]:
        p = self._pending_path(name, staging_dir)
        if not os.path.exists(p):
            return None
        # cached per (path, size, mtime): the OPS page polls this every few
        # seconds and a staged bfdb.exe is tens of MB
        info = {"path": p, "size": os.path.getsize(p), "sha256": sha256_cached(p)}
        side = p + ".json"
        if os.path.exists(side):
            try:
                with open(side, "r", encoding="utf-8") as fh:
                    info.update(json.load(fh))
            except (OSError, ValueError):
                pass
        return info

    def cancel_pending(self, name: str, staging_dir: Optional[str] = None) -> bool:
        removed = False
        pending = self._pending_path(name, staging_dir)
        for p in (pending, pending + ".json"):
            if os.path.exists(p):
                try:
                    os.remove(p)
                    removed = True
                except OSError as ex:
                    self.log.error(f"FowlEngine/procman: could not remove {p}: {ex}")
        return removed

    def _prune_backups(self, live_path: str, keep: int = 5) -> None:
        d = os.path.dirname(live_path)
        base = os.path.basename(live_path)
        try:
            backups = sorted(
                (f for f in os.listdir(d) if f.startswith(f"{base}.backup-")),
                reverse=True,
            )
        except OSError:
            return
        for stale in backups[keep:]:
            try:
                os.remove(os.path.join(d, stale))
            except OSError:
                pass

    def apply_staged(self, name: str, live_path: str, keep: int = 5,
                     staging_dir: Optional[str] = None, fire_hooks: bool = True) -> Optional[str]:
        """Swap staging/<name>.pending over live_path after a timestamped backup.
        Returns a human-readable note if a swap happened, else None. Never raises
        -- on failure the live file is left untouched (or restored).

        For bfdb.exe (only ever called with bfdb stopped) the database is
        snapshotted first and the new exe goes on probation -- see
        supervise_tick().

        Blocking (a DB copy can take a while): async callers run it in an
        executor with fire_hooks=False and call _fire_swap_hook() back on the
        event loop, so the updater's state is only ever touched from there."""
        pending = self._pending_path(name, staging_dir)
        if not os.path.exists(pending):
            return None
        sidecar = {}
        try:
            with open(pending + ".json", "r", encoding="utf-8") as fh:
                sidecar = json.load(fh) or {}
        except (OSError, ValueError):
            pass
        live_path = os.path.expandvars(live_path)
        backup = f"{live_path}.backup-{_now_tag()}"
        is_bfdb = name == "bfdb.exe" and os.path.normcase(live_path) == os.path.normcase(self.exe)
        is_rollback = bool(sidecar.get("rollback"))
        snapshot = None
        if is_bfdb and not is_rollback:
            snapshot = self._snapshot_db(sidecar.get("tag"))
        try:
            if os.path.exists(live_path):
                shutil.copy2(live_path, backup)
            os.makedirs(os.path.dirname(live_path), exist_ok=True)
            os.replace(pending, live_path)
        except OSError as ex:
            self.log.error(f"FowlEngine/procman: staged swap of {name} failed: {ex}")
            if os.path.exists(backup) and not os.path.exists(live_path):
                try:
                    shutil.copy2(backup, live_path)
                except OSError:
                    pass
            return f"{icon('warning')} staged {name} swap FAILED ({ex}) -- kept the previous binary"
        self.cancel_pending(name, staging_dir)  # clears the sidecar
        self._prune_backups(live_path, keep)
        note = f"swapped in staged `{name}` (backup: `{os.path.basename(backup)}`)"
        if sidecar.get("tag"):
            note += f" -- release {sidecar['tag']}"
        if snapshot:
            note += f", DB snapshot `{os.path.basename(snapshot)}`"
        self.log.warning(f"FowlEngine/procman: {note}")
        self._last_swap_note = note
        if is_bfdb and not is_rollback:
            self.probation = {
                "tag": sidecar.get("tag"),
                "git": sidecar.get("git"),
                "source": sidecar.get("source") or "manual",
                "backup": backup if os.path.exists(backup) else None,
                "db_snapshot": snapshot,
                "swapped_at": time.time(),
                "healthy_at": None,
                "exits": 0,
            }
            self._save_probation()
            self._swap_hook_payload = {**sidecar, "sha256": sha256_of(live_path)}
            if fire_hooks:
                self._fire_swap_hook()
        return note

    _swap_hook_payload: Optional[dict] = None

    def _fire_swap_hook(self) -> None:
        payload, self._swap_hook_payload = self._swap_hook_payload, None
        if payload is None or not self.on_swapped:
            return
        try:
            self.on_swapped(payload)
        except Exception as ex:  # noqa: BLE001
            self.log.debug(f"FowlEngine/procman: on_swapped hook failed: {ex}")

    # ---- DB snapshots + bfdb probation ------------------------------------

    @property
    def db_path(self) -> str:
        return os.path.join(self.home, "bfdb")

    @property
    def backups_dir(self) -> str:
        return os.path.join(self.home, "_backups")

    def _snapshot_db(self, tag: Optional[str]) -> Optional[str]:
        """Copy the (stopped) sled DB aside before a new bfdb.exe touches it.
        bfdb persists bfprotocols types with positional bincode, so a build
        whose structs moved can leave a DB the old exe cannot read; this copy
        is what makes a bfdb rollback a real rollback. Keeps the newest few."""
        if not os.path.isdir(self.db_path):
            return None
        safe_tag = "".join(c if c.isalnum() or c in "-._" else "_" for c in (tag or "manual"))
        dest = os.path.join(self.backups_dir, f"db-{_now_tag()}-{safe_tag}")
        try:
            os.makedirs(self.backups_dir, exist_ok=True)
            shutil.copytree(self.db_path, dest)
        except Exception as ex:  # noqa: BLE001
            self.log.error(f"FowlEngine/procman: DB snapshot before the bfdb.exe swap failed ({ex}) -- "
                           f"swapping anyway, but a rollback will only restore the exe")
            shutil.rmtree(dest, ignore_errors=True)
            return None
        self.log.warning(f"FowlEngine/procman: DB snapshot -> {dest}")
        try:
            snaps = sorted(e.path for e in os.scandir(self.backups_dir)
                           if e.is_dir() and e.name.startswith("db-"))
            for stale in snaps[:-self.db_snapshots_keep]:
                shutil.rmtree(stale, ignore_errors=True)
        except OSError:
            pass
        return dest

    def db_restore_candidates(self) -> list[tuple[float, str, str]]:
        """Copies of the DB to restore from, newest first: (mtime, path, kind).
        `daily` = bfdb's own consistent export (`<db>.backups/<UTC>`), `swap` =
        the copy taken before a bfdb.exe swap (`_backups/db-*`)."""
        out: list[tuple[float, str, str]] = []
        for base, kind, ok in ((f"{self.db_path}.backups", "daily", lambda n: not n.endswith(".partial")),
                               (self.backups_dir, "swap", lambda n: n.startswith("db-"))):
            try:
                for e in os.scandir(base):
                    if e.is_dir() and ok(e.name):
                        out.append((e.stat().st_mtime, e.path, kind))
            except OSError:
                pass
        out.sort(reverse=True)
        return out

    async def restore_db(self, admin_password: str, prefer: str = "newest") -> str:
        """Put a good copy of the database back when bfdb can't open its own:
        stop bfdb, move the damaged DB aside (kept as `bfdb.damaged-<ts>`), copy
        the chosen backup in, start bfdb. What was recorded since the copy is
        re-read from stats.jsonl (the replay cursor lives in the DB). `prefer`:
        "newest", "daily" or "swap"."""
        cands = self.db_restore_candidates()
        if prefer in ("daily", "swap"):
            cands = [c for c in cands if c[2] == prefer]
        if not cands:
            return f"{icon('blocked')} no database copy to restore from (looked in `{self.db_path}.backups` and `{self.backups_dir}`)."
        _, src, kind = cands[0]
        async with self._op_lock:
            await self._stop_bfdb(admin_password)
            await self._stop_orphans(admin_password)
            await asyncio.sleep(3.0)
            tag = _now_tag()
            aside = None
            try:
                if os.path.isdir(self.db_path):
                    aside = f"{self.db_path}.damaged-{tag}"
                    os.rename(self.db_path, aside)
                await asyncio.get_running_loop().run_in_executor(None, lambda: shutil.copytree(src, self.db_path))
            except Exception as ex:  # noqa: BLE001
                if aside and not os.path.isdir(self.db_path):
                    try:
                        os.rename(aside, self.db_path)
                    except OSError:
                        pass
                await self._start_unlocked(admin_password)
                return f"{icon('blocked')} DB restore failed ({ex}); put back what was there and restarted."
            await self._start_unlocked(admin_password)
        msg = (f"{icon('rollback')} **bfdb database restored** from the {kind} copy `{os.path.basename(src)}`"
               + (f"; the damaged one is kept as `{os.path.basename(aside)}`" if aside else "")
               + ". Stats since the copy are re-read from stats.jsonl.")
        self.log.warning(f"FowlEngine/procman: {msg}")
        return msg

    def list_backups(self) -> dict:
        """For the Ops page: exe backups next to bfdb.exe and the DB snapshots."""
        out: dict = {"bfdb_exe": [], "db_snapshots": []}
        exe_dir, exe_base = os.path.dirname(self.exe), os.path.basename(self.exe)
        try:
            for f in sorted(os.listdir(exe_dir), reverse=True):
                if f.startswith(f"{exe_base}.backup-"):
                    p = os.path.join(exe_dir, f)
                    out["bfdb_exe"].append({"name": f, "size": os.path.getsize(p),
                                            "mtime": os.path.getmtime(p)})
        except OSError:
            pass
        try:
            for e in sorted(os.scandir(self.backups_dir), key=lambda e: e.name, reverse=True):
                if e.is_dir() and e.name.startswith("db-"):
                    out["db_snapshots"].append({"name": e.name, "mtime": e.stat().st_mtime})
        except OSError:
            pass
        return out

    @property
    def _probation_file(self) -> str:
        return os.path.join(self.staging_dir, "bfdb-probation.json")

    def _load_probation(self) -> None:
        try:
            with open(self._probation_file, "r", encoding="utf-8") as fh:
                doc = json.load(fh)
            self.probation = doc if isinstance(doc, dict) and doc else None
        except (OSError, ValueError):
            self.probation = None

    def _save_probation(self) -> None:
        try:
            os.makedirs(self.staging_dir, exist_ok=True)
            if self.probation:
                with open(self._probation_file, "w", encoding="utf-8") as fh:
                    json.dump(self.probation, fh, indent=2)
            elif os.path.exists(self._probation_file):
                os.remove(self._probation_file)
        except OSError as ex:
            self.log.debug(f"FowlEngine/procman: probation state not saved: {ex}")

    async def rollback_bfdb(self, admin_password: str, why: str) -> str:
        """Put the previous bfdb.exe back -- and, when this swap took one, the
        DB snapshot from right before it (the broken build's DB is kept as
        bfdb.failed-<ts> for a post-mortem). Stats written since the swap are
        not lost: the JSONL cursor lives in the DB too, so the restored DB
        re-ingests them from the stats log, and the idempotency guards keep
        that from double-counting."""
        p = self.probation or {}
        backup = p.get("backup")
        if not backup:
            exe_dir, base = os.path.dirname(self.exe), os.path.basename(self.exe)
            try:
                cands = sorted((f for f in os.listdir(exe_dir) if f.startswith(f"{base}.backup-")),
                               reverse=True)
            except OSError:
                cands = []
            backup = os.path.join(exe_dir, cands[0]) if cands else None
        if not backup or not os.path.exists(backup):
            self.probation = None
            self._save_probation()
            return f"{icon('blocked')} bfdb rollback wanted ({why}) but there is no bfdb.exe backup to restore."
        async with self._op_lock:
            return await self._rollback_bfdb_locked(admin_password, why, p, backup)

    async def _rollback_bfdb_locked(self, admin_password: str, why: str, p: dict, backup: str) -> str:
        await self._stop_bfdb(admin_password)
        await self._stop_orphans(admin_password)
        await asyncio.sleep(3.0)
        tag = _now_tag()
        notes = []
        try:
            failed_exe = f"{self.exe}.failed-{tag}"
            if os.path.exists(self.exe):
                os.replace(self.exe, failed_exe)
            shutil.copy2(backup, self.exe)
            notes.append(f"exe ← `{os.path.basename(backup)}`")
        except OSError as ex:
            await self._start_unlocked(admin_password)
            return f"{icon('blocked')} bfdb rollback failed while restoring the exe ({ex}); restarted what was there."
        snap = p.get("db_snapshot")
        if snap and os.path.isdir(snap):
            try:
                if os.path.isdir(self.db_path):
                    os.rename(self.db_path, f"{self.db_path}.failed-{tag}")
                await asyncio.get_running_loop().run_in_executor(
                    None, lambda: shutil.copytree(snap, self.db_path))
                notes.append(f"DB ← `{os.path.basename(snap)}`")
            except Exception as ex:  # noqa: BLE001
                notes.append(f"DB restore FAILED ({ex}) -- running the old exe on the current DB")
        rel = p.get("tag")
        self.probation = None
        self._save_probation()
        # Before start(): the hook pulls this release out of every staging
        # dir, so start() can't swap the same bad build straight back in.
        if self.on_rollback:
            try:
                self.on_rollback(rel, why)
            except Exception as ex:  # noqa: BLE001
                self.log.debug(f"FowlEngine/procman: on_rollback hook failed: {ex}")
        await self._start_unlocked(admin_password)
        msg = (f"{icon('rollback')} **bfdb rolled back** -- {why}. " + "; ".join(notes)
               + (f". Release {rel} is marked bad." if rel else "."))
        self.log.error(f"FowlEngine/procman: {msg}")
        return msg

    async def _probation_tick(self, healthy: bool, admin_password: str) -> bool:
        """Returns True if it handled the tick (rolled back), so the normal
        relaunch logic doesn't also fire."""
        p = self.probation
        if not p:
            return False
        now = time.time()
        if healthy:
            if not p.get("healthy_at"):
                p["healthy_at"] = now
                self._save_probation()
            elif now - p["healthy_at"] >= self.probation_minutes * 60:
                self.probation = None
                self._save_probation()
                await self._safe_notify(f"{icon('good')} bfdb {p.get('tag') or '(manual upload)'} passed probation.")
            return False
        if self._bfdb is not None and self._bfdb.poll() is not None:
            # died on the new build: that's the clearest signal there is.
            # Only a process that exited on its own counts -- `_bfdb` is None
            # after one of our own stops, and reading that as a crash rolled
            # the live box back (exe AND database) when two DCS servers each
            # asked for a bfdb cycle a few seconds apart.
            p["exits"] = p.get("exits", 0) + 1
            self._save_probation()
            # A database bfdb cannot open is the files on disk, not the new
            # build: rolling back put the previous exe on the pre-swap DB and
            # marked a good release bad (Dec 21: v3.23 was thrown out that way
            # and the box went back to a build with the stats-backlog crash).
            # Restore a good copy and keep the new exe; once only, so a build
            # that really does break the DB still gets rolled back next exit.
            if not p.get("db_restored") and self._boot_says_db_damaged() and self.db_restore_candidates():
                p["db_restored"] = True
                self._save_probation()
                await self._safe_notify(await self.restore_db(admin_password))
                return True
            why = f"the new bfdb.exe exited (code {self.last_exit_code})"
            await self._safe_notify(await self.rollback_bfdb(admin_password, why))
            return True
        if not p.get("healthy_at") and now - p["swapped_at"] >= self.unhealthy_minutes * 60:
            why = f"the new bfdb.exe never answered /api/health in {self.unhealthy_minutes:.0f} min"
            await self._safe_notify(await self.rollback_bfdb(admin_password, why))
            return True
        return False

    # ---- bfdb arg list ---------------------------------------------------

    def _build_args(self, admin_password: str, gci_file_exists: bool,
                    instances_file: Optional[str] = None) -> list[str]:
        c = self.cfg
        args: list[str] = [
            "--db", os.path.join(self.home, "bfdb"),
            "--listen-address", c.get("listen_address") or DEFAULT_LISTEN_ADDRESS,
            "--site-address", c.get("site_address") or DEFAULT_SITE_ADDRESS,
            "--admin-username", c.get("admin_username", "admin"),
            "--admin-password", admin_password,
        ]
        # Flags that describe the whole bfdb process, whatever it fronts.
        pairs = {
            "--config": self._resolved("config"),
            "--intel-dir": self._resolved("intel_dir"),
            "--log-file": self._resolved("log_file"),
            **self._model_flags(),
            # The public origin of THIS bfdb, for absolute card-image URLs in
            # the range's Discord embeds. bfdb defaults to the campaign box's
            # api.vectorstrike.org, which is wrong on a range box of its own.
            "--public-api-url": (c.get("public_api_url") or None),
            "--range-site-url": self.range_site_url,
            # The public snapshot the front ends fall back on while this box
            # is down (bfdb/src/snapshot.rs, deploy/snapshot-fallback.md).
            # Off unless an endpoint is set. The two bucket keys go in through
            # the environment (_bfdb_env), never on the command line.
            "--snapshot-endpoint": (c.get("snapshot_endpoint") or None),
            "--snapshot-bucket": (c.get("snapshot_bucket") or None),
            "--snapshot-public-url": (c.get("snapshot_public_url") or None),
            "--snapshot-interval": _opt_int(c.get("snapshot_interval")),
            "--snapshot-prefix": (c.get("snapshot_prefix") or None),
            "--snapshot-region": (c.get("snapshot_region") or None),
            # Mutual TLS to the shared resolver (deploy/netidx-tls.md); None,
            # and so no flag, unless bfdb.netidx_tls is set.
            "--netidx-tls": self._render_bfdb_tls(),
        }
        if instances_file:
            # Multi-instance: every per-server path/port/base lives in the file,
            # and bfdb refuses to start if the single-server flags are also
            # passed -- so they are deliberately not added here.
            pairs["--instances"] = instances_file
        else:
            pairs.update({
                "--stats-jsonl": self._resolved("stats_jsonl"),
                "--stats-dir": self._resolved("stats_dir"),
                "--engine-config": self._resolved("engine_config"),
                "--srs-url": (c.get("srs_url") or None),
                "--base": (c.get("netidx_base") or None),
                "--sortie": (c.get("sortie") or None),
            })
            if c.get("export_port"):
                pairs["--export-port"] = str(c["export_port"])
        for flag, val in pairs.items():
            if val:
                args += [flag, val]
        if gci_file_exists and not instances_file:
            args += ["--gci-config", self.gci_json_path]
        for origin in c.get("cors_origins", []) or []:
            args += ["--cors-origin", origin]
        # One sign-in across the sites (bfdb/src/shared_login.rs): the
        # campaign bfdb sets cookie_domain; the range's also sets auth_peer.
        if c.get("cookie_domain"):
            args += ["--cookie-domain", c["cookie_domain"]]
        if c.get("auth_peer"):
            args += ["--auth-peer", c["auth_peer"]]
        dbot_url = c.get("dcsserverbot_url")
        dbot_key = c.get("dcsserverbot_api_key")
        if dbot_url and dbot_key:
            args += ["--dcsserverbot-url", dbot_url, "--dcsserverbot-api-key", dbot_key]
        cid = c.get("discord_client_id")
        csecret = c.get("discord_client_secret")
        if cid and csecret:
            args += [
                "--discord-client-id", cid,
                "--discord-client-secret", csecret,
                "--discord-redirect-uri", c.get("discord_redirect_uri", ""),
                "--discord-guild-id", str(c.get("discord_guild_id", "")),
                "--discord-admin-role-id", str(c.get("discord_admin_role_id", "")),
            ]
        if self.worker_enabled:
            # The voice and model services move to `bfdb --worker`; an exe
            # that predates the flag drops it and keeps them (_start_unlocked).
            args += ["--worker-mode", "external", "--worker-listen", self.worker_listen]
        # Every value as text: an id YAML read as a number (`discord_client_id:
        # 1561...` unquoted) is an int, which neither the command line nor the
        # log redaction can take -- bfdb then never starts.
        return [str(a) for a in args]

    def _model_flags(self) -> dict:
        """The war diary's writer and pictures. bfdb takes them in either
        mode (it keeps the pictures' caps and store); the worker takes them
        to make the calls."""
        c = self.cfg
        return {
            # The war diary's writer. Omit all three and bfdb still files a
            # dispatch every day, from its own template bank. The key goes in
            # through the environment (_bfdb_env), not the command line, where
            # any local process could read it.
            "--news-llm-url": (c.get("news_llm_url") or None),
            "--news-llm-model": (c.get("news_llm_model") or None),
            # One picture per filed dispatch (bfdb/src/news_image.rs):
            # provider pollinations | cloudflare | openai. Off unless a
            # provider (or a cloudflare account id / openai url or key) is set.
            # The key / token goes in through the environment like the
            # writer's, never on the command line.
            "--news-image-provider": (c.get("news_image_provider") or None),
            "--news-image-cf-account-id": (c.get("news_image_cf_account_id") or None),
            "--news-image-steps": _opt_int(c.get("news_image_steps")),
            "--news-image-fallback": (c.get("news_image_fallback") or None),
            "--news-image-min-interval": _opt_int(c.get("news_image_min_interval")),
            "--news-image-url": (c.get("news_image_url") or None),
            "--news-image-model": (c.get("news_image_model") or None),
            "--news-image-size": (c.get("news_image_size") or None),
            "--news-image-quality": (c.get("news_image_quality") or None),
            "--news-image-style": (c.get("news_image_style") or None),
            "--news-image-daily-per-instance": _opt_int(c.get("news_image_daily_per_instance")),
            "--news-image-daily-global": _opt_int(c.get("news_image_daily_global")),
        }

    def _worker_log_file(self) -> Optional[str]:
        """The worker logs beside bfdb: Logs/bfdb.log -> Logs/bfdb-worker.log."""
        lf = self._resolved("log_file")
        if not lf:
            return None
        root, ext = os.path.splitext(lf)
        return f"{root}-worker{ext or '.log'}"

    def _build_worker_args(self, gci_file_exists: bool, instances_file: Optional[str] = None) -> list[str]:
        """`bfdb.exe --worker`: the same instances, GCI configs and model
        settings bfdb would have used, and none of bfdb's own secrets (admin
        password, Discord, DCSServerBot keys). `--db` is only where the link's
        shared secret file lives (<db>.worker-secret); the worker never opens
        the database."""
        c = self.cfg
        args: list = [
            "--worker",
            "--db", os.path.join(self.home, "bfdb"),
            "--worker-url", f"ws://{self.worker_listen}/internal/worker",
        ]
        pairs = {"--config": self._resolved("config"), "--log-file": self._worker_log_file(), **self._model_flags()}
        if instances_file:
            pairs["--instances"] = instances_file
        else:
            pairs.update({"--base": (c.get("netidx_base") or None), "--sortie": (c.get("sortie") or None)})
        for flag, val in pairs.items():
            if val:
                args += [flag, val]
        if gci_file_exists and not instances_file:
            args += ["--gci-config", self.gci_json_path]
        return [str(a) for a in args]

    def _supported_flags(self, exe: str) -> Optional[set]:
        """The long flags `exe --help` lists, cached per exe file (path, size,
        mtime). None when it can't be read -- then nothing is filtered."""
        try:
            st = os.stat(exe)
        except OSError:
            return None
        key = (exe, st.st_size, st.st_mtime)
        cache = getattr(self, "_flag_cache", None)
        if cache and cache[0] == key:
            return cache[1]
        flags = None
        try:
            r = subprocess.run([exe, "--help"], capture_output=True, timeout=15,
                               creationflags=getattr(subprocess, "CREATE_NO_WINDOW", 0) if os.name == "nt" else 0)
            found = set(re.findall(r"--[a-z0-9][a-z0-9-]*", (r.stdout or b"").decode("utf-8", "replace")))
            flags = found or None
        except (OSError, subprocess.SubprocessError) as ex:
            self.log.warning(f"FowlEngine/procman: could not read {exe} --help ({ex}); passing every flag")
        self._flag_cache = (key, flags)
        return flags

    def _bfdb_env(self) -> dict:
        """bfdb's environment: the bot's, plus the secrets bfdb can read from
        the environment instead of its command line: BFDB_NEWS_LLM_KEY
        (bfdb/src/news_llm.rs), BFDB_NEWS_IMAGE_KEY (news_image.rs) and the
        snapshot's BFDB_SNAPSHOT_ACCESS_KEY_ID / _SECRET_ACCESS_KEY; the
        other secrets still go as flags until bfdb reads them from the
        environment too."""
        env = dict(os.environ)
        key = self.cfg.get("news_llm_key")
        if key:
            env["BFDB_NEWS_LLM_KEY"] = str(key)
        # The range ATC's language model (bfdb/src/milatc/llm.rs).
        atc_key = self.cfg.get("atc_llm_key")
        if atc_key:
            env["BFDB_ATC_LLM_KEY"] = str(atc_key)
        # The range ATC's speech service (OpenAI / ElevenLabs voices).
        tts_key = self.cfg.get("atc_tts_key")
        if tts_key:
            env["BFDB_ATC_TTS_KEY"] = str(tts_key)
        # The read token for /api/logs/* (bfdb/src/logs.rs): what the auto-fix
        # runner (deploy/autofix) and Claude read the issue report with.
        # bfdb serves no log endpoint without one.
        log_token = self.cfg.get("log_read_token")
        if log_token:
            env["BFDB_LOG_READ_TOKEN"] = str(log_token)
        # The Postgres copy of the history (bfdb/src/history): a connection
        # string with a password in it.
        history_dsn = self.cfg.get("history_pg_dsn")
        if history_dsn:
            env["BFDB_HISTORY_PG_DSN"] = str(history_dsn)
        image_key = self.cfg.get("news_image_key")
        if image_key:
            env["BFDB_NEWS_IMAGE_KEY"] = str(image_key)
        # The public snapshot's bucket keys (bfdb/src/snapshot.rs). Unset in
        # the YAML, a BFDB_SNAPSHOT_* the bot itself inherited still applies.
        for yaml_key, var in (("snapshot_access_key_id", "BFDB_SNAPSHOT_ACCESS_KEY_ID"),
                              ("snapshot_secret_access_key", "BFDB_SNAPSHOT_SECRET_ACCESS_KEY")):
            val = self.cfg.get(yaml_key)
            if val:
                env[var] = str(val)
        # bfdb's OPS proxy calls use this key when set (--ops-api-key /
        # BFDB_OPS_API_KEY), falling back to dcsserverbot_api_key -- so a
        # separate ops_api.api_key doesn't lock the dashboard's OPS page out.
        if self.ops_key:
            env["BFDB_OPS_API_KEY"] = str(self.ops_key)
        if self.worker_enabled:
            # The model and voice calls are the worker's: their keys go to it
            # alone (_worker_env), not to the process holding the sessions.
            for var in _WORKER_ONLY_ENV:
                env.pop(var, None)
        return env

    def _worker_env(self) -> dict:
        """The worker's environment: the bot's, plus the model, picture and
        voice keys, and nothing of bfdb's own (snapshot bucket, OPS key)."""
        env = dict(os.environ)
        env.pop("BFDB_HISTORY_PG_DSN", None)
        for yaml_key, var in (("news_llm_key", "BFDB_NEWS_LLM_KEY"), ("atc_llm_key", "BFDB_ATC_LLM_KEY"),
                              ("atc_tts_key", "BFDB_ATC_TTS_KEY"), ("news_image_key", "BFDB_NEWS_IMAGE_KEY")):
            val = self.cfg.get(yaml_key)
            if val:
                env[var] = str(val)
        return env

    # ---- lifecycle -----------------------------------------------------

    def is_running(self) -> bool:
        return self._bfdb is not None and self._bfdb.poll() is None

    @property
    def busy(self) -> bool:
        """A deliberate stop/swap/start (restart, rollback, rebuild) is under
        way, so bfdb being unreachable right now is expected."""
        return self._op_lock.locked()

    def worker_running(self) -> bool:
        return self._worker is not None and self._worker.poll() is None

    async def process_info(self) -> dict:
        """bfdb + resolver state for the Ops page."""
        running = self.is_running()
        # hashing a 50 MB exe must not stall the bot's event loop (the first
        # call per file; sha256_cached remembers it after that)
        exe_sha, pending = await asyncio.get_running_loop().run_in_executor(
            None, lambda: (sha256_cached(self.exe) if self.exe else None, self.pending_info("bfdb.exe")))
        return {
            "managed": self.enabled,
            "exe": self.exe,
            "home": self.home,
            "running": running,
            "pid": self._bfdb.pid if running else None,
            "healthy": await self.health_ok() if self.enabled else None,
            "started_at": self.started_at,
            "uptime_secs": int(time.time() - self.started_at) if (running and self.started_at) else None,
            "relaunches": self.relaunches,
            "last_exit_code": self.last_exit_code,
            "failing_checks": self._fail_count,
            "resolver_listening": _port_listening("127.0.0.1", self._resolver_port, 0.5),
            "resolver_owned": self._resolver is not None and self._resolver.poll() is None,
            "last_swap": self._last_swap_note,
            "probation": self.probation,
            "exe_sha256": exe_sha,
            "pending": pending,
            "worker": {
                "enabled": self.worker_enabled,
                "running": self.worker_running(),
                "pid": self._worker.pid if self.worker_running() else None,
                "relaunches": self.worker_relaunches,
                "last_exit_code": self.worker_last_exit_code,
            },
        }

    def _redact(self, args: list[str]) -> str:
        out, redact_next = [], False
        for a in args:
            if redact_next:
                out.append("***")
                redact_next = False
                continue
            flag, eq, _val = a.partition("=")
            if _SECRET_FLAG_RE.match(flag):
                if eq:
                    out.append(f"{flag}=***")  # --flag=value spelling
                else:
                    out.append(a)
                    redact_next = True
                continue
            out.append(a)
        return " ".join(out)

    # ---- netidx TLS (opt-in) ---------------------------------------------

    def netidx_tls(self) -> Optional[dict]:
        """`bfdb.netidx_tls:` with its paths worked out, or None when TLS is off
        -- the block is absent, the default and today's Anonymous netidx -- or
        unusable (said in the log, and then also off: a half-made TLS setup
        must not take the resolver down). deploy/netidx-tls.md.

        `dir` holds `ca.pem` and `<name>.crt` / `<name>.key` for each name:
        `identity` (bfdb's own) and `resolver` (the resolver procman runs on
        this box). Without `resolver` that shared resolver stays Anonymous and
        only instances naming a TLS resolver of their own
        (`netidx_tls_resolver`) use TLS: the range-first rollout. `grant` names
        the other identities (the engines) the resolver gives full access,
        besides bfdb's; `perms` replaces the generated permissions outright."""
        t = self.cfg.get("netidx_tls")
        if not t:
            return None
        if not isinstance(t, dict):
            self.log.error("FowlEngine/procman: bfdb.netidx_tls must be a mapping -- netidx stays Anonymous")
            return None
        d = _expand(t.get("dir"))
        resolver = str(t.get("resolver") or "").strip()
        identity = str(t.get("identity") or "").strip()
        if not (d and identity):
            self.log.error(
                "FowlEngine/procman: bfdb.netidx_tls needs dir and identity -- netidx stays Anonymous"
            )
            return None
        domain = str(t.get("domain") or "").strip(".") or resolver.rsplit(".", 1)[-1]
        if resolver and not _tls_under(resolver, domain):
            self.log.error(
                f"FowlEngine/procman: bfdb.netidx_tls.resolver {resolver!r} is not under domain {domain!r} "
                f"-- netidx stays Anonymous"
            )
            return None
        grant = t.get("grant") or []
        if isinstance(grant, str):
            grant = [grant]
        return {
            "dir": d,
            "trusted": _expand(t.get("trusted")) or os.path.join(d, "ca.pem"),
            "resolver": resolver or None,
            "identity": identity,
            "domain": str(t.get("domain") or "").strip(".") or None,
            "grant": [str(g).strip() for g in grant if str(g).strip()],
            "perms": t.get("perms") if isinstance(t.get("perms"), dict) else None,
            "askpass": _expand(t.get("askpass")),
        }

    def _tls_client_block(self, tls: dict, resolver_name: str) -> dict:
        """bfdb's TLS block for a resolver called `resolver_name`: the shape of
        fowlbg::netidx::Tls (`--netidx-tls`, an instance's `netidx_tls`)."""
        d, ident = tls["dir"], tls["identity"]
        out = {
            "trusted": tls["trusted"],
            "certificate": os.path.join(d, f"{ident}.crt"),
            "private_key": os.path.join(d, f"{ident}.key"),
            "resolver_name": resolver_name,
        }
        if tls["domain"]:
            out["domain"] = tls["domain"]
        if tls["askpass"]:
            out["askpass"] = tls["askpass"]
        return out

    def _write_json(self, path: str, payload: dict) -> Optional[str]:
        """Write `payload` to `path` atomically; the path, or None if it failed
        and there is no older copy."""
        try:
            os.makedirs(os.path.dirname(path), exist_ok=True)
            tmp = path + ".tmp"
            with open(tmp, "w", encoding="utf-8") as fh:
                json.dump(payload, fh, indent=2)
            os.replace(tmp, path)
            return path
        except OSError as ex:
            self.log.error(f"FowlEngine/procman: failed to write {path}: {ex}")
            return path if os.path.exists(path) else None

    def _render_bfdb_tls(self) -> Optional[str]:
        """`--netidx-tls`: <home>/netidx-tls.bfdb.json for the shared resolver,
        or None with TLS off."""
        tls = self.netidx_tls()
        if not tls or not tls["resolver"] or not self.home:
            return None
        return self._write_json(
            os.path.join(self.home, "netidx-tls.bfdb.json"), self._tls_client_block(tls, tls["resolver"])
        )

    def _instance_tls(self, inst: dict) -> Optional[dict]:
        """An instance's `netidx_tls` for bfdb: set when it names its resolver's
        TLS name (`netidx_tls_resolver:`, a range PC whose resolver runs TLS).
        Unset, the instance follows the shared resolver (`--netidx-tls`) when it
        has no netidx_config/netidx_resolver of its own, else stays Anonymous."""
        name = str(inst.get("netidx_tls_resolver") or "").strip()
        if not name:
            return None
        tls = self.netidx_tls()
        if not tls:
            self.log.error(
                f"FowlEngine/procman: instance {inst.get('id')} sets netidx_tls_resolver but bfdb.netidx_tls "
                f"is not set up -- this instance stays Anonymous"
            )
            return None
        if tls["domain"] and not _tls_under(name, tls["domain"]):
            self.log.error(
                f"FowlEngine/procman: instance {inst.get('id')}: netidx_tls_resolver {name!r} is not under "
                f"bfdb.netidx_tls.domain {tls['domain']!r} -- this instance stays Anonymous"
            )
            return None
        return self._tls_client_block(tls, name)

    def _tls_resolver_config(self, tls: dict) -> Optional[str]:
        """<home>/netidx-resolver.tls.json, rewritten on every start from
        `bfdb.netidx_tls` (the Anonymous netidx-resolver.json is left as it is,
        for rolling back). Loopback, like the Anonymous one."""
        d, name = tls["dir"], tls["resolver"]
        perms = tls["perms"]
        if perms is None:
            everyone = [tls["identity"], *tls["grant"]]
            perms = {"/": {i: "swlpd" for i in everyone}}
        cfg = {
            "parent": None,
            "children": [],
            "member_servers": [{
                "pid_file": "",
                "addr": f"127.0.0.1:{NETIDX_RESOLVER_PORT}",
                "max_connections": 768,
                "hello_timeout": 10,
                "reader_ttl": 60,
                "writer_ttl": 120,
                "id_map_type": "DoNotMap",
                "auth": {"Tls": {
                    "name": name,
                    "trusted": tls["trusted"],
                    "certificate": os.path.join(d, f"{name}.crt"),
                    "private_key": os.path.join(d, f"{name}.key"),
                }},
            }],
            "perms": perms,
        }
        path = self._write_json(os.path.join(self.home, "netidx-resolver.tls.json"), cfg)
        if path:
            self.log.info(f"FowlEngine/procman: netidx TLS resolver config {path} (resolver {name})")
        return path

    # ---- netidx resolver -------------------------------------------------

    @property
    def netidx_install_path(self) -> Optional[str]:
        """Where a staged netidx.exe goes: `bfdb.netidx_exe`, else
        <home>/netidx.exe. None without either."""
        explicit = self._resolved("netidx_exe")
        if explicit:
            return explicit
        return os.path.join(self.home, "netidx.exe") if self.home else None

    def _netidx_cmd(self) -> str:
        """The resolver binary: `bfdb.netidx_exe`, else <home>/netidx.exe once
        one is there (a fresh box gets it from the release), else `netidx` on
        PATH (a box set up with `cargo install netidx-tools`). A bare name is
        looked up from the bot's own folder on Windows, not from `home`, hence
        the full path."""
        local = self.netidx_install_path
        if local and (self._resolved("netidx_exe") or os.path.exists(local)):
            return local
        return "netidx"

    def _resolver_config(self) -> Optional[str]:
        """`bfdb.netidx_resolver_config`, else a loopback-only one written to
        <home>/netidx-resolver.json the first time (resolver-server will not
        start without -c). With `bfdb.netidx_tls` set it is the TLS one,
        <home>/netidx-resolver.tls.json, instead."""
        rcfg = self._resolved("netidx_resolver_config")
        tls = self.netidx_tls()
        if tls and tls["resolver"] and rcfg:
            self.log.warning(
                f"FowlEngine/procman: bfdb.netidx_tls is set but netidx_resolver_config names your own "
                f"resolver config ({rcfg}) -- procman leaves it alone, so switch its member server and "
                f"perms to TLS yourself (deploy/netidx-tls.md)"
            )
        if rcfg or not self.home:
            return rcfg
        if tls and tls["resolver"]:
            return self._tls_resolver_config(tls)
        path = os.path.join(self.home, "netidx-resolver.json")
        if not os.path.exists(path):
            cfg = {
                "parent": None,
                "children": [],
                "member_servers": [{
                    "pid_file": "",
                    "addr": f"127.0.0.1:{NETIDX_RESOLVER_PORT}",
                    "max_connections": 768,
                    "hello_timeout": 10,
                    "reader_ttl": 60,
                    "writer_ttl": 120,
                    "id_map_type": "DoNotMap",
                    "auth": "Anonymous",
                }],
                "perms": {"/": {"Anonymous": "swlpd"}},
            }
            try:
                os.makedirs(self.home, exist_ok=True)
                with open(path, "w", encoding="utf-8") as fh:
                    json.dump(cfg, fh, indent=4)
                self.log.info(f"FowlEngine/procman: wrote a loopback netidx resolver config to {path}")
            except OSError as ex:
                self.log.error(f"FowlEngine/procman: failed to write {path}: {ex}")
                return None
        return path

    @staticmethod
    def _resolver_port_of(rcfg: Optional[str]) -> int:
        """The port the resolver config says it listens on (its first member
        server's `addr`), else netidx's usual 4564."""
        if rcfg:
            try:
                with open(rcfg, "r", encoding="utf-8") as fh:
                    addr = str(json.load(fh)["member_servers"][0]["addr"])
                port = addr.rpartition(":")[2]
                if port.isdigit():
                    return int(port)
            except (OSError, ValueError, KeyError, IndexError, TypeError):
                pass
        return NETIDX_RESOLVER_PORT

    def _ensure_client_config(self) -> None:
        """bfdb, and bfrange inside DCS (the same Windows account), read
        netidx's default client config and refuse to start without one. A box
        set up by hand has had one since day one; a fresh box has none, so the
        loopback one is written where netidx looks first,
        %APPDATA%\\netidx\\client.json. An existing one is never touched."""
        if os.environ.get("NETIDX_CFG"):
            return
        appdata = os.environ.get("APPDATA")
        if not appdata:
            return
        path = os.path.join(appdata, "netidx", "client.json")
        others = [
            os.path.join(os.path.expanduser("~"), ".config", "netidx", "client.json"),
            r"C:\netidx\client.json",
        ]
        if any(os.path.exists(c) for c in [path, *others]):
            return
        client = {
            "base": "/",
            "addrs": [[f"127.0.0.1:{self._resolver_port}", "Anonymous"]],
            "default_auth": "Anonymous",
        }
        try:
            os.makedirs(os.path.dirname(path), exist_ok=True)
            with open(path, "w", encoding="utf-8") as fh:
                json.dump(client, fh, indent=2)
            self.log.warning(f"FowlEngine/procman: no netidx client config on this PC -- wrote a loopback one to {path}")
        except OSError as ex:
            self.log.error(f"FowlEngine/procman: failed to write {path}: {ex} -- bfdb will not start without one")

    async def _start_resolver(self) -> None:
        # One resolver serves every instance -- they are kept apart by their
        # distinct netidx bases, not by separate resolvers.
        if self.multi_instance:
            if not any(i.get("netidx_base") for i in self.instances_cfg):
                return
        elif not self.cfg.get("netidx_base"):
            return
        override = self.cfg.get("netidx_resolver_cmd")
        rcfg = None if override else self._resolver_config()
        self._resolver_port = port = self._resolver_port_of(rcfg)
        self._ensure_client_config()
        if _port_listening("127.0.0.1", port):
            self.log.info(
                "FowlEngine/procman: netidx resolver already listening on "
                f"127.0.0.1:{port} -- leaving it alone"
            )
            return
        # don't stack a second resolver on top of one that's still coming up
        if self._resolver is not None and self._resolver.poll() is None:
            self.log.info("FowlEngine/procman: netidx resolver child already spawned -- waiting on it")
        else:
            if override:
                # exact command wins -- use it to pin whatever your installed
                # netidx version actually wants (run it by hand first to find out)
                cmd = shlex.split(override, posix=False) if isinstance(override, str) else list(override)
            else:
                # nothing runs it right now, so a staged netidx.exe can go in
                target = self.netidx_install_path
                if target and self.pending_info("netidx.exe"):
                    note = self.apply_staged("netidx.exe", target)
                    if note:
                        await self._safe_notify(f"{icon('build')} netidx: {note}")
                cmd = [self._netidx_cmd(), "resolver-server", "-f"]
                if rcfg:
                    cmd += ["-c", rcfg]
            log_path = os.path.join(self.home, "procman-netidx.log") if self.home else None
            try:
                out = open(log_path, "ab", buffering=0) if log_path else subprocess.DEVNULL
                try:
                    self._resolver = subprocess.Popen(
                        cmd, cwd=self.home or None, stdout=out, stderr=out,
                        creationflags=getattr(subprocess, "CREATE_NO_WINDOW", 0))
                finally:
                    if out is not subprocess.DEVNULL:
                        out.close()  # the child has its own handle
                self.log.info(f"FowlEngine/procman: spawned netidx resolver ({' '.join(cmd)}) -> {log_path}")
            except OSError as ex:
                self.log.error(
                    f"FowlEngine/procman: could not start netidx resolver ({ex}) -- no netidx.exe at "
                    f"{self.netidx_install_path} (bfdb.netidx_exe) and none on PATH for the bot's account? "
                    "live engine features will be degraded"
                )
                return
        # give it a moment to bind before bfdb tries to subscribe
        for _ in range(20):
            if _port_listening("127.0.0.1", port):
                self.log.info(f"FowlEngine/procman: netidx resolver is listening on 127.0.0.1:{port}")
                return
            if self._resolver is not None and self._resolver.poll() is not None:
                tail = ""
                try:
                    with open(os.path.join(self.home, "procman-netidx.log"), "rb") as fh:
                        tail = fh.read()[-800:].decode("utf-8", "replace")
                except OSError:
                    pass
                self.log.error(
                    f"FowlEngine/procman: netidx resolver exited immediately (code "
                    f"{self._resolver.returncode}). Engine RPCs (GCI, live map, engine log) "
                    f"will all time out until it runs. Last output:\n{tail}"
                )
                self._resolver = None
                return
            await asyncio.sleep(0.25)
        self.log.error(
            f"FowlEngine/procman: netidx resolver still not listening on 127.0.0.1:{port} "
            "after 5s -- check procman-netidx.log and %APPDATA%\\netidx\\client.json for the bot's account"
        )

    def _orphan_bfdb_procs(self) -> list:
        """bfdb.exe processes running THIS box's configured exe that we are not
        tracking (left by a bot process that was force-killed). Matched by
        exe path, never by name: another bfdb (a test copy, a second stack, a
        range PC's tools) is none of our business."""
        ours = {p.pid for p in (self._bfdb, self._worker) if p is not None and p.poll() is None}
        want = os.path.normcase(os.path.realpath(self.exe)) if self.exe else None
        if not want:
            return []
        try:
            import psutil
        except Exception:  # noqa: BLE001
            self.log.warning("FowlEngine/procman: psutil is unavailable -- not looking for orphan bfdb.exe "
                             "processes (a stale one may hold bfdb's port)")
            return []
        out = []
        for p in psutil.process_iter(["name", "pid", "exe"]):
            try:
                if (p.info.get("name") or "").lower() not in ("bfdb.exe", "bfdb") or p.pid in ours:
                    continue
                exe = p.info.get("exe")
                if exe and os.path.normcase(os.path.realpath(exe)) == want:
                    out.append(p)
            except Exception:  # noqa: BLE001 - gone / access denied: not ours to judge
                continue
        return out

    def _kill_orphan_bfdb(self) -> list:
        """Last resort: hard-kill any orphan of our bfdb.exe (see
        _orphan_bfdb_procs) and wait for it to go, so the new one can take
        the DB lock and bind its port. Returns the ones still running.

        Windows kills asynchronously: a bfdb stuck in disk I/O keeps its
        sled lock for a while after TerminateProcess. Launching straight
        after the kill made every relaunch fail on that lock (Oct 27)."""
        procs = self._orphan_bfdb_procs()
        for p in procs:
            try:
                self.log.warning(f"FowlEngine/procman: killing orphan bfdb.exe (pid {p.pid})")
                p.kill()
            except Exception as ex:  # noqa: BLE001
                self.log.warning(f"FowlEngine/procman: could not kill orphan bfdb.exe (pid {p.pid}): {ex}")
        if not procs:
            return []
        try:
            import psutil
            _, alive = psutil.wait_procs(procs, timeout=BFDB_KILL_WAIT_SECS)
            return list(alive)
        except Exception:  # noqa: BLE001 - psutil gone mid-way: assume they went
            return []

    async def _stop_orphans(self, admin_password: Optional[str]) -> bool:
        """An orphan still owns the DB: ask it to shut down cleanly over the
        loopback endpoint (it isn't in our console group, so no Ctrl-Break)
        before killing it. False if one is still running after the kill."""
        orphans = await asyncio.get_running_loop().run_in_executor(None, self._orphan_bfdb_procs)
        if not orphans:
            return True
        self.log.warning(f"FowlEngine/procman: {len(orphans)} orphan bfdb.exe running "
                         f"({', '.join(str(p.pid) for p in orphans)}) -- asking it to shut down")
        if await self._request_shutdown(admin_password):
            deadline = time.monotonic() + self._stop_timeout
            while time.monotonic() < deadline:
                if not any(p.is_running() for p in orphans):
                    return True
                await asyncio.sleep(0.5)
        alive = await asyncio.get_running_loop().run_in_executor(None, self._kill_orphan_bfdb) or []
        if alive:
            self.log.error(
                f"FowlEngine/procman: bfdb.exe ({', '.join(str(p.pid) for p in alive)}) is still running "
                f"{BFDB_KILL_WAIT_SECS:.0f}s after being killed and holds the DB lock -- not starting "
                f"another; the next health check tries again")
            return False
        return True

    @property
    def _stop_timeout(self) -> float:
        try:
            return max(1.0, float(self.cfg.get("stop_timeout_secs", BFDB_STOP_TIMEOUT_SECS)))
        except (TypeError, ValueError):
            return BFDB_STOP_TIMEOUT_SECS

    async def _request_shutdown(self, admin_password: Optional[str]) -> bool:
        """POST bfdb's loopback-only admin shutdown endpoint (`bfdb.shutdown_path`),
        logged in the same way as every other admin call the plugin makes.
        True if bfdb accepted it."""
        username = self.cfg.get("admin_username", "admin")
        password = admin_password or self._admin_password
        path = str(self.cfg.get("shutdown_path") or BFDB_SHUTDOWN_PATH)
        if not password:
            return False
        url = self.api_url
        try:
            async with aiohttp.ClientSession() as s:
                async with s.post(f"{url}/api/auth/local-login",
                                  json={"username": username, "password": password}, timeout=5) as r:
                    if r.status != 200:
                        return False
                    m = re.search(r"session=([0-9a-fA-F-]+)", r.headers.get("set-cookie", ""))
                    if not m:
                        return False
                async with s.post(f"{url}{path}", headers={"Cookie": f"session={m.group(1)}"},
                                  timeout=5) as r:
                    if r.status in (200, 202, 204):
                        return True
                    self.log.info(f"FowlEngine/procman: {path} answered HTTP {r.status}")
                    return False
        except Exception as ex:  # noqa: BLE001 - unreachable / already gone
            self.log.debug(f"FowlEngine/procman: shutdown request failed: {ex}")
            return False

    async def _wait_exit(self, proc: subprocess.Popen, secs: float) -> bool:
        deadline = time.monotonic() + secs
        while time.monotonic() < deadline:
            if proc.poll() is not None:
                return True
            await asyncio.sleep(0.25)
        return proc.poll() is not None

    async def _stop_bfdb(self, admin_password: Optional[str] = None) -> None:
        """Stop our bfdb child without tearing its sled DB: Ctrl-Break (bfdb
        flushes and exits), then the admin shutdown endpoint, then kill."""
        proc, self._bfdb = self._bfdb, None
        if proc is None or proc.poll() is not None:
            return
        self.log.info(f"FowlEngine/procman: stopping bfdb (pid {proc.pid})")
        timeout = self._stop_timeout
        if os.name == "nt" and hasattr(signal, "CTRL_BREAK_EVENT"):
            try:
                # bfdb runs in its own process group (see _start_unlocked), so
                # this reaches bfdb alone, never the bot.
                proc.send_signal(signal.CTRL_BREAK_EVENT)
                if await self._wait_exit(proc, timeout):
                    return
                self.log.warning(f"FowlEngine/procman: bfdb ignored Ctrl-Break for {timeout:.0f}s")
            except OSError as ex:
                # no console shared with bfdb (e.g. a console-less service)
                self.log.info(f"FowlEngine/procman: Ctrl-Break to bfdb failed ({ex})")
        elif os.name != "nt":
            proc.terminate()  # SIGTERM: graceful on POSIX
            if await self._wait_exit(proc, timeout):
                return
        if await self._request_shutdown(admin_password):
            if await self._wait_exit(proc, timeout):
                return
        self.log.warning("FowlEngine/procman: bfdb did not shut down cleanly -- killing it "
                         "(its DB may need a check on the next start)")
        proc.kill()
        await self._wait_exit(proc, 5.0)

    async def start(self, admin_password: str) -> None:
        """(Re)start the sidecar stack: apply staged bfdb.exe, render gci.json,
        start the resolver if needed, then start bfdb."""
        async with self._op_lock:
            await self._start_unlocked(admin_password)

    async def _start_unlocked(self, admin_password: str) -> None:
        if not self.enabled:
            self.log.debug("FowlEngine/procman: bfdb.manage is false -- not starting anything")
            return
        self._admin_password = admin_password or self._admin_password
        loop = asyncio.get_running_loop()
        os.makedirs(self.staging_dir, exist_ok=True)
        # A fresh box has no bfdb.exe yet: the first one arrives staged
        # (auto-update or a Discord upload), so apply before giving up. In an
        # executor: the swap snapshots the whole DB first.
        note = await loop.run_in_executor(
            None, lambda: self.apply_staged("bfdb.exe", self.exe, fire_hooks=False)) if self.exe else None
        self._fire_swap_hook()
        if not self.exe or not os.path.exists(self.exe):
            self.log.error(f"FowlEngine/procman: bfdb exe not found at {self.exe!r} and none is staged "
                           f"-- enable autoupdate or drop a bfdb.exe into the admin channel")
            return
        if note:
            await self._safe_notify(f"{icon('build')} bfdb: {note}")

        # Multi-instance renders instances.json (and one gci.<id>.json per
        # instance); single-server keeps the flat gci.json.
        instances_file = self._render_instances()
        gci_ok = False if instances_file else self._render_gci()
        await self._start_resolver()

        # stop any orphan bfdb.exe (e.g. left by a previous bot process that
        # was killed without cleanup, or a hung one our kill has not finished
        # off yet) so the new one can take the DB lock and bind its port
        if not await self._stop_orphans(admin_password):
            if not self._stuck_noted:
                self._stuck_noted = True
                await self._safe_notify(
                    f"{icon('bad')} **bfdb is stuck**: the old bfdb.exe would not exit after being killed and "
                    f"still holds the database. The bot keeps trying; if it is still stuck in a few minutes, "
                    f"end bfdb.exe in Task Manager or reboot the box.")
            return
        self._stuck_noted = False

        args = self._build_args(admin_password, gci_ok, instances_file)
        supported = await loop.run_in_executor(None, self._supported_flags, self.exe)
        args, dropped = drop_unsupported_flags(args, supported)
        if dropped:
            # A plugin newer than the bfdb.exe it launches (the Manager ships
            # the plugin, the engine release ships bfdb) used to pass flags the
            # old exe rejects, and bfdb then refused to start at all (Sept 29:
            # "unexpected argument '--news-image-provider'"). Start it without
            # them and say so: those features stay off until bfdb catches up.
            await self._safe_notify(
                f"{icon('warning')} bfdb: this bfdb.exe doesn't know {', '.join(dropped)} -- started without "
                f"them. Update bfdb.exe to turn those settings on.")
        self.log.info(f"FowlEngine/procman: launching {os.path.basename(self.exe)} {self._redact(args)}")
        # capture anything bfdb prints before its own --log-file logger is up
        # (missing-DLL loader errors, panics, "address in use", ...)
        boot_log = os.path.join(self.home, "procman-bfdb-boot.log") if self.home else None
        # Its own process group, so _stop_bfdb can Ctrl-Break bfdb alone.
        flags = getattr(subprocess, "CREATE_NEW_PROCESS_GROUP", 0) if os.name == "nt" else 0
        try:
            out = open(boot_log, "wb", buffering=0) if boot_log else subprocess.DEVNULL
            self._bfdb = subprocess.Popen([self.exe, *args], cwd=self.home or None,
                                          stdout=out, stderr=out, creationflags=flags,
                                          env=self._bfdb_env())
        except OSError as ex:
            self.log.error(f"FowlEngine/procman: failed to launch bfdb: {ex}")
            self._bfdb = None
            return
        self._fail_count = 0
        self._first_fail = None
        self._last_restart = time.time()
        self.started_at = time.time()

        # give it a beat; if it died instantly, surface why now
        await asyncio.sleep(2.0)
        self._worker_launch = None
        if self._bfdb.poll() is None and "--worker-mode" in args:
            self._worker_launch = (gci_ok, instances_file)
            self._start_worker()
        elif self.worker_enabled and "--worker-mode" not in args:
            self.log.warning("FowlEngine/procman: bfdb.worker is on but this bfdb.exe has no --worker-mode: "
                             "voice and model calls stay in bfdb")
        if self._bfdb.poll() is not None:
            self.last_exit_code = self._bfdb.returncode
            tail = ""
            try:
                with open(boot_log, "rb") as fh:
                    tail = fh.read()[-1200:].decode("utf-8", "replace")
            except OSError:
                pass
            self.log.error(
                f"FowlEngine/procman: bfdb.exe exited immediately (code {self._bfdb.returncode}). "
                f"Common causes: missing lua.dll/opus.dll next to bfdb.exe, port 8880 already in use, "
                f"bad --config path. Boot output:\n{tail}\n"
                f"Also check {os.path.join(self.home, 'Logs', 'bfdb.log')}"
            )

    def _start_worker(self) -> None:
        """Launch `bfdb.exe --worker` beside a bfdb started in external mode.
        It waits for bfdb's welcome before it starts any voice, so starting it
        right behind bfdb is fine."""
        if not self._worker_launch:
            return
        gci_ok, instances_file = self._worker_launch
        args = self._build_worker_args(gci_ok, instances_file)
        self.log.info(f"FowlEngine/procman: launching the bfdb worker: {self._redact(args)}")
        boot_log = os.path.join(self.home, "procman-worker-boot.log") if self.home else None
        flags = getattr(subprocess, "CREATE_NEW_PROCESS_GROUP", 0) if os.name == "nt" else 0
        try:
            out = open(boot_log, "wb", buffering=0) if boot_log else subprocess.DEVNULL
            self._worker = subprocess.Popen([self.exe, *args], cwd=self.home or None, stdout=out, stderr=out,
                                            creationflags=flags, env=self._worker_env())
        except OSError as ex:
            self.log.error(f"FowlEngine/procman: failed to launch the bfdb worker: {ex}")
            self._worker = None
        self._worker_last_start = time.time()

    async def _stop_worker(self) -> None:
        """The worker keeps no state: terminate, then kill."""
        proc, self._worker = self._worker, None
        if proc is not None:
            await self._terminate(proc, "bfdb worker")

    async def _supervise_worker(self) -> None:
        """Relaunch a worker that died while bfdb is up. Exit code 3 is the
        worker giving up on an unreachable bfdb on purpose."""
        if not self._worker_launch or self._worker is None or self._worker.poll() is None:
            return
        if not self.is_running():
            return  # bfdb's own supervision restarts both
        code = self._worker.returncode
        if time.time() - self._worker_last_start < WORKER_RESTART_COOLDOWN_SECS:
            return
        self.worker_last_exit_code = code
        self.worker_relaunches += 1
        self.log.warning(f"FowlEngine/procman: the bfdb worker exited (code {code}) -- relaunching it")
        self._start_worker()
        if code != 3:
            await self._safe_notify(
                f"{icon('warning')} **the bfdb worker exited** (code {code}) -- the bot relaunched it. "
                f"GCI/ATC and the diary's model calls were down meanwhile; the API was not.")

    async def stop(self, *, stop_resolver: Optional[bool] = None) -> None:
        """Stop bfdb for good (bot shutdown). `own_resolver: true` takes the
        resolver down with it."""
        if stop_resolver is None:
            stop_resolver = bool(self.cfg.get("own_resolver"))
        async with self._op_lock:
            await self._stop_unlocked(stop_resolver=stop_resolver)

    async def _stop_unlocked(self, *, stop_resolver: bool = False) -> None:
        # A bfdb restart leaves the resolver alone even when we own it: the
        # engine in DCS publishes through it, and loses everything it
        # published when it goes. The worker goes first: it has nothing to
        # flush, and without bfdb it would only wait.
        if self._worker is not None:
            await self._stop_worker()
        await self._stop_bfdb()
        if stop_resolver:
            await self._terminate(self._resolver, "netidx resolver")
            self._resolver = None

    async def restart(self, admin_password: str) -> None:
        """Stop, swap in anything staged, start -- as one step under the
        operation lock. A restart asked for while another is already waiting
        its turn is folded into that one."""
        if self._restart_queued:
            self.log.info("FowlEngine/procman: a bfdb restart is already queued -- not stacking another")
            return
        self._restart_queued = True
        try:
            await self._op_lock.acquire()
        except BaseException:
            self._restart_queued = False
            raise
        try:
            self._restart_queued = False
            await self._stop_unlocked()
            await self._start_unlocked(admin_password)
        finally:
            self._op_lock.release()

    async def restart_if_pending(self, admin_password: str) -> bool:
        """Restart only if a bfdb.exe is still staged once it is our turn --
        several DCS servers starting at once each nudge bfdb for the same file,
        and only the first of them should cycle it."""
        async with self._op_lock:
            if not self.pending_info("bfdb.exe"):
                return False
            await self._stop_unlocked()
            await self._start_unlocked(admin_password)
            return True

    async def rebuild_stats(self, admin_password: str) -> str:
        """Stop bfdb, run a one-shot `bfdb.exe --rebuild-stats` (wipes every
        stats-archive-derived tree and rewinds both replay cursors), then start
        bfdb again so it re-ingests the stats log from the top -- this time
        with the idempotency guards and the name-blind round sweep in place, so
        the rebuilt numbers aren't inflated by the old whole-file re-reads.
        Returns a status line for the caller to relay."""
        db_path = os.path.join(self.home, "bfdb")
        jsonl = self._resolved("stats_jsonl")
        stats_dir = self._resolved("stats_dir")
        if not jsonl and not stats_dir:
            return f"{icon('bad')} neither `bfdb.stats_jsonl` nor `bfdb.stats_dir` is configured -- nothing to rebuild from."
        args = [self.exe, "--db", db_path, "--rebuild-stats"]
        if jsonl:
            args += ["--stats-jsonl", jsonl]
        if stats_dir:
            args += ["--stats-dir", stats_dir]
        async with self._op_lock:
            await self._stop_bfdb(admin_password)
            await self._stop_orphans(admin_password)
            await asyncio.sleep(3.0)  # let sled release its file lock / settle

            # Snapshot the DB before we touch it, so a bad rebuild is fully
            # reversible: stop bfdb, restore this folder over `bfdb`, start bfdb.
            backup_note = ""
            if os.path.isdir(db_path):
                backup = f"{db_path}.rebuild-bak-{_now_tag()}"
                try:
                    await asyncio.get_running_loop().run_in_executor(
                        None, lambda: shutil.copytree(db_path, backup))
                    backup_note = f" (DB backed up to `{os.path.basename(backup)}`)"
                    self.log.warning(f"FowlEngine/procman: DB snapshot -> {backup}")
                except Exception as ex:  # noqa: BLE001
                    await self._start_unlocked(admin_password)
                    return f"{icon('bad')} could not snapshot the DB before rebuild ({ex}); aborted, bfdb restarted unchanged."

            self.log.warning(f"FowlEngine/procman: running one-shot {self._redact(args)}")
            try:
                proc = await asyncio.get_running_loop().run_in_executor(
                    None,
                    lambda: subprocess.run(args, cwd=self.home or None,
                                           capture_output=True, text=True, timeout=120),
                )
            except Exception as ex:  # noqa: BLE001
                await self._start_unlocked(admin_password)
                return f"{icon('bad')} rebuild one-shot failed to run ({ex}); bfdb restarted with existing data."
            out = ((proc.stdout or "") + (proc.stderr or "")).strip()
            await self._start_unlocked(admin_password)
        if proc.returncode != 0:
            return (f"{icon('bad')} `--rebuild-stats` exited {proc.returncode}: {out[:400]}\n"
                    f"bfdb restarted with existing data{backup_note}.")
        return (f"{icon('good')} {out[:400] or 'wiped derived stats + rewound cursors'}{backup_note}\n"
                f"bfdb restarted -- it's re-ingesting the stats log now (watch the engine-log / perf embed). "
                f"Run `/feops merge_rounds` afterwards to fold in any residual rounds. "
                f"If the rebuilt numbers look wrong, restore the backup folder over `bfdb` and restart.")

    async def fresh_db(self, admin_password: str) -> str:
        """Last resort when the sled DB itself is corrupt (a torn page a normal
        rebuild can't get past): move the whole `bfdb` folder aside and start
        bfdb on an empty one. It then re-ingests `stats.jsonl` from the top --
        which reconstructs pilot stats, Discord links (from `Bind` stats) and a
        single clean round. LOST: dashboard login sessions (re-login is
        automatic), dashboard-added bans, any in-dashboard wiki edits (reverts
        to the seeded content), and per-round recon photos."""
        db_path = os.path.join(self.home, "bfdb")
        if not os.path.isdir(db_path):
            return f"{icon('bad')} no bfdb DB folder at `{db_path}` -- nothing to move."
        async with self._op_lock:
            await self._stop_bfdb(admin_password)
            await self._stop_orphans(admin_password)
            await asyncio.sleep(3.0)
            archived = f"{db_path}.corrupt-{_now_tag()}"
            try:
                os.rename(db_path, archived)
            except OSError as ex:
                await self._start_unlocked(admin_password)
                return f"{icon('bad')} could not move the DB folder ({ex}); bfdb restarted on the old one."
            self.log.warning(f"FowlEngine/procman: moved DB {db_path} -> {archived}, starting fresh")
            await self._start_unlocked(admin_password)
        return (f"{icon('good')} old DB moved to `{os.path.basename(archived)}`, bfdb started on a fresh one.\n"
                f"It's re-ingesting `stats.jsonl` from the top now — pilot stats, Discord links and one "
                f"clean round rebuild over the next several minutes (watch the engine-log embed).\n"
                f"Re-add any dashboard bans; wiki is back to seeded content. "
                f"The old folder is kept in case you need to pull anything from it.")

    async def _terminate(self, proc: Optional[subprocess.Popen], label: str) -> None:
        """Plain terminate-then-kill, for the netidx resolver (it keeps no
        state). bfdb goes through _stop_bfdb instead."""
        if proc is None or proc.poll() is not None:
            return
        self.log.info(f"FowlEngine/procman: stopping {label} (pid {proc.pid})")
        proc.terminate()
        for _ in range(20):
            if proc.poll() is not None:
                return
            await asyncio.sleep(0.25)
        self.log.warning(f"FowlEngine/procman: {label} did not exit -- killing")
        proc.kill()

    # ---- health supervision -------------------------------------------

    async def health_ok(self) -> bool:
        url = self.api_url
        try:
            async with aiohttp.ClientSession() as s:
                try:
                    async with s.get(f"{url}/api/health", timeout=10) as r:
                        if r.status == 200:
                            return True
                        if r.status != 404:
                            return False
                except aiohttp.ClientResponseError:
                    pass
                async with s.get(f"{url}/api/stats", timeout=15) as r:
                    return r.status == 200
        except Exception:
            return False

    async def supervise_tick(self, admin_password: str) -> None:
        """Call every BFDB_HEALTH_CHECK_SECS from the cog's @tasks.loop."""
        if not self.enabled:
            return
        if self._op_lock.locked():
            # a restart / rollback / rebuild is under way: bfdb being down
            # right now is that, not a crash to relaunch from
            return
        if self._bfdb is not None and self._bfdb.poll() is not None:
            self.last_exit_code = self._bfdb.returncode
        await self._supervise_worker()
        healthy = await self.health_ok()
        if self._op_lock.locked():
            # a restart began while the health check was in flight: whatever
            # it saw is that restart, not the new build failing
            return
        if await self._probation_tick(healthy, admin_password):
            return
        if healthy:
            self._fail_count = 0
            self._first_fail = None
            return

        self._fail_count += 1
        threshold = int(self.cfg.get("health_failures", 3))
        if self._fail_count < threshold:
            self.log.warning(
                f"FowlEngine/procman: bfdb health check failed ({self._fail_count}/{threshold})"
            )
            return

        self._first_fail = self._first_fail or time.time()
        unresponsive_for = time.time() - self._first_fail
        hung_after = int(self.cfg.get("hung_relaunch_secs", 600))
        if self.is_running() and unresponsive_for < hung_after:
            self.log.warning(
                f"FowlEngine/procman: bfdb unresponsive {unresponsive_for:.0f}s but process is "
                f"alive -- assuming startup/busy, relaunching after {hung_after}s"
            )
            return

        cooldown = int(self.cfg.get("restart_cooldown", 120))
        if time.time() - self._last_restart < cooldown:
            return

        if not self.is_running() and not (self.exe and os.path.exists(self.exe)) \
                and not self.pending_info("bfdb.exe"):
            # A fresh box waiting for its first bfdb.exe: nothing to relaunch,
            # and saying so every cooldown would bury the ops channel.
            if not self._missing_exe_noted:
                self._missing_exe_noted = True
                await self._safe_notify(
                    f"{icon('warning')} **bfdb is not installed** (no `{self.exe}`) -- it starts as "
                    f"soon as auto-update or an admin-channel upload stages one."
                )
            return
        self._missing_exe_noted = False

        if not self.is_running() and self._boot_says_db_damaged() and self.db_restore_candidates() \
                and time.time() - self._last_auto_db_restore >= AUTO_DB_RESTORE_COOLDOWN_SECS:
            # Relaunching onto a database it cannot open only fails again.
            self._last_auto_db_restore = time.time()
            self._fail_count = 0
            self._first_fail = None
            await self._safe_notify(await self.restore_db(admin_password))
            return

        why = "hung" if self.is_running() else "not running"
        self.log.error(f"FowlEngine/procman: bfdb {why} -- relaunching")
        self._fail_count = 0
        self._first_fail = None
        self.relaunches += 1
        await self.restart(admin_password)
        await self._safe_notify(
            f"{icon('warning')} **bfdb was {why}** at `{self.api_url}` -- the bot relaunched it."
        )

    def _boot_says_db_damaged(self) -> bool:
        """bfdb's last boot output says its database files are damaged (the
        message bfdb prints when sled cannot open them). The boot log is
        rewritten on every launch, so this is about the latest one."""
        if not self.home:
            return False
        try:
            with open(os.path.join(self.home, "procman-bfdb-boot.log"), "rb") as fh:
                fh.seek(0, os.SEEK_END)
                fh.seek(max(0, fh.tell() - 8192))
                tail = fh.read().decode("utf-8", "replace")
        except OSError:
            return False
        return "database files are damaged" in tail

    async def _safe_notify(self, msg: str) -> None:
        try:
            await self._notify(msg)
        except Exception as ex:  # noqa: BLE001 - notification must never break supervision
            self.log.error(f"FowlEngine/procman: notify failed: {ex}")
