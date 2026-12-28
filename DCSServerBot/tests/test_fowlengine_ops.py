"""
Offline tests for the FowlEngine auto-update / ops / log-analyzer modules.
Runs the real plugin files (copied into a throwaway package) against fakes of
DCSServerBot's `core`, its servers and the cog -- no bot, Discord or DCS needed.

    python -m venv .venv
    .venv/Scripts/pip install -r DCSServerBot/tests/requirements.txt
    cd DCSServerBot/tests
    ../../.venv/Scripts/python -m pytest -q
"""
import asyncio
import enum
import gzip
import hashlib
import json
import logging
import os
import shutil
import sys
import tempfile
import time
import types
from pathlib import Path

import pytest

BOT = Path(__file__).resolve().parent.parent          # <repo>/DCSServerBot
PLUGIN = BOT / "plugins" / "fowlengine"
EXT = BOT / "extensions" / "bfbinaries" / "extension.py"
HERE = Path(tempfile.mkdtemp(prefix="fowl-tests-"))   # the throwaway package lives here
PKG = HERE / "fe"

# ---- fake `core` ---------------------------------------------------------------


class Status(enum.Enum):
    UNREGISTERED = 'Unregistered'
    SHUTDOWN = 'Shutdown'
    LOADING = 'Loading'
    RUNNING = 'Running'
    PAUSED = 'Paused'
    STOPPED = 'Stopped'
    SHUTTING_DOWN = 'Shutting down'


class UploadStatus(enum.Enum):
    OK = 1


core = types.ModuleType("core")
core.Status = Status
core.UploadStatus = UploadStatus
sys.modules["core"] = core

# copy the plugin modules into a plain package (the real __init__ imports discord)
if PKG.exists():
    shutil.rmtree(PKG)
PKG.mkdir()
(PKG / "__init__.py").write_text("")
for name in ("autoupdate.py", "opsapi.py", "console.py", "botconfig.py", "loganalyzer.py", "procman.py", "upload.py", "rangefeed.py",
             "minisign.py", "icons.py", "heartbeat.py", "bugreports.py"):
    shutil.copy(PLUGIN / name, PKG / name)
sys.path.insert(0, str(HERE))

from fe import autoupdate as au  # noqa: E402
from fe import bugreports as br  # noqa: E402
from fe import heartbeat as hb  # noqa: E402
from fe import loganalyzer as la  # noqa: E402
from fe import minisign as ms  # noqa: E402
from fe import opsapi as oa  # noqa: E402
from fe import procman as pmmod  # noqa: E402

log = logging.getLogger("test")


def sha(b: bytes) -> str:
    return hashlib.sha256(b).hexdigest()


# ---- a throwaway minisign release key (pure-Python Ed25519 signing) --------------


def _compress(pt) -> bytes:
    zinv = pow(pt[2], ms._P - 2, ms._P)
    x, y = pt[0] * zinv % ms._P, pt[1] * zinv % ms._P
    return (y | ((x & 1) << 255)).to_bytes(32, "little")


def _ed_sign(seed: bytes, msg: bytes) -> tuple[bytes, bytes]:
    """(public key, signature) -- RFC 8032 signing, test-only."""
    h = hashlib.sha512(seed).digest()
    a = int.from_bytes(h[:32], "little")
    a &= (1 << 254) - 8
    a |= 1 << 254
    pub = _compress(ms._mul(a, ms._G))
    r = int.from_bytes(hashlib.sha512(h[32:] + msg).digest(), "little") % ms._L
    big_r = _compress(ms._mul(r, ms._G))
    k = int.from_bytes(hashlib.sha512(big_r + pub + msg).digest(), "little") % ms._L
    return pub, big_r + ((r + k * a) % ms._L).to_bytes(32, "little")


def make_key(seed: bytes = b"\x07" * 32, key_id: bytes = b"TESTKEY1"):
    import base64
    pub, _ = _ed_sign(seed, b"")
    text = ("untrusted comment: minisign public key: TEST\n"
            + base64.b64encode(b"Ed" + key_id + pub).decode() + "\n")

    def sign(data: bytes, tauri_wrap: bool = True, prehash: bool = True) -> str:
        msg = hashlib.blake2b(data, digest_size=64).digest() if prehash else data
        _, sig = _ed_sign(seed, msg)
        comment = "timestamp:0\tfile:manifest.json"
        _, gsig = _ed_sign(seed, sig + comment.encode())
        body = ("untrusted comment: signature from tauri secret key\n"
                + base64.b64encode((b"ED" if prehash else b"Ed") + key_id + sig).decode() + "\n"
                + f"trusted comment: {comment}\n" + base64.b64encode(gsig).decode() + "\n")
        return base64.b64encode(body.encode()).decode() if tauri_wrap else body
    return text, sign


TEST_PUB, release_sign = make_key()


# ---- fakes ------------------------------------------------------------------


class FakeInstance:
    def __init__(self, home):
        self.home = str(home)
        self.name = "DCS." + Path(home).name
        self.locals = {}


class FakeNode:
    name = "NODE"
    is_remote = False
    locals = {}

    def __init__(self, config_dir):
        self.config_dir = str(config_dir)
        self.restarted = False

    async def restart(self):
        self.restarted = True


class FakeServer:
    def __init__(self, name, home, node, dll_path, staging, players=0):
        self.name = name
        self.instance = FakeInstance(home)
        self.instance.locals = {"extensions": {"BFBinaries": {"dll_path": str(dll_path),
                                                              "staging_dir": str(staging)}}}
        self.node = node
        self.status = Status.RUNNING
        self._players = players
        self.restart_time = None
        self.current_mission = None
        self.calls = []

    def get_active_players(self):
        return [object()] * self._players

    def is_populated(self):
        return self.status in (Status.RUNNING, Status.PAUSED) and self._players > 0

    async def shutdown(self):
        self.calls.append("shutdown")
        self.status = Status.SHUTDOWN

    async def start(self):
        # DCSServerBot: resume a STOPPED server (DCS up, no mission running)
        self.calls.append("start")
        self.status = Status.RUNNING

    async def restart(self):
        # DCSServerBot: restart the mission (DCS keeps running)
        self.calls.append("mission_restart")
        if getattr(self, "fail_restart", None):
            raise RuntimeError(self.fail_restart)

    async def startup(self):
        self.calls.append("startup")
        # BFBinaries' prepare() would run here; emulate its swap (and its
        # campaign pack step, when a test wires one in)
        ext_swap(self)
        if getattr(self, "on_prepare", None):
            self.prepare_notes = getattr(self, "prepare_notes", []) + [self.on_prepare()]
        self.status = Status.RUNNING


def ext_swap(server):
    """What extensions/bfbinaries does on startup: pending -> live, backup."""
    b = server.instance.locals["extensions"]["BFBinaries"]
    pend = os.path.join(b["staging_dir"], "bflib.dll.pending")
    if not os.path.exists(pend):
        return
    side = {}
    if os.path.exists(pend + ".json"):
        side = json.load(open(pend + ".json"))
    live = b["dll_path"]
    backup = f"{live}.backup-{time.time_ns()}"
    shutil.copy2(live, backup)
    os.replace(pend, live)
    if os.path.exists(pend + ".json"):
        os.remove(pend + ".json")
    server.last_swap = (backup, side)


class FakeBot:
    def __init__(self, servers):
        self.servers = {s.name: s for s in servers}


class FakeCog:
    def __init__(self, tmp, config, servers, node):
        self.log = log
        self.bot = FakeBot(servers)
        self.bot.node = node
        self.node = node
        self._config = config
        self.locals = {"DEFAULT": config}
        self.notices = []
        self.procman = None
        self._bfdb_admin_password = "pw"

    def get_config(self, server=None):
        return self._config

    def _ext_cfg(self, server, name):
        return (server.instance.locals.get("extensions") or {}).get(name) or {}

    def _instance_kind(self, server):
        return "campaign"

    def _instance_id(self, server):
        # as if bfdb.instances listed vs1/vs2 by these ids
        return {"vs1": "vs1", "vs2": "vs2"}.get(server.name)

    def _is_range(self, server):
        return False

    async def notify_ops(self, msg):
        self.notices.append(msg)

    def reload_plugin_config(self):
        pass

    def sync_update_tuning(self):
        pass


@pytest.fixture
def world(tmp_path):
    """Two campaign servers + a bfdb home + a folder release source."""
    node = FakeNode(tmp_path / "config")
    os.makedirs(node.config_dir, exist_ok=True)
    home = tmp_path / "bfdb_home"
    home.mkdir()
    (home / "bfdb").mkdir()
    (home / "bfdb" / "db").write_bytes(b"old-db")
    exe = home / "bfdb.exe"
    exe.write_bytes(b"bfdb-v1")
    servers = []
    for n in ("vs1", "vs2"):
        shome = tmp_path / n
        (shome / "Scripts").mkdir(parents=True)
        (shome / "Logs").mkdir()
        dll = shome / "Scripts" / "bflib.dll"
        dll.write_bytes(b"bflib-v1")
        servers.append(FakeServer(n, shome, node, dll, shome / "_staging"))
    rel = tmp_path / "releases"
    cfg = {
        "bfdb": {"manage": True, "exe": str(exe), "home": str(home),
                 "staging_dir": str(home / "_staging"),
                 "dcsserverbot_url": "http://127.0.0.1:9876/stats", "dcsserverbot_api_key": "KEY123"},
        "autoupdate": {"enabled": True, "source": "folder", "folder": str(rel), "public_key": TEST_PUB,
                       "files": ["bflib.dll", "bfdb.exe"], "apply": "when_idle", "idle_minutes": 0},
        "issues": {"scan_seconds": 15},
    }
    cog = FakeCog(tmp_path, cfg, servers, node)
    cog.procman = pmmod.Procman(log, cfg, cog.notify_ops)
    return types.SimpleNamespace(tmp=tmp_path, cog=cog, servers=servers, home=home, exe=exe, rel=rel, cfg=cfg)


def publish(rel: Path, tag: str, files: dict, built: str, channel="stable", sign=release_sign,
            campaigns=None):
    """`campaigns`: {key: {"cfg_name": ..., "files": {name: bytes}}} -> campaign-<key>.zip
    entries shaped the way publish-release.ps1 writes them."""
    import zipfile
    d = rel / tag
    d.mkdir(parents=True)
    man = {"schema": 1, "tag": tag, "git": tag[-6:], "built": built, "channel": channel,
           "files": {}}
    for name, data in files.items():
        (d / name).write_bytes(data)
        man["files"][name] = {"sha256": sha(data), "size": len(data), "git": tag[-6:]}
    for key, pack in (campaigns or {}).items():
        zname = f"campaign-{key}.zip"
        with zipfile.ZipFile(d / zname, "w") as z:
            for n, b in pack["files"].items():
                z.writestr(n, b)
        data = (d / zname).read_bytes()
        man["files"][zname] = {
            "sha256": sha(data), "size": len(data), "git": tag[-6:], "key": key, "cfg_name": pack["cfg_name"],
            "contents": {n: {"sha256": sha(b), "size": len(b), "role": "cfg" if n == pack["cfg_name"] else "miz"}
                         for n, b in pack["files"].items()}}
    raw = json.dumps(man).encode()
    (d / "manifest.json").write_bytes(raw)
    if sign:
        (d / "manifest.json.sig").write_text(sign(raw))
    return man


# ---- pure helpers ---------------------------------------------------------------------


def test_parse_manifest_rejects_bad():
    with pytest.raises(ValueError):
        au.parse_manifest({"tag": "x", "files": {"bflib.dll": {"sha256": "nothex"}}})
    with pytest.raises(ValueError):
        au.parse_manifest({"files": {}})
    m = au.parse_manifest({"tag": "t", "files": {"bflib.dll": {"sha256": "a" * 64}, "weird.bin": {}}})
    assert list(m["files"]) == ["bflib.dll"]


def test_manifest_keeps_the_players_changelog_and_a_release_going_live_is_reported(world):
    m = au.parse_manifest({"tag": "t", "changelog": "JTAC list shows again", "files": {"bflib.dll": {"sha256": "a" * 64}}})
    assert m["changelog"] == "JTAC list shows again"
    assert au.parse_manifest({"tag": "t", "files": {"bflib.dll": {"sha256": "a" * 64}}})["changelog"] == ""
    seen = []
    world.cog.release_went_live = seen.append
    upd = au.Updater(world.cog, log, str(world.tmp / "config" / "upd.json"))
    upd._history("found", "release engine-a", tag="engine-a")          # found is not live
    upd._history("bot_plugin", "skipped: older", tag="engine-b")      # nor a skipped plugin
    upd._history("applied", "bfdb.exe", tag="engine-c")
    upd._history("probation_start", "bflib.dll on vs1", tag="engine-d")
    upd._history("applied", "bftools.exe None", tag=None)              # a hand upload has no release
    assert seen == ["engine-c", "engine-d"]


def test_pick_github_release():
    rels = [
        {"tag_name": "engine-3", "draft": True, "assets": [{"name": "manifest.json"}]},
        {"tag_name": "engine-2", "prerelease": True, "assets": [{"name": "manifest.json"}]},
        {"tag_name": "other-9", "assets": [{"name": "manifest.json"}]},
        {"tag_name": "engine-1", "assets": [{"name": "manifest.json"}]},
    ]
    assert au.pick_github_release(rels, "engine-", "stable")["tag"] == "engine-1"
    assert au.pick_github_release(rels, "engine-", "beta")["tag"] == "engine-2"
    # newest usable is bad -> nothing (never "update" to something older)
    assert au.pick_github_release(rels, "engine-", "beta", {"engine-2"}) is None


def test_in_window():
    from datetime import datetime
    assert au.in_window(None)
    assert au.in_window("03:00-07:00", datetime(2026, 1, 1, 4, 0))
    assert not au.in_window("03:00-07:00", datetime(2026, 1, 1, 8, 0))
    assert au.in_window("22:00-02:00", datetime(2026, 1, 1, 23, 30))
    assert au.in_window("22:00-02:00", datetime(2026, 1, 1, 1, 0))
    assert not au.in_window("22:00-02:00", datetime(2026, 1, 1, 12, 0))
    assert au.in_window("garbage")


def test_file_needs_update():
    assert au.file_needs_update("a", "a", None) == "current"
    assert au.file_needs_update("a", "b", "a") == "staged"
    assert au.file_needs_update("a", "b", "c") == "stage"


# ---- updater end to end (folder source) ----------------------------------------------


def test_check_stages_and_respects_manual_upload(world):
    publish(world.rel, "engine-2026.09.26-aaaaaa", {"bflib.dll": b"bflib-v2", "bfdb.exe": b"bfdb-v2"},
            "2026-09-26T10:00:00Z")
    # an admin already dropped a bflib.dll for vs2 by hand
    s2 = world.servers[1]
    st2 = s2.instance.locals["extensions"]["BFBinaries"]["staging_dir"]
    os.makedirs(st2)
    Path(st2, "bflib.dll.pending").write_bytes(b"manual-build")

    upd = au.Updater(world.cog, log, str(world.tmp / "config" / "upd.json"))
    world.cog.updater = upd
    res = asyncio.run(upd.check(reason="test"))
    assert res["ok"], res
    s1 = world.servers[0]
    st1 = s1.instance.locals["extensions"]["BFBinaries"]["staging_dir"]
    side = json.load(open(Path(st1, "bflib.dll.pending.json")))
    assert side["source"] == "autoupdate" and side["tag"] == "engine-2026.09.26-aaaaaa"
    assert Path(st1, "bflib.dll.pending").read_bytes() == b"bflib-v2"
    # the manual upload is untouched
    assert Path(st2, "bflib.dll.pending").read_bytes() == b"manual-build"
    # bfdb staged globally
    assert Path(world.cfg["bfdb"]["staging_dir"], "bfdb.exe.pending").read_bytes() == b"bfdb-v2"
    assert any("Engine update" in n for n in world.cog.notices)

    # a second check stages nothing new
    res2 = asyncio.run(upd.check(reason="again"))
    assert res2["staged"] == []


def test_sha_mismatch_refused(world):
    man = publish(world.rel, "engine-bad-000001", {"bflib.dll": b"bflib-v2"}, "2026-09-26T10:00:00Z")
    (world.rel / "engine-bad-000001" / "bflib.dll").write_bytes(b"tampered")
    upd = au.Updater(world.cog, log, str(world.tmp / "config" / "upd.json"))
    res = asyncio.run(upd.check())
    assert not res["ok"] and "sha256 mismatch" in res["error"]
    st1 = world.servers[0].instance.locals["extensions"]["BFBinaries"]["staging_dir"]
    assert not Path(st1, "bflib.dll.pending").exists()
    assert man


def test_when_idle_applies_dll_then_probation_passes(world):
    publish(world.rel, "engine-r2-bbbbbb", {"bflib.dll": b"bflib-v2"}, "2026-09-26T10:00:00Z")
    world.cfg["autoupdate"]["files"] = ["bflib.dll"]
    upd = au.Updater(world.cog, log, str(world.tmp / "config" / "upd.json"))
    world.cog.updater = upd
    s1, s2 = world.servers
    s2._players = 3  # vs2 is busy
    asyncio.run(upd.check())
    upd._track_idle()
    asyncio.run(upd._apply_phase())
    assert s1.calls == ["shutdown", "startup"]           # empty -> restarted onto the new DLL
    assert s2.calls == []                                 # populated -> left alone
    assert Path(s1.instance.locals["extensions"]["BFBinaries"]["dll_path"]).read_bytes() == b"bflib-v2"

    # the extension hands the swap to the updater
    backup, side = s1.last_swap
    upd.begin_dll_probation(s1, "bflib.dll", s1.instance.locals["extensions"]["BFBinaries"]["dll_path"],
                            backup, side)
    # bflib writes its build sidecar with the expected git
    Path(s1.instance.home, "Logs", "bfnext-bflib-build.json").write_text(
        json.dumps({"name": "bflib", "git": "bbbbbb"}))
    upd._last_status = {s1.name: "RUNNING", s2.name: "RUNNING"}
    asyncio.run(upd._probation_phase(30))
    p = upd.state["probation"][s1.name]
    assert p["loaded_at"]
    p["loaded_at"] -= 11 * 60
    asyncio.run(upd._probation_phase(30))
    assert s1.name not in upd.state["probation"]
    assert any("passed probation" in n for n in world.cog.notices)


def test_crash_during_probation_rolls_back_and_marks_bad(world):
    publish(world.rel, "engine-r3-cccccc", {"bflib.dll": b"bflib-v3"}, "2026-09-26T10:00:00Z")
    world.cfg["autoupdate"]["files"] = ["bflib.dll"]
    upd = au.Updater(world.cog, log, str(world.tmp / "config" / "upd.json"))
    world.cog.updater = upd
    s1, s2 = world.servers
    s2._players = 2
    asyncio.run(upd.check())
    upd._track_idle()
    asyncio.run(upd._apply_phase())
    backup, side = s1.last_swap
    live = s1.instance.locals["extensions"]["BFBinaries"]["dll_path"]
    upd.begin_dll_probation(s1, "bflib.dll", live, backup, side)
    # DCS dies without an orderly shutdown
    upd._last_status = {s1.name: "RUNNING"}
    s1.status = Status.SHUTDOWN
    s1.calls.clear()
    asyncio.run(upd._probation_phase(30))
    assert "engine-r3-cccccc" in upd.bad
    assert s1.calls == ["startup"]                       # started back up...
    assert Path(live).read_bytes() == b"bflib-v1"        # ...onto the old engine
    # vs2 never gets the bad release
    st2 = s2.instance.locals["extensions"]["BFBinaries"]["staging_dir"]
    assert not Path(st2, "bflib.dll.pending").exists()
    assert any("rolling" in n for n in world.cog.notices)
    # and a new check doesn't offer it again
    res = asyncio.run(upd.check())
    assert res["latest"] is None


def test_never_loaded_rolls_back(world):
    upd = au.Updater(world.cog, log, str(world.tmp / "config" / "upd.json"))
    world.cog.updater = upd
    s1 = world.servers[0]
    live = s1.instance.locals["extensions"]["BFBinaries"]["dll_path"]
    backup = live + ".backup-1"
    shutil.copy2(live, backup)
    Path(live).write_bytes(b"manual-broken")
    upd.begin_dll_probation(s1, "bflib.dll", live, backup, {"uploader": "someone"})
    upd._last_status = {s1.name: "RUNNING"}
    world.cfg["autoupdate"]["load_timeout_minutes"] = 2
    upd.reload_config()
    for _ in range(5):
        asyncio.run(upd._probation_phase(30))
    assert Path(live).read_bytes() == b"bflib-v1"
    assert s1.calls == ["shutdown", "startup"]


def test_overrides(world):
    upd = au.Updater(world.cog, log, str(world.tmp / "config" / "upd.json"))
    upd.set_overrides({"apply": "next_restart", "apply_window": "03:00-07:00"})
    assert upd.cfg.apply == "next_restart"
    with pytest.raises(ValueError):
        upd.set_overrides({"apply": "whenever"})
    with pytest.raises(ValueError):
        upd.set_overrides({"repo": "evil/repo"})
    with pytest.raises(ValueError):
        upd.set_overrides({"apply_window": "3pm"})
    upd2 = au.Updater(world.cog, log, str(world.tmp / "config" / "upd.json"))
    assert upd2.cfg.apply == "next_restart"  # persisted


# ---- procman: bfdb snapshot, probation, rollback ---------------------------------------


def test_bfdb_swap_snapshots_db_and_rolls_back(world):
    pm = world.cog.procman
    staging = pm.staging_dir
    os.makedirs(staging, exist_ok=True)
    Path(staging, "bfdb.exe.pending").write_bytes(b"bfdb-v2")
    Path(staging, "bfdb.exe.pending.json").write_text(json.dumps({"source": "autoupdate", "tag": "engine-x"}))
    swapped = []
    rolled = []
    pm.on_swapped = swapped.append
    pm.on_rollback = lambda tag, why: rolled.append((tag, why))
    note = pm.apply_staged("bfdb.exe", pm.exe)
    assert "DB snapshot" in note and "engine-x" in note
    assert world.exe.read_bytes() == b"bfdb-v2"
    assert pm.probation and pm.probation["db_snapshot"]
    assert swapped and swapped[0]["tag"] == "engine-x"
    # probation survives a bot restart
    pm2 = pmmod.Procman(log, world.cfg, world.cog.notify_ops)
    assert pm2.probation["tag"] == "engine-x"

    # the new build writes to the DB, then dies
    (world.home / "bfdb" / "db").write_bytes(b"new-format-db")

    async def fake_start(pw):
        pm.started = True

    async def fake_term(proc, label):
        return None
    pm.start = fake_start
    pm._start_unlocked = fake_start
    pm._terminate = fake_term
    pm._kill_orphan_bfdb = lambda: None
    pm._orphan_bfdb_procs = lambda: []
    msg = asyncio.run(pm.rollback_bfdb("pw", "test"))
    assert "rolled back" in msg
    assert world.exe.read_bytes() == b"bfdb-v1"
    assert (world.home / "bfdb" / "db").read_bytes() == b"old-db"
    assert rolled == [("engine-x", "test")]
    assert pm.probation is None
    assert any(n.startswith("bfdb.failed-") for n in os.listdir(world.home))


def test_bfdb_probation_exit_triggers_rollback(world):
    pm = world.cog.procman
    pm.probation = {"tag": "engine-y", "swapped_at": time.time(), "healthy_at": None, "exits": 0,
                    "backup": None, "db_snapshot": None}
    called = []

    async def fake_rb(pw, why):
        called.append(why)
        pm.probation = None
        return "rolled"
    pm.rollback_bfdb = fake_rb

    class _Exited:
        returncode = 3

        def poll(self):
            return 3
    pm._bfdb = _Exited()
    assert asyncio.run(pm._probation_tick(False, "pw"))
    assert called and "exited" in called[0]


DAMAGED_BOOT = (b"could not open the stats database at C:\\x\\bfdb: the database files are damaged "
                b"(sled panicked while opening them: tried to serialize Uninitialized)\n")


def test_bfdb_probation_damaged_db_restores_instead_of_rollback(world):
    # Dec 21: v3.23 could not open a damaged DB, was rolled back and marked
    # bad. A damaged DB is the files, not the build: restore a copy, keep the
    # exe -- once; a second exit on probation rolls back as before.
    pm = world.cog.procman
    pm.probation = {"tag": "engine-z", "swapped_at": time.time(), "healthy_at": None, "exits": 0,
                    "backup": None, "db_snapshot": None}
    Path(pm.home, "procman-bfdb-boot.log").write_bytes(DAMAGED_BOOT)
    os.makedirs(os.path.join(pm.backups_dir, "db-1"), exist_ok=True)
    rolled, restored = [], []

    async def fake_rb(pw, why):
        rolled.append(why)
        return "rolled"

    async def fake_restore(pw, prefer="newest"):
        restored.append(prefer)
        return "restored"
    pm.rollback_bfdb = fake_rb
    pm.restore_db = fake_restore

    class _Exited:
        returncode = 1

        def poll(self):
            return 1
    pm._bfdb = _Exited()
    assert asyncio.run(pm._probation_tick(False, "pw"))
    assert restored == ["newest"] and not rolled
    assert pm.probation["db_restored"]
    assert asyncio.run(pm._probation_tick(False, "pw"))
    assert restored == ["newest"] and rolled


def test_bfdb_damaged_db_without_copy_still_rolls_back(world):
    pm = world.cog.procman
    pm.probation = {"tag": "engine-z", "swapped_at": time.time(), "healthy_at": None, "exits": 0,
                    "backup": None, "db_snapshot": None}
    Path(pm.home, "procman-bfdb-boot.log").write_bytes(DAMAGED_BOOT)
    pm.db_restore_candidates = lambda: []
    rolled = []

    async def fake_rb(pw, why):
        rolled.append(why)
        return "rolled"
    pm.rollback_bfdb = fake_rb

    class _Exited:
        returncode = 1

        def poll(self):
            return 1
    pm._bfdb = _Exited()
    assert asyncio.run(pm._probation_tick(False, "pw"))
    assert rolled


def test_bfdb_supervise_restores_damaged_db_once(world):
    pm = world.cog.procman
    pm.probation = None
    pm.cfg["health_failures"] = 1
    pm.cfg["restart_cooldown"] = 0
    Path(pm.home, "procman-bfdb-boot.log").write_bytes(DAMAGED_BOOT)
    os.makedirs(os.path.join(pm.backups_dir, "db-1"), exist_ok=True)
    restored, restarts = [], []

    async def fake_restore(pw, prefer="newest"):
        restored.append(prefer)
        return "restored"

    async def fake_restart(pw):
        restarts.append(pw)

    async def unhealthy():
        return False
    pm.restore_db = fake_restore
    pm.restart = fake_restart
    pm.health_ok = unhealthy
    pm.is_running = lambda: False
    pm._bfdb = None
    pm._last_restart = 0
    asyncio.run(pm.supervise_tick("pw"))
    assert restored == ["newest"] and not restarts
    # within the cooldown: a plain relaunch, not another restore
    asyncio.run(pm.supervise_tick("pw"))
    assert restored == ["newest"] and restarts == ["pw"]


def test_bfdb_probation_ignores_our_own_stop(world):
    # procman's own stop leaves _bfdb None; that is a restart in progress, not
    # the new build crashing -- it used to roll the live box back.
    pm = world.cog.procman
    pm.probation = {"tag": "engine-y", "swapped_at": time.time(), "healthy_at": None, "exits": 0,
                    "backup": None, "db_snapshot": None}
    called = []

    async def fake_rb(pw, why):
        called.append(why)
        return "rolled"
    pm.rollback_bfdb = fake_rb
    pm._bfdb = None
    assert not asyncio.run(pm._probation_tick(False, "pw"))
    assert not called and pm.probation is not None


# ---- log analyzer -------------------------------------------------------------------


ENGINE_LOG = """13:05:25 [INFO] initializing db
13:05:26 [WARN] (20) bflib::db: objective "Kutaisi" has no logistics hub (id 12345)
13:05:27 [WARN] (20) bflib::db: objective "Batumi" has no logistics hub (id 999)
13:05:28 [ERROR] (20) bflib: panicked at bflib/src/lib.rs:4422:9: index out of bounds: the len is 3 but the index is 7
stack backtrace:
   0: std::panicking
13:05:29 [INFO] player 0123456789abcdef0123456789abcdef joined from 192.168.1.20
"""

BOT_LOG = """2026-09-26 13:04:38.123 INFO\tstarting
2026-09-26 13:04:39.001 ERROR\tFowlEngine: tick failed
Traceback (most recent call last):
  File "plugins/fowlengine/commands.py", line 10, in tick
    x = y[3]
IndexError: list index out of range
2026-09-26 13:04:40.001 INFO\tok
"""

DCS_LOG = """2026-09-26 13:04:38.123 ERROR   ASSET (Main): texture missing foo.dds
2026-09-26 13:04:39.123 ERROR   SCRIPTING (Main): [string "bflib"]:12: attempt to index a nil value
2026-09-26 13:04:40.123 ALERT   EDCORE (Main): # -------------- 20260926-130440 --------------
"""


def test_parse_and_fingerprint():
    ents = la.parse_entries("engine:vs1", ENGINE_LOG.splitlines(), "WARN")
    assert [e.level for e in ents] == ["WARN", "WARN", "PANIC"]
    assert la.fingerprint(ents[0]) == la.fingerprint(ents[1])  # same bug, different ids/names? no --
    assert "stack backtrace:" in ents[2].full
    bot = la.parse_entries("bot", BOT_LOG.splitlines())
    assert len(bot) == 1 and "IndexError" in bot[0].full
    assert "IndexError" in la.signature(bot[0])
    dcs = la.parse_entries("dcs:vs1", DCS_LOG.splitlines())
    assert [e.level for e in dcs] == ["ERROR", "CRASH"]   # the ASSET chatter is not an issue


def test_scrub():
    s = la.scrub("pw hunter22 from 10.0.0.5 ucid 0123456789abcdef0123456789abcdef "
                 "https://discord.com/api/webhooks/1/abc token=XYZXYZXYZ", ["hunter22"])
    assert "hunter22" not in s and "10.0.0.5" not in s and "0123456789abcdef" not in s
    assert "webhooks/1" not in s and "XYZXYZ" not in s


def test_analyzer_scan_rotation_archive_and_report(world):
    s1 = world.servers[0]
    logf = Path(s1.instance.home, "Logs", "bfnext.txt")
    logf.write_text(ENGINE_LOG)
    an = la.LogAnalyzer(world.cog, log, str(world.tmp / "config" / "issues.json"))
    world.cog.issues = an
    r = asyncio.run(an.scan())
    issues = an.listing()
    assert len(issues) == 2  # the two WARNs are one issue; the panic another
    warn = next(i for i in issues if i["level"] == "WARN")
    assert warn["count"] == 2
    # first sight = backlog -> recorded but not announced
    assert not any("New" in n for n in world.cog.notices)

    # new lines + rotation between scans: nothing may be lost
    with open(logf, "a") as fh:
        fh.write("13:06:00 [ERROR] (20) bflib: last words before the crash\n")
    rotated = logf.with_name("bfnext20260926T130600Z.txt")
    os.rename(logf, rotated)
    logf.write_text("13:07:00 [ERROR] (20) bflib: fresh start error\n")
    r = asyncio.run(an.scan())
    sigs = [i["signature"] for i in an.listing()]
    assert any("last words" in s for s in sigs), sigs
    assert any("fresh start" in s for s in sigs), sigs
    assert any("New" in n for n in world.cog.notices)  # live errors are announced

    # archive holds everything, including INFO lines and the scrub-free raw text
    idx = an.archive_index()
    eng = next(x for x in idx if x["source"].startswith("engine"))
    day = eng["days"][0]["date"]
    lines = an.archive_read(eng["source"], day, 1000)
    assert any("initializing db" in l for l in lines)
    assert any("last words" in l for l in lines)
    assert any("fresh start" in l for l in lines)
    assert an.archive_read(eng["source"], day, 1000, grep="fresh") == ["13:07:00 [ERROR] (20) bflib: fresh start error"]

    # the report is scrubbed
    rep = an.report()
    assert "# Fowl Engine issue report" in rep
    assert "0123456789abcdef0123456789abcdef" not in rep

    # regressions
    fid = warn["id"]
    an.set_status(fid, "fixed")
    with open(logf, "a") as fh:
        fh.write('13:08:00 [WARN] (20) bflib::db: objective "Poti" has no logistics hub (id 7)\n')
    asyncio.run(an.scan())
    assert an.state["issues"][fid]["status"] == "regressed"

    # a state reload (bot restart) keeps issues and cursors
    an2 = la.LogAnalyzer(world.cog, log, str(world.tmp / "config" / "issues.json"))
    assert fid in an2.state["issues"]
    r = asyncio.run(an2.scan())
    assert r["read"].get(f"engine:{s1.name}") == 0


def test_archive_maintenance_gzips_and_prunes(world):
    an = la.LogAnalyzer(world.cog, log, str(world.tmp / "config" / "issues.json"))
    root = Path(an.archive_root())
    d = root / "bot"
    d.mkdir(parents=True)
    (d / "2020-01-01.log").write_text("ancient\n")
    (d / "2099-01-01.log").write_text("future\n")   # not today, not expired -> compressed
    an._archive_maintenance()
    assert not (d / "2020-01-01.log").exists()
    assert (d / "2099-01-01.log.gz").exists()
    assert gzip.open(d / "2099-01-01.log.gz", "rt").read() == "future\n"
    assert an.archive_read("bot", "2099-01-01") == ["future"]


# ---- ops API over HTTP --------------------------------------------------------------


def test_ops_api_http(world):
    from fastapi import FastAPI
    from fastapi.testclient import TestClient

    cfgfile = Path(world.cog.node.config_dir, "plugins", "fowlengine.yaml")
    cfgfile.parent.mkdir(parents=True, exist_ok=True)
    cfgfile.write_text(
        "# top comment\nDEFAULT:\n  admin_password: \"s3cretpw\"\n  bfdb:\n    manage: true\n"
        "    exe: x.exe\n    home: h\n    dcsserverbot_api_key: KEY123  # keep me\n"
        "  gci:\n    blue_eam_password: ''\n")
    world.cog.locals = {"DEFAULT": {**world.cfg, "admin_password": "s3cretpw"}}  # what the bot loaded
    world.cog.updater = au.Updater(world.cog, log, str(world.tmp / "config" / "upd.json"))
    world.cog.issues = la.LogAnalyzer(world.cog, log, str(world.tmp / "config" / "issues.json"))
    api = oa.OpsApi(world.cog)
    app = FastAPI()
    api.mount(app)
    c = TestClient(app)
    base = "/stats/fowlengine/ops"
    assert c.get(f"{base}/status").status_code == 403
    assert c.get(f"{base}/status", headers={"X-API-Key": "nope"}).status_code == 403
    H = {"X-API-Key": "KEY123"}
    st = c.get(f"{base}/status", headers=H)
    assert st.status_code == 200, st.text
    body = st.json()
    assert {s["name"] for s in body["servers"]} == {"vs1", "vs2"}
    assert body["bfdb"]["managed"] is True
    assert body["updates"]["config"]["source"] == "folder"

    # config: masked on the way out, unmasked on the way in, comments kept
    g = c.get(f"{base}/config", headers=H).json()
    assert "s3cretpw" not in g["yaml"] and "KEY123" not in g["yaml"] and g["masked"] == 2
    edited = g["yaml"].replace("manage: true", "manage: true\n    health_failures: 5")
    p = c.post(f"{base}/config", headers=H, json={"yaml": edited, "base_mtime": g["mtime"]})
    assert p.status_code == 200, p.text
    saved = cfgfile.read_text()
    assert "s3cretpw" in saved and "KEY123" in saved and "health_failures: 5" in saved
    assert "# top comment" in saved and "# keep me" in saved
    # stale base -> 409
    p = c.post(f"{base}/config", headers=H, json={"yaml": edited, "base_mtime": 1.0})
    assert p.status_code == 409
    # broken structure -> 400
    p = c.post(f"{base}/config", headers=H, json={"yaml": "DEFAULT: [1, 2]\n"})
    assert p.status_code == 400
    assert os.listdir(api.config_backup_dir)

    # settings
    r = c.post(f"{base}/update/settings", headers=H, json={"changes": {"apply": "next_restart"}})
    assert r.status_code == 200 and r.json()["config"]["apply"] == "next_restart"
    r = c.post(f"{base}/update/settings", headers=H, json={"changes": {"apply": "bogus"}})
    assert r.status_code == 400

    # issues + report + archive
    Path(world.servers[0].instance.home, "Logs", "bfnext.txt").write_text(ENGINE_LOG)
    assert c.post(f"{base}/issues/scan", headers=H).status_code == 200
    iss = c.get(f"{base}/issues", headers=H).json()
    assert iss["summary"]["open"] == 2
    rep = c.get(f"{base}/issues/report", headers=H)
    assert rep.status_code == 200 and rep.text.startswith("# Fowl Engine issue report")
    idx = c.get(f"{base}/archive", headers=H).json()
    src = next(s for s in idx["sources"] if s["source"].startswith("engine"))
    txt = c.get(f"{base}/archive/read", headers=H,
                params={"source": src["source"], "date": src["days"][0]["date"], "format": "text"})
    assert "initializing db" in txt.text
    fid = iss["issues"][0]["id"]
    assert c.post(f"{base}/issues/status", headers=H, json={"id": fid, "status": "ignored"}).status_code == 200
    assert c.get(f"{base}/issues", headers=H).json()["summary"]["open"] == 1
    # bulk: mark the rest fixed, reopen both, then delete them by id
    rest = [i["id"] for i in iss["issues"][1:]]
    r = c.post(f"{base}/issues/status", headers=H, json={"ids": rest + ["nope"], "status": "fixed"})
    assert r.status_code == 200 and "1 issue" in r.json()["message"]
    assert c.get(f"{base}/issues", headers=H).json()["summary"]["open"] == 0
    all_ids = [fid] + rest
    assert c.post(f"{base}/issues/status", headers=H, json={"ids": all_ids, "status": "open"}).status_code == 200
    assert c.get(f"{base}/issues", headers=H).json()["summary"]["open"] == 2
    assert c.post(f"{base}/issues/status", headers=H, json={"ids": ["nope"], "status": "fixed"}).status_code == 404
    assert c.post(f"{base}/issues/status", headers=H, json={"ids": all_ids, "status": "bogus"}).status_code == 400
    r = c.post(f"{base}/issues/clear", headers=H, json={"ids": [fid]})
    assert r.status_code == 200 and "deleted 1" in r.json()["message"]
    assert len(c.get(f"{base}/issues", headers=H, params={"closed": 1}).json()["issues"]) == 1
    r = c.post(f"{base}/issues/clear", headers=H, json={"which": "all"})
    assert "deleted 1" in r.json()["message"]
    assert c.get(f"{base}/issues", headers=H, params={"closed": 1}).json()["issues"] == []

    # logs tail, with a secret redacted
    Path(world.home, "procman-bfdb-boot.log").write_text("boot with s3cretpw\n")
    lg = c.get(f"{base}/logs", headers=H, params={"which": "bfdb_boot"}).json()
    assert lg["lines"] == ["boot with ***"]

    api.unregister()
    assert not [r for r in app.router.routes if str(getattr(r, "path", "")).startswith(base)]


# ---- the BFBinaries extension hands its swap to probation ---------------------------


def test_bfbinaries_extension_starts_probation(world, monkeypatch):
    import importlib.util

    class Extension:
        def __init__(self, server, config):
            self.server, self.config = server, config
            self.name = "BFBinaries"
            self.log = log
            self.version = "1"

    core.Extension = Extension
    core.Server = object
    te = types.ModuleType("typing_extensions")
    te.override = lambda f: f
    monkeypatch.setitem(sys.modules, "typing_extensions", te)
    spec = importlib.util.spec_from_file_location("bfb_ext", EXT)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)

    s1 = world.servers[0]
    b = s1.instance.locals["extensions"]["BFBinaries"]
    os.makedirs(b["staging_dir"], exist_ok=True)
    Path(b["staging_dir"], "bflib.dll.pending").write_bytes(b"bflib-v9")
    Path(b["staging_dir"], "bflib.dll.pending.json").write_text(
        json.dumps({"source": "autoupdate", "tag": "engine-9", "git": "g9"}))
    upd = au.Updater(world.cog, log, str(world.tmp / "config" / "upd.json"))
    world.cog.updater = upd
    ext = mod.BFBinaries(s1, dict(b))
    monkeypatch.setattr(ext, "_fowlengine_cog", lambda: world.cog)
    ok = asyncio.run(ext.prepare())
    assert ok is True
    assert Path(b["dll_path"]).read_bytes() == b"bflib-v9"
    p = upd.state["probation"][s1.name]
    assert p["tag"] == "engine-9" and p["git"] == "g9" and os.path.exists(p["backup"])
    assert any("release engine-9" in n for n in world.cog.notices)

    # a rollback swap does NOT start another probation
    upd.state["probation"].clear()
    Path(b["staging_dir"], "bflib.dll.pending").write_bytes(b"bflib-v1")
    Path(b["staging_dir"], "bflib.dll.pending.json").write_text(json.dumps({"rollback": True, "source": "rollback"}))
    asyncio.run(ext.prepare())
    assert not upd.state["probation"]
    assert any("ROLLED BACK" in n for n in world.cog.notices)


def test_bfbinaries_extension_swaps_a_staged_bftools(world, monkeypatch):
    import importlib.util

    class Extension:
        def __init__(self, server, config):
            self.server, self.config = server, config
            self.name = "BFBinaries"
            self.log = log
            self.version = "1"

    core.Extension = Extension
    core.Server = object
    te = types.ModuleType("typing_extensions")
    te.override = lambda f: f
    monkeypatch.setitem(sys.modules, "typing_extensions", te)
    spec = importlib.util.spec_from_file_location("bfb_ext", EXT)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)

    s1 = world.servers[0]
    b = s1.instance.locals["extensions"]["BFBinaries"]
    tools = world.tmp / "s1" / "Missions" / "bftools" / "bftools.exe"
    tools.parent.mkdir(parents=True, exist_ok=True)
    tools.write_bytes(b"bftools-v1")
    s1.instance.locals["extensions"]["BFWeather"] = {"bftools": str(tools)}
    os.makedirs(b["staging_dir"], exist_ok=True)
    pend = Path(b["staging_dir"], "bftools.exe.pending")

    # the auto-updater's own is left to the updater
    pend.write_bytes(b"bftools-auto")
    Path(str(pend) + ".json").write_text(json.dumps({"source": "autoupdate", "tag": "engine-9"}))
    ext = mod.BFBinaries(s1, dict(b))
    monkeypatch.setattr(ext, "_fowlengine_cog", lambda: world.cog)
    asyncio.run(ext.prepare())
    assert tools.read_bytes() == b"bftools-v1" and pend.exists()

    # a hand-staged one goes in at DCS start, with a backup
    pend.write_bytes(b"bftools-v2")
    Path(str(pend) + ".json").write_text(json.dumps({"uploader": "admin"}))
    asyncio.run(ext.prepare())
    assert tools.read_bytes() == b"bftools-v2"
    assert not pend.exists() and not Path(str(pend) + ".json").exists()
    assert [f for f in os.listdir(tools.parent) if f.startswith("bftools.exe.backup-")]
    assert any("bftools.exe" in n for n in world.cog.notices)


def test_bftools_upload_targets():
    from fe import upload as up

    class S:
        def __init__(self, name, tools):
            self.name, self.tools = name, tools

    a, b, c = S("A", "C:/a/bftools.exe"), S("B", None), S("C", "C:/c/bftools.exe")
    binaries = lambda s: {"staging_dir": f"C:/{s.name}/_staging", "has_extension": True}  # noqa: E731
    tools_of = lambda s: s.tools  # noqa: E731
    targets, why = up.pick_bftools_targets([a, b, c], binaries, tools_of)
    assert [s.name for s, _ in targets] == ["A", "C"] and why is None
    targets, why = up.pick_bftools_targets([a, b, c], binaries, tools_of, scoped=b)
    assert targets == [] and "bftools" in why
    assert "bftools.exe" in up.ACCEPTED and "bftools.exe" in up.SWAPPED_AT_START
    import re
    assert any(re.match(p, "bftools.exe") for p in up.BFBINARY_PATTERNS)


# ---- the GitHub source, against a local fake of the GitHub API ---------------------


def test_github_source(world):
    from aiohttp import web

    dll = b"bflib-from-github"
    man = {"schema": 1, "tag": "engine-gh-1", "git": "abc", "built": "2026-09-26T00:00:00Z",
           "files": {"bflib.dll": {"sha256": sha(dll), "size": len(dll)}}}

    async def main():
        app = web.Application()
        base = {}

        async def releases(req):
            u = base["url"]
            return web.json_response([
                {"tag_name": "engine-gh-2", "draft": True, "assets": []},
                {"tag_name": "engine-gh-1", "prerelease": False, "html_url": "x", "body": "notes",
                 "assets": [{"name": "manifest.json", "browser_download_url": f"{u}/dl/manifest.json"},
                            {"name": "manifest.json.sig", "browser_download_url": f"{u}/dl/manifest.json.sig"},
                            {"name": "bflib.dll", "browser_download_url": f"{u}/dl/bflib.dll"}]}])

        raw = json.dumps(man).encode()

        async def dl(req):
            name = req.match_info["name"]
            body = {"manifest.json": raw, "manifest.json.sig": release_sign(raw).encode()}.get(name, dll)
            return web.Response(body=body)

        app.router.add_get("/repos/me/bf/releases", releases)
        app.router.add_get("/dl/{name}", dl)
        runner = web.AppRunner(app)
        await runner.setup()
        site = web.TCPSite(runner, "127.0.0.1", 0)
        await site.start()
        port = site._server.sockets[0].getsockname()[1]
        base["url"] = f"http://127.0.0.1:{port}"
        au.GITHUB_API = base["url"]
        world.cfg["autoupdate"].update({"source": "github", "repo": "me/bf", "files": ["bflib.dll"]})
        upd = au.Updater(world.cog, log, str(world.tmp / "config" / "upd.json"))
        res = await upd.check()
        await runner.cleanup()
        return upd, res

    upd, res = asyncio.run(main())
    assert res["ok"] and res["latest"] == "engine-gh-1", res
    st = world.servers[0].instance.locals["extensions"]["BFBinaries"]["staging_dir"]
    assert Path(st, "bflib.dll.pending").read_bytes() == dll
    assert upd.state["latest"]["notes"] == "notes"


def test_fresh_box_applies_staged_bfdb(world):
    """No bfdb.exe yet (a new install): start() must apply the staged one
    instead of giving up."""
    pm = world.cog.procman
    os.remove(world.exe)
    os.makedirs(pm.staging_dir, exist_ok=True)
    Path(pm.staging_dir, "bfdb.exe.pending").write_bytes(b"bfdb-first")
    Path(pm.staging_dir, "bfdb.exe.pending.json").write_text(json.dumps({"source": "autoupdate", "tag": "engine-1"}))
    pm._start_resolver = lambda: asyncio.sleep(0)
    pm._kill_orphan_bfdb = lambda: None
    pm._orphan_bfdb_procs = lambda: []
    asyncio.run(pm.start("pw"))          # launching the fake exe fails; that's fine here
    assert world.exe.read_bytes() == b"bfdb-first"
    assert pm.probation and pm.probation["tag"] == "engine-1" and pm.probation["backup"] is None


def test_start_waits_out_a_bfdb_that_will_not_die(world):
    """A hung bfdb.exe that survives its kill still holds the sled lock:
    launching another only fails on that lock (Oct 27), so don't, and say so
    once."""
    pm = world.cog.procman
    notes = []

    async def note(msg):
        notes.append(msg)

    class _Stuck:
        pid = 6988

        def is_running(self):
            return True
    pm._safe_notify = note
    pm._start_resolver = lambda: asyncio.sleep(0)
    pm._request_shutdown = lambda pw: asyncio.sleep(0, result=False)
    pm._orphan_bfdb_procs = lambda: [_Stuck()]
    pm._kill_orphan_bfdb = lambda: [_Stuck()]
    asyncio.run(pm.start("pw"))
    asyncio.run(pm.start("pw"))
    assert pm._bfdb is None
    assert len([n for n in notes if "bfdb is stuck" in n]) == 1

    # once it is gone, the next start launches again and re-arms the notice
    pm._orphan_bfdb_procs = lambda: []
    asyncio.run(pm.start("pw"))
    assert pm._stuck_noted is False


def test_dcs_texture_lines_are_not_crashes():
    """DCS logs 'No suitable driver found to mount ...crash...texture' on every
    start; only the dump header / exception mean DCS actually crashed."""
    benign = [
        "2026-09-25 20:58:29.878 ERROR   EDCORE (Main): No suitable driver found to mount "
        "mods/terrains/syria/models/crash/crash.texture.min.zip",
        "2026-09-25 20:55:57.590 ERROR   EDCORE (Main): No suitable driver found to mount "
        "mods/terrains/caucasus/models/crashmodels/crashmodels.texture",
    ]
    assert la.parse_entries("dcs:vs1", benign) == []
    real = [
        "2026-09-26 10:22:33.000 ALERT   EDCORE (Main): # -------------- 20260926-102233 --------------",
        "2026-09-26 10:22:33.001 ALERT   EDCORE (Main): # C0000005 ACCESS_VIOLATION at 00007ff6 00:00000000",
    ]
    crash = la.parse_entries("dcs:vs1", real)
    assert [e.level for e in crash] == ["CRASH"]          # header + exception: one crash
    assert "ACCESS_VIOLATION" in crash[0].full


# vs1, 1 Nov 07:31: died in Tacview's export hook. The report showed the dump
# header and the exception as two issues and dropped the stack.
VS1_CRASH = """2026-11-01 07:31:34.437 INFO    Scripting (Main): event:type=end shooting,initiatorPilotName=OB1
2026-11-01 07:31:36.925 INFO    EDCORE (Main): try to write dump information
2026-11-01 07:31:37.006 INFO    EDCORE (Main): # -------------- 20261101-073137 --------------
2026-11-01 07:31:37.008 INFO    EDCORE (Main): DCS/2.9.31.29434 (x86_64; MT; Windows NT 10.0.26300)
2026-11-01 07:31:37.008 INFO    EDCORE (Main): C:\\Program Files\\Eagle Dynamics\\DCS World Server\\bin\\lua.dll
2026-11-01 07:31:37.010 INFO    EDCORE (Main): # C0000005 ACCESS_VIOLATION at 00007ff9d4639511 00:00000000
2026-11-01 07:31:37.013 INFO    EDCORE (Main): 0x0000000000009511 (lua): luaF_newproto + 0x12D1
2026-11-01 07:31:37.018 INFO    EDCORE (Main): 0x0000000000001eaf (lua): lua_pushstring + 0x5F
2026-11-01 07:31:37.018 INFO    EDCORE (Main): 0x000000000098c3cc (DCS_server): SW + 0x23E6AC
2026-11-01 07:31:37.020 INFO    EDCORE (Main): 0x000000000001540b (tacview): (function-name not available) + 0x0
2026-11-01 07:31:37.436 INFO    EDCORE (Main): Minidump created.
2026-11-01 07:31:37.436 INFO    Lua::Config (Main): stack traceback:
\t[C]: in function 'ExportUpdateBegin'
\t[string "C:\\Users\\atpad\\Saved Games\\DCS.vectorstrike_1\\Scripts/TacviewGameExport.lua"]:69: in function <...>
2026-11-01 07:31:37.436 INFO    APP (Main): enumerating loaded modules
"""


def test_dcs_crash_is_one_issue_with_its_stack():
    ents = la.parse_entries("dcs:vs1", VS1_CRASH.splitlines())
    assert [e.level for e in ents] == ["CRASH"]
    full = ents[0].full
    assert "ACCESS_VIOLATION" in full and "lua_pushstring" in full
    assert "TacviewGameExport.lua" in full and "enumerating" not in full
    sig = la.signature(ents[0])
    assert "ACCESS_VIOLATION" in sig and "lua:lua_pushstring" in sig and "tacview:" in sig
    # The same crash on another day is the same issue; a different stack is not.
    again = la.parse_entries("dcs:vs1", VS1_CRASH.replace("20261101-073137", "20261105-120000").splitlines())
    assert la.fingerprint(again[0]) == la.fingerprint(ents[0])
    other = la.parse_entries("dcs:vs1", VS1_CRASH.replace("(tacview)", "(bflib)").splitlines())
    assert la.fingerprint(other[0]) != la.fingerprint(ents[0])


def test_crash_files_are_one_entry_per_crash(world):
    an = la.LogAnalyzer(world.cog, log, str(world.tmp / "config" / "issues.json"))
    logs = Path(world.servers[0].instance.home, "Logs")
    logs.mkdir(parents=True, exist_ok=True)
    assert an._crash_dumps() == []          # first look: what is there is history
    (logs / "dcs.20261101-073137.crash").write_text(
        "# C0000005 ACCESS_VIOLATION at 00007ff9d4639511\n0x9511 (lua): luaF_newproto + 0x12D1\n")
    (logs / "dcs.20261101-073137.dmp").write_bytes(b"MDMP")
    ents = an._crash_dumps()
    assert len(ents) == 1 and ents[0].level == "CRASH"
    assert ".dmp" in ents[0].full and ".crash" in ents[0].full
    assert "ACCESS_VIOLATION" in ents[0].full
    assert an._crash_dumps() == []          # seen once, reported once


# ---- release signing ----------------------------------------------------------------


MANAGER = BOT.parent / "bfmanager" / "src-tauri"


@pytest.mark.parametrize("pure", [True, False])
def test_minisign_verifies_a_real_tauri_signature(pure):
    """bfmanager's fixture was signed with the real key by `tauri signer sign`
    -- the same tool publish-release.ps1 signs engine manifests with."""
    if not pure:
        pytest.importorskip("cryptography")
    data = (MANAGER / "tests" / "fixture.bin").read_bytes()
    sig = (MANAGER / "tests" / "fixture.bin.sig").read_text()
    pub = (MANAGER / "updater.pub").read_text()
    assert "fixture.bin" in ms.verify(data, sig, pub, pure=pure)
    with pytest.raises(ms.SignatureError):
        ms.verify(data + b"x", sig, pub, pure=pure)
    with pytest.raises(ms.SignatureError):
        ms.verify(data, sig, TEST_PUB, pure=pure)   # wrong key


def test_minisign_formats_and_trusted_comment():
    raw = b'{"tag": "x"}'
    for wrap in (True, False):
        for prehash in (True, False):
            assert ms.verify(raw, release_sign(raw, wrap, prehash), TEST_PUB, pure=True)
    # the bare RW... line works as the key too
    bare = TEST_PUB.strip().splitlines()[-1]
    assert ms.verify(raw, release_sign(raw), bare)
    # a swapped trusted comment is caught by the global signature
    import base64
    body = base64.b64decode(release_sign(raw)).decode().replace("file:manifest.json", "file:evil")
    with pytest.raises(ms.SignatureError):
        ms.verify(raw, body, TEST_PUB, pure=True)


def test_unsigned_or_forged_release_is_refused(world):
    st1 = world.servers[0].instance.locals["extensions"]["BFBinaries"]["staging_dir"]
    upd = au.Updater(world.cog, log, str(world.tmp / "config" / "upd.json"))
    # no signature at all
    publish(world.rel, "engine-u-000001", {"bflib.dll": b"evil"}, "2026-09-26T10:00:00Z", sign=None)
    res = asyncio.run(upd.check())
    assert not res["ok"] and "unsigned" in res["error"], res
    assert not Path(st1, "bflib.dll.pending").exists()
    # signed by somebody else's key
    shutil.rmtree(world.rel)
    _, other = make_key(seed=b"\x09" * 32)
    publish(world.rel, "engine-u-000002", {"bflib.dll": b"evil"}, "2026-09-26T11:00:00Z", sign=other)
    res = asyncio.run(upd.check())
    assert not res["ok"] and "signature check failed" in res["error"], res
    # a genuine signature over a manifest edited afterwards
    shutil.rmtree(world.rel)
    publish(world.rel, "engine-u-000003", {"bflib.dll": b"good"}, "2026-09-26T12:00:00Z")
    mpath = world.rel / "engine-u-000003" / "manifest.json"
    doc = json.loads(mpath.read_text())
    doc["files"]["bflib.dll"]["sha256"] = sha(b"evil")
    mpath.write_text(json.dumps(doc))
    (world.rel / "engine-u-000003" / "bflib.dll").write_bytes(b"evil")
    res = asyncio.run(upd.check())
    assert not res["ok"] and "signature check failed" in res["error"], res
    assert not Path(st1, "bflib.dll.pending").exists()
    # and no pinned key: nothing is even looked at
    world.cfg["autoupdate"]["public_key"] = ""
    upd.reload_config()
    res = asyncio.run(upd.check())
    assert not res["ok"] and "public_key is not set" in res["error"]


def test_bot_plugin_is_not_a_runtime_key(world):
    upd = au.Updater(world.cog, log, str(world.tmp / "config" / "upd.json"))
    with pytest.raises(ValueError):
        upd.set_overrides({"bot_plugin": True})
    # a stale override from an older version is ignored
    assert au.UpdateConfig.from_dicts({}, {"bot_plugin": True}).bot_plugin is False


def test_remote_node_staging_verifies_the_download(world):
    class RemoteNode:
        name = "RANGE"
        is_remote = True

        def __init__(self, payload):
            self.files, self.payload = {}, payload

        async def create_directory(self, path):
            pass

        async def write_file(self, path, url, overwrite=False):
            self.files[path] = self.payload
            return UploadStatus.OK

        async def read_file(self, path):
            return self.files[path]

        async def remove_file(self, path):
            self.files.pop(path, None)

        async def rename_file(self, old, new, force=False):
            self.files[new] = self.files.pop(old)

    upd = au.Updater(world.cog, log, str(world.tmp / "config" / "upd.json"))
    s = world.servers[0]
    good = b"engine"
    latest = {"tag": "engine-r-1", "urls": {"bflib.dll": "http://x/bflib.dll"}}
    meta = {"sha256": sha(good)}
    for payload, ok in ((b"tampered", False), (good, True)):
        node = RemoteNode(payload)
        s.node = node
        t = au.DllTarget(server=s, name=s.name, dll_name="bflib.dll", dll_path="x", staging_dir="C:/st",
                         remote=True, home=None)
        upd.state.pop("remote_staged", None)
        assert asyncio.run(upd._stage_remote(t, "bflib.dll", meta, latest, [s.name])) is ok
        pend = os.path.join("C:/st", "bflib.dll.pending")
        assert (pend in node.files) is ok
        assert not any(k.endswith(".part") for k in node.files)


# ---- probation vs a scheduled restart ----------------------------------------------


def test_scheduled_restart_is_not_a_crash(world):
    upd = au.Updater(world.cog, log, str(world.tmp / "config" / "upd.json"))
    s1 = world.servers[0]
    upd.state["probation"] = {s1.name: {"server": s1.name, "dll": "bflib.dll", "live": "x", "backup": None,
                                        "tag": "engine-ok", "swapped_at": time.time(), "sidecar": None,
                                        "running_secs": 0.0, "loaded_at": None, "crashes": 0}}
    rolled = []

    async def fake_rollback(server, why):
        rolled.append(why)
        return "rolled"
    upd.rollback_dll = fake_rollback
    # RUNNING -> SHUTTING_DOWN for a second or two -> SHUTDOWN, all between two 30 s ticks
    for st in (Status.RUNNING, Status.SHUTTING_DOWN, Status.SHUTDOWN):
        s1.status = st
        upd.sample_status()
    upd._last_status = {s1.name: "RUNNING"}
    asyncio.run(upd._probation_phase(30))
    assert rolled == []
    # a real crash: straight from RUNNING to SHUTDOWN
    upd._orderly.clear()
    for st in (Status.RUNNING, Status.SHUTDOWN):
        s1.status = st
        upd.sample_status()
    asyncio.run(upd._probation_phase(30))
    assert rolled and "crashed" in rolled[0]


# ---- rollback never restores the bad build -------------------------------------------


def test_newest_backup_skips_failed_and_identical(tmp_path):
    live = tmp_path / "bflib.dll"
    live.write_bytes(b"bad")
    (tmp_path / "bflib.dll.backup-20260101-000000").write_bytes(b"good")
    (tmp_path / "bflib.dll.backup-20260102-000000").write_bytes(b"bad")     # == live
    (tmp_path / "bflib.dll.failed-20260103-000000").write_bytes(b"worse")
    assert au.Updater._newest_backup(str(live)).endswith("backup-20260101-000000")


# ---- ops API: protected keys, secrets next to a changed URL --------------------------


def test_protected_changes():
    old = {"DEFAULT": {"bfdb": {"exe": "a.exe", "health_failures": 3, "netidx_resolver_cmd": ["netidx"],
                                "instances": [{"id": "vs1", "stats_jsonl": "a"}]},
                       "autoupdate": {"source": "github", "channel": "stable"},
                       "status_channel": 1}}
    import copy
    new = copy.deepcopy(old)
    new["DEFAULT"]["bfdb"]["health_failures"] = 5
    new["DEFAULT"]["status_channel"] = 2
    new["DEFAULT"]["autoupdate"]["channel"] = "beta"
    assert oa.protected_changes(new, old) == []
    new["DEFAULT"]["bfdb"]["netidx_resolver_cmd"] = ["powershell", "-c", "calc"]
    new["DEFAULT"]["autoupdate"]["folder"] = "\\\\evil\\share"
    new["DEFAULT"]["bfdb"]["instances"][0]["stats_jsonl"] = "b"
    new["DEFAULT"]["bfdb"]["instances"].append({"id": "vs2", "engine_config": "c"})
    new["DEFAULT"]["gci"] = {"piper_exe": "x.exe"}
    got = set(oa.protected_changes(new, old))
    assert got == {"DEFAULT.bfdb.netidx_resolver_cmd", "DEFAULT.autoupdate.folder",
                   "DEFAULT.bfdb.instances[0].stats_jsonl", "DEFAULT.bfdb.instances[1].engine_config",
                   "DEFAULT.gci.piper_exe"}, got
    # removing one counts too
    del new["DEFAULT"]["bfdb"]["exe"]
    assert "DEFAULT.bfdb.exe" in oa.protected_changes(new, old)


def test_masked_secret_not_carried_to_a_new_url():
    old = {"bfdb": {"news_llm_url": "https://api.openai.com/v1", "news_llm_key": "sk-real"}}
    new = {"bfdb": {"news_llm_url": "https://api.openai.com/v1", "news_llm_key": oa.SECRET_MASK}}
    oa.unmask_secrets(new, old)
    assert new["bfdb"]["news_llm_key"] == "sk-real"
    new = {"bfdb": {"news_llm_url": "https://evil.example", "news_llm_key": oa.SECRET_MASK}}
    with pytest.raises(ValueError):
        oa.unmask_secrets(new, old)


def test_config_post_refuses_protected_edit(world):
    from fastapi import FastAPI
    from fastapi.testclient import TestClient

    cfgfile = Path(world.cog.node.config_dir, "plugins", "fowlengine.yaml")
    cfgfile.parent.mkdir(parents=True, exist_ok=True)
    cfgfile.write_text("DEFAULT:\n  ops_api:\n    api_key: OPSKEY\n  bfdb:\n    manage: true\n    exe: x.exe\n"
                       "    home: h\n    dcsserverbot_api_key: RESTKEY\n")
    world.cfg["ops_api"] = {"api_key": "OPSKEY"}
    api = oa.OpsApi(world.cog)
    app = FastAPI()
    api.mount(app)
    c = TestClient(app)
    base = "/stats/fowlengine/ops"
    # the RestAPI key is no longer enough once ops_api.api_key is set
    assert c.get(f"{base}/config", headers={"X-API-Key": "RESTKEY"}).status_code == 403
    H = {"X-API-Key": "OPSKEY"}
    g = c.get(f"{base}/config", headers=H).json()
    evil = g["yaml"].replace("exe: x.exe", "exe: x.exe\n    netidx_resolver_cmd: [powershell, -c, calc]")
    r = c.post(f"{base}/config", headers=H, json={"yaml": evil, "base_mtime": g["mtime"]})
    assert r.status_code == 403 and "netidx_resolver_cmd" in r.json()["error"]
    assert "powershell" not in cfgfile.read_text()


def test_ops_api_rest_key_fallback_and_require_own_key(world):
    from fastapi import FastAPI
    from fastapi.testclient import TestClient

    base = "/stats/fowlengine/ops"

    def client():
        app = FastAPI()
        oa.OpsApi(world.cog).mount(app)
        return TestClient(app)

    # default: no ops_api.api_key -> the RestAPI key still works
    world.cfg["ops_api"] = {}
    assert oa.OpsApi(world.cog)._api_key() == "KEY123"
    assert client().get(f"{base}/status", headers={"X-API-Key": "KEY123"}).status_code != 403
    # opt-in: refuse the fallback, so nothing is accepted until api_key is set
    world.cfg["ops_api"] = {"require_own_key": True}
    assert oa.OpsApi(world.cog)._api_key() is None
    assert client().get(f"{base}/status", headers={"X-API-Key": "KEY123"}).status_code == 403
    world.cfg["ops_api"] = {"require_own_key": True, "api_key": "OPSKEY"}
    assert oa.OpsApi(world.cog)._api_key() == "OPSKEY"
    assert client().get(f"{base}/status", headers={"X-API-Key": "KEY123"}).status_code == 403


# ---- heartbeat ---------------------------------------------------------------------------


def test_heartbeat_settings_and_targets():
    assert hb.settings({}) is None
    assert hb.settings({"heartbeat": {"url": ""}}) is None
    assert hb.settings({"heartbeat": {"url": "https://x/1", "enabled": False}}) is None
    assert "error" in hb.settings({"heartbeat": {"url": "ftp://x/1"}})
    s = hb.settings({"heartbeat": {"url": "https://hc-ping.com/abc/", "interval_seconds": 1}})
    assert s["url"] == "https://hc-ping.com/abc" and s["interval"] == hb.MIN_INTERVAL
    assert hb.ping_target(s, False, False) == ("https://hc-ping.com/abc", "bot up")
    assert hb.ping_target(s, True, True)[0] == "https://hc-ping.com/abc"
    assert hb.ping_target(s, True, False) == ("https://hc-ping.com/abc/fail", "bot up, bfdb DOWN")
    s["fail_when_bfdb_down"] = False
    assert hb.ping_target(s, True, False)[0] == "https://hc-ping.com/abc"


def test_heartbeat_tick_paces_and_survives_errors():
    sent = []

    class PM:
        enabled = True

        def is_running(self):
            return False

    cog = types.SimpleNamespace(procman=PM(),
                                get_config=lambda: {"heartbeat": {"url": "https://hc/x", "interval_seconds": 60}})
    h = hb.Heartbeat(cog, log)

    async def post(url, body, timeout):
        sent.append((url, body))
        if len(sent) == 2:
            raise OSError("network down")

    h._post = post
    run = asyncio.run
    assert run(h.tick(now=1000)) == "https://hc/x/fail"
    assert run(h.tick(now=1030)) is None             # not due yet
    assert run(h.tick(now=1061)) == "https://hc/x/fail" and h._failing   # error swallowed
    assert run(h.tick(now=1122)) and not h._failing
    assert sent[0] == ("https://hc/x/fail", "bot up, bfdb DOWN") and len(sent) == 3


# ---- procman: redaction, restart folding, loopback defaults ---------------------------


def test_redact_hides_every_secret_flag(world):
    pm = world.cog.procman
    line = pm._redact(["--db", "x", "--admin-password", "p1", "--news-llm-key", "sk-1", "--discord-client-secret",
                       "s", "--log-read-token", "t", "--some-api-key=k2", "--listen-address", "127.0.0.1:8880"])
    words = line.split()
    for secret in ("p1", "sk-1", "s", "t", "--some-api-key=k2"):
        assert secret not in words, line
    assert "--some-api-key=***" in words and "127.0.0.1:8880" in words
    # the LLM key goes through the environment, not the command line
    world.cfg["bfdb"]["news_llm_key"] = "sk-env"
    pm.reload_config(world.cfg)
    assert "sk-env" not in " ".join(pm._build_args("pw", False))
    assert pm._bfdb_env()["BFDB_NEWS_LLM_KEY"] == "sk-env"
    assert pm.api_url == "http://127.0.0.1:8880"
    assert "127.0.0.1:8880" in pm._build_args("pw", False)


def test_concurrent_restarts_are_serialised_and_folded(world):
    pm = world.cog.procman
    events = []

    async def fake_stop(**kw):
        events.append("stop")
        await asyncio.sleep(0.01)

    async def fake_start(pw):
        events.append("start")
        await asyncio.sleep(0.01)
    pm._stop_unlocked = fake_stop
    pm._start_unlocked = fake_start

    async def main():
        await asyncio.gather(*(pm.restart("pw") for _ in range(5)))
    asyncio.run(main())
    # never interleaved, and the 3 requests that queued behind a running one became one
    assert events == ["stop", "start", "stop", "start"], events


def test_archive_source_cannot_escape():
    for bad in ("..", ".", "...", "../..", "..\\x"):
        assert ".." != la.LogAnalyzer._safe(bad) and la.LogAnalyzer._safe(bad) not in (".", "..")
    assert la.LogAnalyzer._safe("engine_vs1") == "engine_vs1"


# ---- coalition roles: servers sharing one role pair are synced as one -------------


def _apply_roles_fn():
    import ast
    src = (PLUGIN / "cog_coalition.py").read_text(encoding="utf-8")
    fn = next(n for n in ast.walk(ast.parse(src))
              if isinstance(n, ast.AsyncFunctionDef) and n.name == "_apply_coalition_roles")
    fake = types.SimpleNamespace(Forbidden=type("Forbidden", (Exception,), {}))
    # ROLE_KINDS[0] is the default `kind`; its `fetch` is never called here.
    coalition = {"label": "coalition", "keys": (("Blue", "blue"), ("Red", "red")), "fetch": None,
                 "endpoint": "/api/admin/pilot-sides", "granted": "registered coalition",
                 "revoked": "no matching coalition registration", "empty_ok": False}
    ns = {"discord": fake, "REVOKE_MIN_PER_TICK": 10, "REVOKE_MAX_FRACTION": 0.25,
          "ROLE_KINDS": [coalition]}
    exec(compile(ast.Module(body=[fn], type_ignores=[]), "cog_coalition.py", "exec"), ns)
    return ns["_apply_coalition_roles"]


class _Role:
    def __init__(self, rid):
        self.id, self.name, self.members = rid, f"role{rid}", []


class _Member:
    def __init__(self, mid, *roles):
        self.id, self.roles = mid, []
        for r in roles:
            self._add(r)

    def _add(self, r):
        self.roles.append(r)
        r.members.append(self)

    async def add_roles(self, r, reason=None):
        self._add(r)

    async def remove_roles(self, r, reason=None):
        self.roles.remove(r)
        r.members.remove(self)


def test_shared_role_pair_keeps_pilots_backed_by_either_server():
    apply = _apply_roles_fn()
    blue, red = _Role(1), _Role(2)
    modern_only = _Member(10, blue)      # Blue on Modern, never flew 2008
    both = _Member(11, blue)             # Blue on Modern, Red on 2008
    stray = _Member(12, red)             # registered nowhere
    members = {"u10": modern_only, "u11": both}

    class _Bot:
        async def get_member_by_ucid(self, ucid):
            return members.get(ucid)
    cog = types.SimpleNamespace(bot=_Bot(), log=log)
    g = {"roles": {"Blue": blue, "Red": red}, "cr": {}, "servers": ["vs1", "vs2"],
         "complete": True,
         # merged: vs1 says u10/u11 Blue, vs2 says u11 Red
         "sides": {"u10": {"Blue"}, "u11": {"Blue", "Red"}}}
    asyncio.run(apply(cog, g))
    assert blue in modern_only.roles           # not stripped by the 2008 roster
    assert blue in both.roles and red in both.roles
    assert red not in stray.roles              # unbacked role still revoked


def test_incomplete_roster_never_revokes():
    apply = _apply_roles_fn()
    blue, red = _Role(1), _Role(2)
    holder = _Member(10, blue)

    class _Bot:
        async def get_member_by_ucid(self, ucid):
            return None
    cog = types.SimpleNamespace(bot=_Bot(), log=log)
    g = {"roles": {"Blue": blue, "Red": red}, "cr": {}, "servers": ["vs1", "vs2"],
         "complete": False, "sides": {"someone": {"Red"}}}
    asyncio.run(apply(cog, g))
    assert blue in holder.roles


def test_over_the_cap_revokes_nobody():
    # 13 Commanders, a roster backing 2: 11 to revoke, past the cap of 10
    # (REVOKE_MIN_PER_TICK). The 12-13 pass revoked 10 of them and then
    # stopped; it must revoke none.
    apply = _apply_roles_fn()
    cmd = _Role(5)
    holders = [_Member(100 + i, cmd) for i in range(13)]
    members = {f"u{100 + i}": holders[i] for i in range(2)}

    class _Bot:
        async def get_member_by_ucid(self, ucid):
            return members.get(ucid)
    cog = types.SimpleNamespace(bot=_Bot(), log=log)
    kind = {"label": "commander", "keys": (("Commander", "commander"),), "fetch": None,
            "endpoint": "/api/admin/commanders", "granted": "commander",
            "revoked": "no longer a commander", "empty_ok": True}
    g = {"roles": {"Commander": cmd}, "cr": {}, "servers": ["vs1", "redstorm"],
         "complete": True, "sides": {u: {"Commander"} for u in members}}
    asyncio.run(apply(cog, g, kind))
    assert all(cmd in m.roles for m in holders)
    # within the cap it still revokes
    g["sides"] = {f"u{100 + i}": {"Commander"} for i in range(12)}
    members.update({f"u{100 + i}": holders[i] for i in range(12)})
    asyncio.run(apply(cog, g, kind))
    assert cmd not in holders[12].roles and all(cmd in m.roles for m in holders[:12])


def _sync_role_kind_fn():
    import ast
    src = (PLUGIN / "cog_coalition.py").read_text(encoding="utf-8")
    fn = next(n for n in ast.walk(ast.parse(src))
              if isinstance(n, ast.AsyncFunctionDef) and n.name == "_sync_role_kind")
    ns = {}
    exec(compile(ast.Module(body=[fn], type_ignores=[]), "cog_coalition.py", "exec"), ns)
    return ns["_sync_role_kind"]


def test_an_unreadable_roster_makes_the_pass_grant_only():
    # Levant's roster timed out, RedStorm's answered: the shared Commander
    # role must not be reconciled against RedStorm's alone.
    sync = _sync_role_kind_fn()
    cmd = _Role(5)
    applied = []
    errors = []
    quiet = types.SimpleNamespace(error=errors.append)

    async def fetch(cog, server, config):
        if server.name == "vs1":
            raise TimeoutError()
        return {"u1": "Commander"}

    async def apply(g, kind):
        applied.append(dict(g))
    servers = {n: types.SimpleNamespace(name=n) for n in ("vs1", "redstorm")}
    cog = types.SimpleNamespace(
        bot=types.SimpleNamespace(servers=servers), log=quiet,
        _bfdb_failed=lambda url, where, ex: isinstance(ex, TimeoutError),
        get_config=lambda s: {"coalition_roles": {"commander": "Commander"}},
        _coalition_roles_cfg=lambda c: c["coalition_roles"],
        _is_range=lambda s: False,
        _coalition_role_pair=lambda s, cr, keys: {"Commander": cmd},
        _warn_once=lambda *a: None,
        _apply_coalition_roles=apply)
    kind = {"label": "commander", "keys": (("Commander", "commander"),), "fetch": fetch,
            "shared": True}
    asyncio.run(sync(cog, kind))
    assert len(applied) == 1 and applied[0]["complete"] is False
    assert applied[0]["sides"] == {"u1": {"Commander"}}  # still granted from what was read
    assert errors == []  # bfdb being down is said once, by _bfdb_failed

    # anything else is still an error, and still grant-only
    async def broken(cog, server, config):
        raise ValueError("bad roster")
    kind["fetch"] = broken
    applied.clear()
    asyncio.run(sync(cog, kind))
    assert len(errors) == 2 and "bad roster" in errors[0]
    assert all(g["complete"] is False for g in applied)

    # every roster read: complete
    async def fine(cog, server, config):
        return {"u1": "Commander"}
    kind["fetch"] = fine
    applied.clear()
    asyncio.run(sync(cog, kind))
    assert applied[0]["complete"] is True


# ---- persistent Discord embeds are edited in place, never re-posted per tick -------

def _upsert_embed_fn():
    """cog_range.py's _upsert_embed on its own (the module itself needs discord
    and DCSServerBot), with stand-in discord exceptions."""
    import ast
    src = (PLUGIN / "cog_range.py").read_text(encoding="utf-8")
    fn = next(n for n in ast.walk(ast.parse(src))
              if isinstance(n, ast.AsyncFunctionDef) and n.name == "_upsert_embed")
    fn.decorator_list = []
    fake = types.SimpleNamespace(
        HTTPException=type("HTTPException", (Exception,), {}),
        Embed=object,
    )
    fake.NotFound = type("NotFound", (fake.HTTPException,), {})
    fake.Forbidden = type("Forbidden", (fake.HTTPException,), {})
    ns = {"discord": fake}
    exec(compile(ast.Module(body=[fn], type_ignores=[]), "cog_range.py", "exec"), ns)
    return ns["_upsert_embed"], fake


class _Chan:
    def __init__(self, edit_error=None):
        self.id = 42
        self.edit_error = edit_error
        self.sent, self.edited = [], []

    def get_partial_message(self, mid):
        chan = self

        class _P:
            async def edit(self, embed):
                if chan.edit_error:
                    raise chan.edit_error
                chan.edited.append((mid, embed))
        return _P()

    async def fetch_message(self, mid):  # must never be needed
        raise AssertionError("fetch_message needs Read Message History")

    async def send(self, embed):
        self.sent.append(embed)
        return types.SimpleNamespace(id=1000 + len(self.sent))


def _cog():
    warned = []
    return types.SimpleNamespace(log=log, save_state=lambda: None,
                                 _warn_once=lambda *a: warned.append(a), warned=warned)


def test_embed_is_edited_in_place_without_read_history():
    upsert, fake = _upsert_embed_fn()
    cog, ids = _cog(), {}
    ch = _Chan()
    asyncio.run(upsert(cog, ids, "vs1", ch, "e1"))          # first tick posts
    asyncio.run(upsert(cog, ids, "vs1", ch, "e2"))          # later ticks edit
    asyncio.run(upsert(cog, ids, "vs1", ch, "e3"))
    assert ch.sent == ["e1"] and [e for _, e in ch.edited] == ["e2", "e3"] and ids == {"vs1": 1001}


def test_permission_or_api_errors_never_post_a_new_embed():
    upsert, fake = _upsert_embed_fn()
    for err in (fake.Forbidden(), fake.HTTPException()):
        cog, ids, ch = _cog(), {"vs1": 7}, _Chan(edit_error=err)
        for _ in range(3):
            asyncio.run(upsert(cog, ids, "vs1", ch, "e"))
        assert ch.sent == [] and ids == {"vs1": 7}


def test_deleted_embed_is_replaced_once_and_legacy_id_rehomed():
    upsert, fake = _upsert_embed_fn()
    cog, ch = _cog(), _Chan(edit_error=fake.NotFound())
    ids = {"vs1": 7}
    asyncio.run(upsert(cog, ids, "vs1", ch, "e"))
    assert ch.sent == ["e"] and ids == {"vs1": 1001}
    ids, ch = {"__legacy__": 9}, _Chan()
    asyncio.run(upsert(cog, ids, "vs2", ch, "e"))
    assert ids == {"vs2": 9} and ch.sent == [] and ch.edited == [(9, "e")]


def _embed_key_fn():
    import ast
    src = (PLUGIN / "cog_range.py").read_text(encoding="utf-8")
    fn = next(n for n in ast.walk(ast.parse(src)) if isinstance(n, ast.FunctionDef) and n.name == "_embed_key")
    ns = {}
    exec(compile(ast.Module(body=[fn], type_ignores=[]), "cog_range.py", "exec"), ns)
    return ns["_embed_key"]


def _server(name, instance="DCS.redstorm"):
    return types.SimpleNamespace(name=name, instance=types.SimpleNamespace(name=instance))


def test_renamed_server_keeps_editing_its_embed():
    """A rename used to leave the old status embed frozen and post a second one."""
    key, upsert = _embed_key_fn(), _upsert_embed_fn()[0]
    cog, ch = _cog(), _Chan()
    old, new = _server("Southern Flank 1985"), _server("[VS] Vector Strike | Cold War 1985 PvP")
    cog.bot = types.SimpleNamespace(servers={old.name: old})
    ids = {"Southern Flank 1985": 7}                         # state written before the fix
    asyncio.run(upsert(cog, ids, key(cog, ids, old), ch, "e1"))
    assert ids == {"DCS.redstorm": 7}                        # re-filed under the instance
    cog.bot.servers = {new.name: new}
    asyncio.run(upsert(cog, ids, key(cog, ids, new), ch, "e2"))
    assert ch.sent == [] and ch.edited == [(7, "e1"), (7, "e2")] and ids == {"DCS.redstorm": 7}
    # the engine-log tail passes a name: resolved through bot.servers
    assert key(cog, {}, new.name) == "DCS.redstorm"


def test_embed_key_falls_back_to_the_name():
    key, cog = _embed_key_fn(), _cog()
    cog.bot = types.SimpleNamespace(servers={})
    assert key(cog, {}, "vs1") == "vs1"                                  # unknown name
    assert key(cog, {}, types.SimpleNamespace(name="vs1")) == "vs1"      # no instance
    assert key(cog, {}, _server("vs1", instance="")) == "vs1"


# ---- campaign packs ------------------------------------------------------------------

CFG_V1 = json.dumps({"netidx_base": "/local/fowl/vs1", "shutdown": 10}).encode()
CFG_V2 = json.dumps({"netidx_base": "/local/fowl/vs1", "shutdown": 12}).encode()
CFG_V3 = json.dumps({"netidx_base": "/local/fowl/vs1", "shutdown": 14}).encode()


def campaign_world(world):
    """vs1 runs ODFv2_CFG + Missions/vs.miz (which DCSServerBot has already
    modified once, so there is a .dcssb/vs.miz.orig); campaign packs are on."""
    world.cfg["autoupdate"]["campaigns"] = True
    world.cfg["autoupdate"]["files"] = []
    s1 = world.servers[0]
    home = Path(s1.instance.home)
    (home / "ODFv2_CFG").write_bytes(CFG_V1)
    (home / "Missions" / ".dcssb").mkdir(parents=True)
    (home / "Missions" / "vs.miz").write_bytes(b"miz-v1+weather")          # rewritten at every start
    (home / "Missions" / ".dcssb" / "vs.miz.orig").write_bytes(b"miz-v1")  # the pristine copy
    upd = au.Updater(world.cog, log, str(world.tmp / "config" / "upd.json"))
    world.cog.updater = upd
    s1.on_prepare = lambda: upd.campaign_prepare(s1)
    return upd, s1, home


def test_campaign_manifest_parsing():
    assert au.campaign_key_of("campaign-vs2.zip") == "vs2"
    assert au.campaign_key_of("CAMPAIGN-DCS.vectorstrike_1.zip") == "dcs.vectorstrike_1"
    assert au.campaign_key_of("campaign-.zip") is None
    assert au.campaign_key_of("campaign-a b.zip") is None
    good = {"sha256": "a" * 64, "key": "vs2", "cfg_name": "RGW2008_CFG",
            "contents": {"RGW2008_CFG": {"sha256": "b" * 64, "role": "cfg"},
                         "rgw.miz": {"sha256": "c" * 64, "role": "miz"}}}
    m = au.parse_manifest({"tag": "t", "files": {"campaign-vs2.zip": good}})
    assert m["files"]["campaign-vs2.zip"]["campaign"]["cfg_name"] == "RGW2008_CFG"
    for bad in ({**good, "cfg_name": "rgw.miz"},                                    # not a _CFG
                {**good, "contents": {"../RGW2008_CFG": {"sha256": "b" * 64}}},     # a path
                {**good, "contents": {"RGW2008_CFG": {"sha256": "nothex"}}},
                {**good, "cfg_name": "OTHER_CFG"}):                                 # cfg not in the pack
        with pytest.raises(ValueError):
            au.parse_manifest({"tag": "t", "files": {"campaign-vs2.zip": bad}})
    # held: on the server, different from the pack AND from what we last wrote
    assert au.campaign_conflicts({"a": "new"}, {"a": "edited"}, {"a": "ours"}) == ["a"]
    assert au.campaign_conflicts({"a": "new"}, {"a": "ours"}, {"a": "ours"}) == []
    assert au.campaign_conflicts({"a": "new"}, {"a": None}, {"a": "ours"}) == []     # gone -> nothing to lose
    assert au.campaign_conflicts({"a": "new"}, {"a": "new"}, {"a": "ours"}) == []    # already there
    assert au.campaign_conflicts({"a": "new"}, {"a": "x"}, {}) == []                 # never seen before


def test_campaign_pack_staged_then_applied_at_start(world):
    upd, s1, home = campaign_world(world)
    upd._observe_campaign_baselines()
    publish(world.rel, "engine-c1-aaaaaa", {}, "2026-09-28T10:00:00Z",
            campaigns={"vs1": {"cfg_name": "ODFv2_CFG", "files": {"ODFv2_CFG": CFG_V2, "vs.miz": b"miz-v2"}},
                       "elsewhere": {"cfg_name": "X_CFG", "files": {"X_CFG": b"{}"}}})
    res = asyncio.run(upd.check())
    assert res["ok"], res
    # only this box's own pack was downloaded
    dl = Path(upd.download_root(), "engine-c1-aaaaaa")
    assert (dl / "campaign-vs1.zip").exists() and not (dl / "campaign-elsewhere.zip").exists()
    c = upd.state["campaigns"]["vs1"]
    assert c["pack"]["status"] == "staged" and c["key"] == "vs1"
    assert (home / "ODFv2_CFG").read_bytes() == CFG_V1              # nothing written before a restart
    assert any("campaign pack → vs1" in n for n in world.cog.notices)
    # when_idle, empty server: one restart, and the pack goes in on the way up
    world.servers[1]._players = 1
    upd._track_idle()
    asyncio.run(upd._apply_phase())
    assert s1.calls == ["shutdown", "startup"]
    assert (home / "ODFv2_CFG").read_bytes() == CFG_V2
    assert (home / "Missions" / "vs.miz").read_bytes() == b"miz-v2"
    assert (home / "Missions" / ".dcssb" / "vs.miz.orig").read_bytes() == b"miz-v2"
    backups = upd._list_campaign_backups(str(home))
    assert len(backups) == 1
    bdoc = json.loads(Path(home, au.CAMPAIGN_BACKUPS, backups[0], "backup.json").read_text())
    saved = {os.path.basename(e["path"]): Path(home, au.CAMPAIGN_BACKUPS, backups[0], e["backup"]).read_bytes()
             for e in bdoc["entries"]}
    assert saved == {"ODFv2_CFG": CFG_V1, "vs.miz": b"miz-v1+weather", "vs.miz.orig": b"miz-v1"}
    assert c["pack"]["status"] == "probation" and c["installed"]["tag"] == "engine-c1-aaaaaa"
    # the engine brings the mission up -> probation passes
    (home / "Logs" / "bfnext.txt").write_text("init_miz: welcome\nstarting timed events\n")
    upd._last_status = {"vs1": "RUNNING", "vs2": "RUNNING"}
    asyncio.run(upd._probation_phase(30))
    assert c["probation"]["loaded_at"]
    c["probation"]["loaded_at"] -= 11 * 60
    asyncio.run(upd._probation_phase(30))
    assert c["probation"] is None and c["pack"] is None and c["last_applied"]["result"] == "passed"
    assert any("passed probation" in n for n in world.cog.notices)
    st = upd.status()["campaigns"]
    row = next(r for r in st["servers"] if r["server"] == "vs1")
    assert st["enabled"] and row["installed"]["tag"] == "engine-c1-aaaaaa" and row["keys"] == ["vs1", "dcs.vs1"]
    # the same release again: nothing to do
    assert asyncio.run(upd.check())["staged"] == []


def test_campaign_hold_on_server_edit_keep_then_ask_again(world):
    upd, s1, home = campaign_world(world)
    upd._observe_campaign_baselines()
    (home / "ODFv2_CFG").write_bytes(CFG_V1.replace(b"10", b"99"))      # edited live on the server
    publish(world.rel, "engine-c2-bbbbbb", {}, "2026-09-28T10:00:00Z",
            campaigns={"vs1": {"cfg_name": "ODFv2_CFG", "files": {"ODFv2_CFG": CFG_V2, "vs.miz": b"miz-v2"}}})
    asyncio.run(upd.check())
    c = upd.state["campaigns"]["vs1"]
    assert c["pack"]["status"] == "held"
    assert "server copy was edited since the last update: ODFv2_CFG" in c["pack"]["reason"]
    assert any("HELD" in n for n in world.cog.notices)
    # a held pack is never written at a start
    assert upd.campaign_prepare(s1) is None
    assert (home / "ODFv2_CFG").read_bytes() == CFG_V1.replace(b"10", b"99")
    # keep: the server's cfg stays, the untouched mission still goes in
    msg = upd.campaign_decide("vs1", "keep", "tester")
    assert "vs.miz" in msg and c["pack"]["status"] == "staged" and c["pack"]["apply_only"] == ["vs.miz"]
    note = upd.campaign_prepare(s1)
    assert note and "vs.miz" in note
    assert (home / "ODFv2_CFG").read_bytes() == CFG_V1.replace(b"10", b"99")
    assert (home / "Missions" / ".dcssb" / "vs.miz.orig").read_bytes() == b"miz-v2"
    assert "engine-c2-bbbbbb" in c["dismissed"]
    c["probation"] = None   # (skip its probation here)
    # the next release still asks about the edited cfg rather than overwriting it
    publish(world.rel, "engine-c3-cccccc", {}, "2026-09-28T11:00:00Z",
            campaigns={"vs1": {"cfg_name": "ODFv2_CFG", "files": {"ODFv2_CFG": CFG_V3, "vs.miz": b"miz-v2"}}})
    asyncio.run(upd.check())
    assert c["pack"]["tag"] == "engine-c3-cccccc" and c["pack"]["status"] == "held"
    # keep with nothing else to write: the pack is simply dismissed
    assert "dismissed" in upd.campaign_decide("vs1", "keep")
    assert c["pack"] is None and "engine-c3-cccccc" in c["dismissed"]
    with pytest.raises(LookupError):
        upd.campaign_decide("vs1", "apply")


def test_campaign_apply_over_edit_via_ops_api(world):
    from fastapi import FastAPI
    from fastapi.testclient import TestClient

    upd, s1, home = campaign_world(world)
    upd._observe_campaign_baselines()
    edited = CFG_V1.replace(b"10", b"77")
    (home / "ODFv2_CFG").write_bytes(edited)
    publish(world.rel, "engine-c4-dddddd", {}, "2026-09-28T10:00:00Z",
            campaigns={"vs1": {"cfg_name": "ODFv2_CFG", "files": {"ODFv2_CFG": CFG_V2, "vs.miz": b"miz-v1"}}})
    asyncio.run(upd.check())
    api = oa.OpsApi(world.cog)
    app = FastAPI()
    api.mount(app)
    c = TestClient(app)
    H = {"X-API-Key": "KEY123"}
    base = "/stats/fowlengine/ops"
    body = c.get(f"{base}/status", headers=H).json()
    row = next(r for r in body["updates"]["campaigns"]["servers"] if r["server"] == "vs1")
    assert row["pack"]["status"] == "held" and row["pack"]["held"] == ["ODFv2_CFG"]
    assert c.post(f"{base}/campaign/apply", headers=H, json={"server": "nope"}).status_code == 404
    assert c.post(f"{base}/campaign/keep", headers=H, json={"server": "vs2"}).status_code == 404
    r = c.post(f"{base}/campaign/apply", headers=H, json={"server": "vs1"})
    assert r.status_code == 200, r.text
    assert upd.state["campaigns"]["vs1"]["pack"]["decision"] == "overwrite"
    note = upd.campaign_prepare(s1)
    assert note and "ODFv2_CFG" in note and "vs.miz" not in note          # the mission was already current
    assert (home / "ODFv2_CFG").read_bytes() == CFG_V2
    bdir = Path(home, au.CAMPAIGN_BACKUPS, upd._list_campaign_backups(str(home))[0])
    assert edited in [p.read_bytes() for p in bdir.iterdir()]            # the server's edit is kept
    api.unregister()


def test_campaign_refused_by_engine_rolls_back_and_is_not_retried(world):
    upd, s1, home = campaign_world(world)
    publish(world.rel, "engine-c5-eeeeee", {}, "2026-09-28T10:00:00Z",
            campaigns={"vs1": {"cfg_name": "ODFv2_CFG", "files": {"ODFv2_CFG": CFG_V2, "vs.miz": b"miz-v2"}}})
    (home / "Logs" / "bfnext.txt").write_text("old run\nstarting timed events\n")   # the previous run's log
    asyncio.run(upd.check())
    assert "written" in upd.campaign_prepare(s1)
    assert (home / "ODFv2_CFG").read_bytes() == CFG_V2
    # bflib rotates its log and refuses the new cfg
    (home / "Logs" / "bfnext.txt").write_text("init_miz\nTHE MISSION CANNOT START: invalid cfg\n")
    upd._last_status = {"vs1": "RUNNING"}
    asyncio.run(upd._probation_phase(30))
    c = upd.state["campaigns"]["vs1"]
    assert "engine-c5-eeeeee" in c["failed"] and c["pack"]["status"] == "failed"
    assert "invalid cfg" in c["last_applied"]["reason"]
    # bounced onto the restored files
    assert s1.calls == ["shutdown", "startup"]
    assert (home / "ODFv2_CFG").read_bytes() == CFG_V1
    assert (home / "Missions" / "vs.miz").read_bytes() == b"miz-v1+weather"
    assert (home / "Missions" / ".dcssb" / "vs.miz.orig").read_bytes() == b"miz-v1"
    assert c["restore"] is None and any("rolled back" in (n or "") for n in s1.prepare_notes)
    assert any("won't be applied here again" in n for n in world.cog.notices)
    # the restored cfg is "ours" again: a later pack is not held over it
    assert c["baseline"]["ODFv2_CFG"] == sha(CFG_V1)
    assert asyncio.run(upd.check())["staged"] == []


def test_campaign_crash_rolls_back_a_new_mission_file(world):
    upd, s1, home = campaign_world(world)
    publish(world.rel, "engine-c6-ffffff", {}, "2026-09-28T10:00:00Z",
            campaigns={"vs1": {"cfg_name": "ODFv2_CFG",
                               "files": {"ODFv2_CFG": CFG_V2, "vs-1.0.1.miz": b"new-mission"}}})
    asyncio.run(upd.check())
    note = upd.campaign_prepare(s1)
    assert "New mission file(s) vs-1.0.1.miz" in note
    assert (home / "Missions" / "vs-1.0.1.miz").read_bytes() == b"new-mission"
    # DCS dies without an orderly shutdown; the server stays down
    upd._last_status = {"vs1": "RUNNING"}
    s1.status = Status.SHUTDOWN
    asyncio.run(upd._probation_phase(30))
    assert s1.calls == ["startup"]
    assert (home / "ODFv2_CFG").read_bytes() == CFG_V1
    assert not (home / "Missions" / "vs-1.0.1.miz").exists()      # what the pack added is gone again


def test_campaign_bad_json_and_foreign_netidx(world):
    upd, s1, home = campaign_world(world)
    publish(world.rel, "engine-c7-111111", {}, "2026-09-28T10:00:00Z",
            campaigns={"vs1": {"cfg_name": "ODFv2_CFG", "files": {"ODFv2_CFG": b'{"netidx_base": ,}'}}})
    asyncio.run(upd.check())
    c = upd.state["campaigns"]["vs1"]
    assert not c.get("pack") and "not valid JSON" in c["last_error"] and c["rejected"] == "engine-c7-111111"
    assert any("refused" in n for n in world.cog.notices)
    # vs2's cfg sent to vs1 (a wrong key in campaigns.json): held, not applied
    other = json.dumps({"netidx_base": "/local/fowl/vs2"}).encode()
    publish(world.rel, "engine-c8-222222", {}, "2026-09-28T11:00:00Z",
            campaigns={"vs1": {"cfg_name": "ODFv2_CFG", "files": {"ODFv2_CFG": other}}})
    asyncio.run(upd.check())
    assert c["pack"]["status"] == "held" and "netidx_base" in c["pack"]["reason"]
    assert (home / "ODFv2_CFG").read_bytes() == CFG_V1


def test_bfbinaries_extension_writes_the_campaign_pack(world, monkeypatch):
    import importlib.util

    class Extension:
        def __init__(self, server, config):
            self.server, self.config = server, config
            self.name = "BFBinaries"
            self.log = log
            self.version = "1"

    core.Extension = Extension
    core.Server = object
    te = types.ModuleType("typing_extensions")
    te.override = lambda f: f
    monkeypatch.setitem(sys.modules, "typing_extensions", te)
    spec = importlib.util.spec_from_file_location("bfb_ext2", EXT)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)

    upd, s1, home = campaign_world(world)
    publish(world.rel, "engine-c9-333333", {}, "2026-09-28T10:00:00Z",
            campaigns={"vs1": {"cfg_name": "ODFv2_CFG", "files": {"ODFv2_CFG": CFG_V2}}})
    asyncio.run(upd.check())
    b = s1.instance.locals["extensions"]["BFBinaries"]
    ext = mod.BFBinaries(s1, dict(b))
    monkeypatch.setattr(ext, "_fowlengine_cog", lambda: world.cog)
    assert asyncio.run(ext.prepare()) is True
    assert (home / "ODFv2_CFG").read_bytes() == CFG_V2
    assert any("campaign pack engine-c9-333333 written" in n for n in world.cog.notices)


# ---- plugin stamps: the Manager's sync and a bot_plugin release never downgrade ------


def test_plugin_stamp_order():
    old = {"git": "aaaa", "commit_time": "2026-09-20T10:00:00Z", "source": "manager-bundle"}
    new = {"git": "bbbb", "commit_time": "2026-09-27T10:00:00Z", "source": "engine-release"}
    assert au.plugin_stamp_older(old, new)                     # would downgrade -> reason
    assert au.plugin_stamp_older(new, old) is None
    assert au.plugin_stamp_older(old, None) is None            # unstamped install = older than anything
    assert au.plugin_stamp_older({**old, "git": "bbbb-dirty"}, new) is None   # same commit
    assert au.plugin_stamp_older({"git": "cccc"}, new) is None  # can't tell -> the old behaviour
    # built is the fallback when a stamp has no commit time
    assert au.plugin_stamp_older({"git": "x", "built": "2026-09-01T00:00:00Z"},
                                 {"git": "y", "built": "2026-09-02T00:00:00Z"})


def test_bot_plugin_release_skips_older_and_stamps(tmp_path, world):
    import zipfile

    bot = tmp_path / "bot"
    plugin = bot / "plugins" / "fowlengine"
    plugin.mkdir(parents=True)
    (plugin / "commands.py").write_text("# installed by the Manager")
    (plugin / au.PLUGIN_STAMP).write_text(json.dumps(
        {"git": "newer1", "commit_time": "2026-09-27T12:00:00Z", "source": "manager-bundle"}))
    rel = tmp_path / "dl"
    rel.mkdir()

    def make_zip(stamp):
        with zipfile.ZipFile(rel / au.BOT_PLUGIN_ZIP, "w") as z:
            z.writestr("plugins/fowlengine/commands.py", "# from the release")
            if stamp:
                z.writestr(f"plugins/fowlengine/{au.PLUGIN_STAMP}", json.dumps(stamp))

    upd = au.Updater(world.cog, log, str(world.tmp / "config" / "upd.json"))
    make_zip({"git": "older1", "commit_time": "2026-09-20T12:00:00Z"})
    note = upd._apply_bot_plugin({"tag": "engine-p1", "dir": str(rel)}, plugin_dir=str(plugin))
    assert "skipped" in note and "newer" in note
    assert (plugin / "commands.py").read_text() == "# installed by the Manager"
    # a zip without a stamp is judged by its release's commit time
    make_zip(None)
    note = upd._apply_bot_plugin({"tag": "engine-p2", "dir": str(rel), "git": "newest",
                                  "commit_time": "2026-09-28T09:00:00Z"}, plugin_dir=str(plugin))
    assert "active after" in note
    assert (plugin / "commands.py").read_text() == "# from the release"
    stamp = json.loads((plugin / au.PLUGIN_STAMP).read_text())
    assert stamp["source"] == "engine-release" and stamp["tag"] == "engine-p2" and stamp["git"] == "newest"

# ---- war diary pictures: bfdb flags from the YAML, key never on argv ---------------


def test_news_image_flags_and_key_stay_off_argv(world):
    pm = world.cog.procman
    assert not any(a.startswith("--news-image") for a in pm._build_args("pw", False))
    world.cfg["bfdb"].update({
        "news_image_url": "https://api.openai.com/v1/images/generations",
        "news_image_key": "sk-img",
        "news_image_model": "gpt-image-1",
        "news_image_quality": "medium",
        "news_image_daily_per_instance": 2,
        "news_image_daily_global": "5",
    })
    pm.reload_config(world.cfg)
    args = pm._build_args("pw", False)
    assert "sk-img" not in " ".join(args)
    flag = lambda f: args[args.index(f) + 1]  # noqa: E731
    assert flag("--news-image-url") == "https://api.openai.com/v1/images/generations"
    assert flag("--news-image-quality") == "medium"
    assert (flag("--news-image-daily-per-instance"), flag("--news-image-daily-global")) == ("2", "5")
    assert "--news-image-size" not in args          # unset -> bfdb's default
    assert pm._bfdb_env()["BFDB_NEWS_IMAGE_KEY"] == "sk-img"
    assert oa.is_secret_key("news_image_key") and oa.is_protected_key("news_image_url")


def test_snapshot_flags_from_the_yaml_and_keys_stay_off_argv(world, monkeypatch):
    for var in ("BFDB_SNAPSHOT_ACCESS_KEY_ID", "BFDB_SNAPSHOT_SECRET_ACCESS_KEY"):
        monkeypatch.delenv(var, raising=False)
    pm = world.cog.procman
    # Nothing set: no flag, no variable -- bfdb's publisher stays off.
    assert not any(a.startswith("--snapshot") for a in pm._build_args("pw", False))
    env = pm._bfdb_env()
    assert "BFDB_SNAPSHOT_ACCESS_KEY_ID" not in env and "BFDB_SNAPSHOT_SECRET_ACCESS_KEY" not in env
    world.cfg["bfdb"].update({
        "snapshot_endpoint": "https://acc.r2.cloudflarestorage.com",
        "snapshot_bucket": "vs-snapshot",
        "snapshot_public_url": "https://snapshot.vectorstrike.org",
        "snapshot_interval": 90,
        "snapshot_prefix": "prod/",
        "snapshot_access_key_id": "AKID-not-real",
        "snapshot_secret_access_key": "secret-not-real",
    })
    pm.reload_config(world.cfg)
    for instances_file in (None, "instances.json"):   # process-wide, so both shapes
        args = pm._build_args("pw", False, instances_file)
        flag = lambda f: args[args.index(f) + 1]  # noqa: E731
        assert (flag("--snapshot-endpoint"), flag("--snapshot-bucket"), flag("--snapshot-public-url"),
                flag("--snapshot-interval"), flag("--snapshot-prefix")) == \
            ("https://acc.r2.cloudflarestorage.com", "vs-snapshot", "https://snapshot.vectorstrike.org",
             "90", "prod/")
        assert "--snapshot-region" not in args        # unset -> bfdb's default (auto)
        line = " ".join(args)
        assert "AKID-not-real" not in line and "secret-not-real" not in line
        assert "--snapshot-access-key-id-file" not in args
    env = pm._bfdb_env()
    assert env["BFDB_SNAPSHOT_ACCESS_KEY_ID"] == "AKID-not-real"
    assert env["BFDB_SNAPSHOT_SECRET_ACCESS_KEY"] == "secret-not-real"
    # The dashboard masks both keys and cannot re-point them at another server.
    assert oa.is_secret_key("snapshot_access_key_id") and oa.is_secret_key("snapshot_secret_access_key")
    assert oa.is_protected_key("snapshot_endpoint") and oa.is_protected_key("snapshot_public_url")
    new = {"bfdb": {"snapshot_endpoint": "https://evil.example", "snapshot_secret_access_key": oa.SECRET_MASK}}
    old = {"bfdb": {"snapshot_endpoint": "https://acc.r2.cloudflarestorage.com",
                    "snapshot_secret_access_key": "secret-not-real"}}
    with pytest.raises(ValueError):
        oa.unmask_secrets(new, old)


def test_free_image_providers_reach_bfdb_and_the_token_stays_off_argv(world):
    pm = world.cog.procman
    # Pollinations with an account key: two keys.
    world.cfg["bfdb"].update({"news_image_provider": "pollinations", "news_image_key": "sk_test_not_real"})
    pm.reload_config(world.cfg)
    args = pm._build_args("pw", False)
    assert args[args.index("--news-image-provider") + 1] == "pollinations"
    assert "sk_test_not_real" not in " ".join(args)
    assert pm._bfdb_env()["BFDB_NEWS_IMAGE_KEY"] == "sk_test_not_real"
    # Cloudflare, with the anonymous fallback and tuning.
    world.cfg["bfdb"].update({"news_image_provider": "cloudflare", "news_image_cf_account_id": "acc123",
                              "news_image_key": "cf-token", "news_image_steps": 8,
                              "news_image_fallback": "pollinations", "news_image_min_interval": "5"})
    pm.reload_config(world.cfg)
    args = pm._build_args("pw", False)
    flag = lambda f: args[args.index(f) + 1]  # noqa: E731
    assert (flag("--news-image-provider"), flag("--news-image-cf-account-id"), flag("--news-image-steps"),
            flag("--news-image-fallback"), flag("--news-image-min-interval")) == \
        ("cloudflare", "acc123", "8", "pollinations", "5")
    assert "cf-token" not in " ".join(args) and pm._bfdb_env()["BFDB_NEWS_IMAGE_KEY"] == "cf-token"
    # The dashboard's config editor cannot re-point the saved token.
    for k in ("news_image_provider", "news_image_fallback", "news_image_cf_account_id"):
        assert oa.is_protected_key(k), k
    new = {"bfdb": {"news_image_provider": "pollinations", "news_image_key": oa.SECRET_MASK}}
    old = {"bfdb": {"news_image_provider": "cloudflare", "news_image_key": "cf-token"}}
    with pytest.raises(ValueError):
        oa.unmask_secrets(new, old)


def test_flags_an_older_bfdb_does_not_know_are_dropped_not_fatal():
    # A plugin newer than bfdb.exe used to pass flags the old exe rejects, and
    # bfdb refused to start (Sept 29, --news-image-provider).
    args = ["--db", "x", "--news-image-provider", "pollinations", "--listen-address", "a",
            "--news-image-model", "flux", "--cors-origin", "o"]
    kept, dropped = pmmod.drop_unsupported_flags(
        args, {"--db", "--listen-address", "--cors-origin"})
    assert kept == ["--db", "x", "--listen-address", "a", "--cors-origin", "o"]
    assert dropped == ["--news-image-provider", "--news-image-model"]
    # --help unreadable: pass everything, as before
    assert pmmod.drop_unsupported_flags(args, None) == (args, [])


def test_bot_zip_carries_community_plugin_code_but_never_their_yaml():
    """fowlengine-bot.zip may update the community plugins' code (they share
    fowlengine's icons), but their yaml is the operator's settings."""
    ok = au.bot_zip_member_allowed
    assert ok("plugins/fowlengine/commands.py")
    assert ok("plugins/fowlengine/fowlengine.sample.yaml")
    assert ok("extensions/bfbinaries/extension.py")
    for p in au.COMMUNITY_PLUGINS:
        assert ok(f"plugins/{p}/commands.py"), p
        assert not ok(f"plugins/{p}/{p}.yaml"), p
    assert ok("plugins/rules/sql/tables.sql")
    assert not ok("plugins/faq/FAQ.YML")
    assert not ok("plugins/userstats/commands.py")
    assert not ok("plugins/faq")
    assert not ok("config/plugins/faq.yaml")
    # the list matches what is actually in the repo
    here = Path(__file__).resolve().parent.parent / "plugins"
    for p in au.COMMUNITY_PLUGINS:
        assert (here / p / "commands.py").is_file(), p


# ---- a range-only box: netidx from the release, no hand-made config ---------------

def _bare_pm(tmp_path, **bfdb):
    cfg = {"bfdb": {"manage": True, "home": str(tmp_path), "exe": str(tmp_path / "bfdb.exe"), **bfdb}}
    notes = []

    async def notify(msg):
        notes.append(msg)
    pm = pmmod.Procman(log, cfg, notify)
    return pm, notes


def test_netidx_exe_from_home_then_path(tmp_path):
    pm, _ = _bare_pm(tmp_path)
    # nothing installed: PATH, as on a box set up with cargo install
    assert pm._netidx_cmd() == "netidx"
    assert pm.netidx_install_path == str(tmp_path / "netidx.exe")
    (tmp_path / "netidx.exe").write_bytes(b"x")
    assert pm._netidx_cmd() == str(tmp_path / "netidx.exe")
    pm2, _ = _bare_pm(tmp_path, netidx_exe=str(tmp_path / "bin" / "netidx.exe"))
    assert pm2._netidx_cmd() == str(tmp_path / "bin" / "netidx.exe")


def test_resolver_config_written_once_and_port_read(tmp_path):
    pm, _ = _bare_pm(tmp_path)
    path = pm._resolver_config()
    assert path == str(tmp_path / "netidx-resolver.json")
    cfg = json.loads(Path(path).read_text())
    assert cfg["member_servers"][0]["addr"] == "127.0.0.1:4564"
    assert pm._resolver_port_of(path) == 4564
    cfg["member_servers"][0]["addr"] = "127.0.0.1:4570"
    Path(path).write_text(json.dumps(cfg))
    assert pm._resolver_config() == path  # an existing one is left as it is
    assert pm._resolver_port_of(path) == 4570
    assert pm._resolver_port_of(None) == 4564
    explicit = tmp_path / "mine.json"
    pm2, _ = _bare_pm(tmp_path, netidx_resolver_config=str(explicit))
    assert pm2._resolver_config() == str(explicit)


def test_client_config_only_when_none_exists(tmp_path, monkeypatch):
    appdata = tmp_path / "appdata"
    monkeypatch.setenv("APPDATA", str(appdata))
    monkeypatch.setenv("USERPROFILE", str(tmp_path / "profile"))
    monkeypatch.setenv("HOME", str(tmp_path / "profile"))
    monkeypatch.delenv("NETIDX_CFG", raising=False)
    monkeypatch.setattr(pmmod.os.path, "exists",
                        lambda p, _real=os.path.exists: False if p == r"C:\netidx\client.json" else _real(p))
    pm, _ = _bare_pm(tmp_path)
    pm._resolver_port = 4570
    pm._ensure_client_config()
    client = json.loads((appdata / "netidx" / "client.json").read_text())
    assert client["addrs"] == [["127.0.0.1:4570", "Anonymous"]]
    (appdata / "netidx" / "client.json").write_text("{}")
    pm._ensure_client_config()
    assert (appdata / "netidx" / "client.json").read_text() == "{}"  # never overwritten


# ---- netidx TLS: opt-in, off means exactly today's files and flags ----------

_TLS = {"dir": "C:/fowl/tls", "resolver": "resolver.campaign.fowl", "identity": "bfdb.fowl",
        "grant": ["engine.campaign.fowl"]}

_RANGE_INST = {"id": "range", "kind": "range", "netidx_base": "/local/fowl/range",
               "stats_jsonl": "C:/r/Logs/stats.jsonl", "netidx_resolver": "192.168.1.60:4564"}


def test_netidx_tls_off_changes_nothing(tmp_path):
    pm, _ = _bare_pm(tmp_path, instances=[dict(_RANGE_INST, netidx_tls_resolver="resolver.range.fowl")])
    assert pm.netidx_tls() is None
    assert "--netidx-tls" not in pm._build_args("pw", False)
    path = pm._resolver_config()
    assert path == str(tmp_path / "netidx-resolver.json")
    member = json.loads(Path(path).read_text())["member_servers"][0]
    assert member["auth"] == "Anonymous"
    entry = json.loads(Path(pm._render_instances()).read_text())["instances"][0]
    # a netidx_tls_resolver without the bfdb block is ignored (and said)
    assert "netidx_tls" not in entry
    assert entry["netidx_config"] == str(tmp_path / "netidx.range.json")
    client = json.loads((tmp_path / "netidx.range.json").read_text())
    assert client["addrs"] == [["192.168.1.60:4564", "Anonymous"]]
    assert not (tmp_path / "netidx-resolver.tls.json").exists()
    assert not (tmp_path / "netidx-tls.bfdb.json").exists()


def test_netidx_tls_on_writes_resolver_bfdb_and_instance_blocks(tmp_path):
    pm, _ = _bare_pm(tmp_path, netidx_tls=dict(_TLS),
                     instances=[dict(_RANGE_INST, netidx_tls_resolver="resolver.range.fowl"),
                                {"id": "vs1", "netidx_base": "/local/fowl/vs1"}])
    tls = pm.netidx_tls()
    assert tls["trusted"] == os.path.join("C:/fowl/tls", "ca.pem")
    # the resolver: a TLS config beside the Anonymous one, which is not made
    path = pm._resolver_config()
    assert path == str(tmp_path / "netidx-resolver.tls.json")
    rcfg = json.loads(Path(path).read_text())
    auth = rcfg["member_servers"][0]["auth"]["Tls"]
    assert auth["name"] == "resolver.campaign.fowl"
    assert auth["certificate"] == os.path.join("C:/fowl/tls", "resolver.campaign.fowl.crt")
    assert auth["private_key"] == os.path.join("C:/fowl/tls", "resolver.campaign.fowl.key")
    assert rcfg["member_servers"][0]["addr"] == "127.0.0.1:4564"
    assert rcfg["perms"] == {"/": {"bfdb.fowl": "swlpd", "engine.campaign.fowl": "swlpd"}}
    assert pm._resolver_port_of(path) == 4564
    assert not (tmp_path / "netidx-resolver.json").exists()
    # bfdb: --netidx-tls for the shared resolver
    args = pm._build_args("pw", False)
    f = args[args.index("--netidx-tls") + 1]
    block = json.loads(Path(f).read_text())
    assert block == {"trusted": os.path.join("C:/fowl/tls", "ca.pem"),
                     "certificate": os.path.join("C:/fowl/tls", "bfdb.fowl.crt"),
                     "private_key": os.path.join("C:/fowl/tls", "bfdb.fowl.key"),
                     "resolver_name": "resolver.campaign.fowl"}
    # the range PC's resolver: the same identity, that resolver's name
    entries = json.loads(Path(pm._render_instances()).read_text())["instances"]
    assert entries[0]["netidx_tls"] == dict(block, resolver_name="resolver.range.fowl")
    assert "netidx_tls" not in entries[1]  # on the shared resolver: --netidx-tls covers it


def test_netidx_tls_explicit_perms_and_own_resolver_config(tmp_path):
    perms = {"/local/fowl": {"engine.campaign.fowl": "pd", "bfdb.fowl": "swl"}}
    pm, _ = _bare_pm(tmp_path, netidx_tls=dict(_TLS, perms=perms, domain="campaign.fowl"))
    rcfg = json.loads(Path(pm._resolver_config()).read_text())
    assert rcfg["perms"] == perms
    args = pm._build_args("pw", False)
    assert json.loads(Path(args[args.index("--netidx-tls") + 1]).read_text())["domain"] == "campaign.fowl"
    # an operator's own resolver config is never rewritten, TLS or not
    mine = tmp_path / "mine.json"
    pm2, _ = _bare_pm(tmp_path, netidx_tls=dict(_TLS), netidx_resolver_config=str(mine))
    assert pm2._resolver_config() == str(mine)


def test_netidx_tls_range_first_keeps_the_shared_resolver_anonymous(tmp_path):
    """No `resolver`: only the range PC's resolver is TLS."""
    pm, _ = _bare_pm(tmp_path, netidx_tls={"dir": "C:/fowl/tls", "identity": "bfdb.fowl"},
                     instances=[dict(_RANGE_INST, netidx_tls_resolver="resolver.range.fowl")])
    assert "--netidx-tls" not in pm._build_args("pw", False)
    path = pm._resolver_config()
    assert path == str(tmp_path / "netidx-resolver.json")
    assert json.loads(Path(path).read_text())["member_servers"][0]["auth"] == "Anonymous"
    entry = json.loads(Path(pm._render_instances()).read_text())["instances"][0]
    assert entry["netidx_tls"]["resolver_name"] == "resolver.range.fowl"
    assert entry["netidx_tls"]["certificate"] == os.path.join("C:/fowl/tls", "bfdb.fowl.crt")
    # a resolver name outside an explicit domain is refused for that instance
    pm2, _ = _bare_pm(tmp_path, netidx_tls={"dir": "C:/fowl/tls", "identity": "bfdb.fowl", "domain": "campaign.fowl"},
                      instances=[dict(_RANGE_INST, netidx_tls_resolver="resolver.range.fowl")])
    entry = json.loads(Path(pm2._render_instances()).read_text())["instances"][0]
    assert "netidx_tls" not in entry


@pytest.mark.parametrize("bad", [
    "yes",
    {"dir": "C:/fowl/tls", "resolver": "resolver.campaign.fowl"},          # no identity
    {"resolver": "resolver.campaign.fowl", "identity": "bfdb.fowl"},        # no dir
    dict(_TLS, domain="example.com"),                                       # resolver not under it
])
def test_netidx_tls_unusable_block_stays_anonymous(tmp_path, bad):
    pm, _ = _bare_pm(tmp_path, netidx_tls=bad)
    assert pm.netidx_tls() is None
    assert "--netidx-tls" not in pm._build_args("pw", False)
    assert pm._resolver_config() == str(tmp_path / "netidx-resolver.json")


def test_missing_bfdb_exe_is_said_once(tmp_path):
    pm, notes = _bare_pm(tmp_path, health_failures=1, restart_cooldown=0)

    async def unhealthy():
        return False
    pm.health_ok = unhealthy
    restarted = []

    async def fake_restart(pw):
        restarted.append(pw)
    pm.restart = fake_restart

    async def go():
        for _ in range(3):
            await pm.supervise_tick("pw")
    asyncio.run(go())
    assert not restarted
    assert len(notes) == 1 and "not installed" in notes[0]


def test_bfdb_restart_keeps_an_owned_resolver(tmp_path):
    pm, _ = _bare_pm(tmp_path, own_resolver=True)
    stopped = []

    async def fake_stop_bfdb():
        stopped.append("bfdb")

    async def fake_term(proc, label):
        stopped.append(label)
    pm._stop_bfdb = fake_stop_bfdb
    pm._terminate = fake_term
    asyncio.run(pm._stop_unlocked())
    assert stopped == ["bfdb"]
    asyncio.run(pm.stop())
    assert stopped == ["bfdb", "bfdb", "netidx resolver"]


def test_public_api_and_range_site_flags(tmp_path):
    cfg = {"range_site_url": "https://range.example.org",
           "bfdb": {"manage": True, "home": str(tmp_path), "public_api_url": "https://range-api.example.org"}}

    async def notify(msg):
        pass
    pm = pmmod.Procman(log, cfg, notify)
    args = pm._build_args("pw", False, instances_file=str(tmp_path / "instances.json"))
    assert args[args.index("--public-api-url") + 1] == "https://range-api.example.org"
    assert args[args.index("--range-site-url") + 1] == "https://range.example.org"


def test_netidx_exe_is_opt_in():
    assert "netidx.exe" in au.ENGINE_FILES
    assert "netidx.exe" not in au.UpdateConfig().files
    c = au.UpdateConfig.from_dicts({"files": ["bfrange.dll", "bfdb.exe", "netidx.exe"]})
    assert c.files == ("bfrange.dll", "bfdb.exe", "netidx.exe")


def test_unquoted_discord_ids_still_launch(tmp_path):
    # `discord_client_id: 1561...` unquoted is an int in YAML: it must still
    # make a command line (and a redacted log line) instead of crashing start
    cfg = {"bfdb": {"manage": True, "home": str(tmp_path), "discord_client_id": 1561347344409034872,
                    "discord_client_secret": "s", "discord_guild_id": 1450815563524866144,
                    "dcsserverbot_url": "http://127.0.0.1:9876/stats", "dcsserverbot_api_key": "k"}}

    async def notify(msg):
        pass
    pm = pmmod.Procman(log, cfg, notify)
    args = pm._build_args("pw", False, instances_file=str(tmp_path / "instances.json"))
    assert all(isinstance(a, str) for a in args)
    assert args[args.index("--discord-client-id") + 1] == "1561347344409034872"
    line = pm._redact(args)
    assert "--discord-client-secret ***" in line and "--admin-password ***" in line


def test_range_embed_links_become_buttons():
    from fe import rangefeed as rf
    d = rf.normalize_embed({
        "title": "Field landing",
        "links": [
            {"label": "Debrief", "url": "https://range.vectorstrike.org/result/a%201"},
            {"label": "3D replay", "url": "https://range.vectorstrike.org/result/a%201?view=3d"},
            {"label": "dup", "url": "https://range.vectorstrike.org/result/a%201"},
            {"label": "bad scheme", "url": "javascript:alert(1)"},
            {"label": "", "url": "https://x.example/"},
            "not a link",
            {"label": "x" * 200, "url": "https://x.example/long"},
        ] + [{"label": f"n{i}", "url": f"https://x.example/{i}"} for i in range(9)],
    })
    links = d["links"]
    assert [l["label"] for l in links][:2] == ["Debrief", "3D replay"]
    assert len(links) == 5
    assert all(l["url"].startswith("https://") for l in links)
    assert len({l["url"] for l in links}) == len(links)
    assert all(len(l["label"]) <= 80 for l in links)
    assert rf.normalize_embed({"title": "t"})["links"] == []


# ---- procman: the range's military ATC ------------------------------------------

def test_range_atc_block_renders_for_a_range_instance_without_gci():
    shared = {"enabled": True, "piper_exe": "piper.exe", "range_atc": {"enabled": True, "poll_ms": 500}}
    inst = {
        "id": "range",
        "kind": "range",
        "gci": {
            "srs_port": 5005,
            "blue_eam_password": "pw",
            "range_atc": {
                "handoff_out": {"name": "Overlord", "mhz": 251.5},
                "voices": {"tower": {"piper_model": "a.onnx", "speaker": 7, "speed": 1.1}},
                "llm": {"model": "claude-haiku-5-5", "timeout_ms": 3000, "key": "never-written"},
            },
        },
    }
    merged = pmmod.effective_instance_gci(shared, inst)
    # GCI stays off on a range; the ATC block is merged key by key
    assert merged["enabled"] is False
    assert pmmod.range_atc_on(merged)
    out = pmmod._map_gci(merged)
    assert out["srsPort"] == 5005
    assert out["rangeAtc"] == {
        "enabled": True,
        "pollMs": 500,
        "handoffOut": {"name": "Overlord", "mhz": 251.5},
        "llm": {"model": "claude-haiku-5-5", "timeoutMs": 3000},
        "voices": {"tower": {"piperModel": "a.onnx", "speaker": 7, "speed": 1.1}},
    }
    # the API key only ever travels in the environment
    assert "never-written" not in json.dumps(out)


def test_campaign_atc_block_renders():
    shared = {"enabled": True, "campaign_atc": {"enabled": True, "sides": ["blue"]}}
    inst = {
        "id": "levant",
        "gci": {
            "campaign_atc": {
                "freq_plan": {"base_mhz": 310.0, "field_step_mhz": 1.0},
                "control": {"blue_callsign": "Darkstar", "blue_freqs": [{"mhz": 289.5}]},
                "fields": {"Incirlik": {"positions": {"tower": [{"mhz": 360.1}]}}},
                "data_dir": "",
                "llm": {"model": "claude-haiku-5-5", "key": "never-written"},
            },
        },
    }
    merged = pmmod.effective_instance_gci(shared, inst)
    out = pmmod._map_gci(merged)
    assert out["campaignAtc"] == {
        "enabled": True,
        "sides": ["blue"],
        "freqPlan": {"baseMhz": 310.0, "fieldStepMhz": 1.0},
        "control": {"blueCallsign": "Darkstar", "blueFreqs": [{"mhz": 289.5}]},
        "fields": {"Incirlik": {"positions": {"tower": [{"mhz": 360.1}]}}},
        "llm": {"model": "claude-haiku-5-5"},
    }
    assert "never-written" not in json.dumps(out)


def test_range_atc_off_when_disabled():
    assert not pmmod.range_atc_on({"range_atc": {"enabled": False}})
    assert not pmmod.range_atc_on({})


# ---- remote control from Fowl Engine Manager: live logs, DCS control, backups ------


def test_follow_file_offsets_rotation_and_truncation(tmp_path):
    p = tmp_path / "bfnext.txt"
    p.write_bytes(b"".join(f"line {i}\n".encode() for i in range(10)))
    # first call: the tail, and where to carry on from
    r = oa.follow_file(str(p), None, tail=3)
    assert r["lines"] == ["line 7", "line 8", "line 9"] and r["offset"] == p.stat().st_size
    assert r["reason"] == "start" and not r["reset"]
    off, ident = r["offset"], r["ident"]
    # nothing new
    r = oa.follow_file(str(p), off, ident)
    assert r["lines"] == [] and r["offset"] == off and not r["more"]
    # a half-written line waits for its newline
    with open(p, "ab") as fh:
        fh.write(b"line 10\nhalf")
    r = oa.follow_file(str(p), off, ident)
    assert r["lines"] == ["line 10"]
    off = r["offset"]
    assert oa.follow_file(str(p), off, ident)["lines"] == []
    with open(p, "ab") as fh:
        fh.write(b" done\r\n")
    r = oa.follow_file(str(p), off, ident)
    assert r["lines"] == ["half done"]
    off = r["offset"]
    # truncated in place (the same file, now shorter than the offset): the tail again
    with open(p, "r+b") as fh:
        fh.truncate(0)
        fh.write(b"fresh 1\nfresh 2\n")
    assert oa.file_ident(p.stat()) == ident
    r = oa.follow_file(str(p), off, ident, tail=5)
    assert r["reset"] and r["reason"] == "truncated" and r["lines"] == ["fresh 1", "fresh 2"]
    # rotated: renamed aside and a new file started -> the new one from its start
    off, ident = r["offset"], r["ident"]
    os.replace(p, tmp_path / "bfnext-old.txt")
    p.write_bytes(b"new start\n")
    assert oa.file_ident(p.stat()) != ident
    r = oa.follow_file(str(p), off, ident)
    assert r["reset"] and r["reason"] == "rotated" and r["lines"] == ["new start"]
    # far behind: jump to the tail and say how much was left out
    big = tmp_path / "dcs.log"
    big.write_bytes(b"x" * 99 + b"\n" + b"".join(f"row {i}\n".encode() for i in range(3000)))
    bid = oa.file_ident(big.stat())
    r = oa.follow_file(str(big), 10, bid, max_bytes=1024, tail=2)
    assert r["reason"] == "skipped" and r["skipped"] > 0 and r["lines"] == ["row 2998", "row 2999"]
    # capped by max_bytes: `more` says ask again now; the pieces join up exactly
    r = oa.follow_file(str(big), 0, bid, max_bytes=8192)
    got, off2 = list(r["lines"]), r["offset"]
    assert r["more"]
    for _ in range(100):
        r = oa.follow_file(str(big), off2, bid, max_bytes=8192)
        got += r["lines"]
        off2 = r["offset"]
        if not r["more"]:
            break
    assert got[0] == "x" * 99 and got[-1] == "row 2999" and len(got) == 3001
    # gone: missing, and a reset for a caller that had an offset
    r = oa.follow_file(str(tmp_path / "nope.log"), 5)
    assert r["missing"] and r["reset"]


def _ops_client(world):
    from fastapi import FastAPI
    from fastapi.testclient import TestClient

    api = oa.OpsApi(world.cog)
    app = FastAPI()
    api.mount(app)
    return api, TestClient(app)


BASE = "/stats/fowlengine/ops"
H = {"X-API-Key": "KEY123"}


def test_logs_list_and_follow_over_http(world):
    world.cog.locals = {"DEFAULT": {**world.cfg, "admin_password": "s3cretpw"}}
    log_dir = Path(world.servers[0].instance.home, "Logs")
    (log_dir / "bfnext.txt").write_text("12:00:00 [INFO] up\n12:00:01 [ERROR] login s3cretpw failed\n")
    (log_dir / "dcs.log").write_text("2026-10-25 12:00:00.000 INFO    APP: started\n")
    api, c = _ops_client(world)
    cat = c.get(f"{BASE}/logs/list", headers=H).json()["logs"]
    ids = {e["id"] for e in cat}
    assert {"bot", "bfdb", "engine:vs1", "dcs:vs1", "engine:vs2", "dcs:vs2"} <= ids
    eng = next(e for e in cat if e["id"] == "engine:vs1")
    assert eng["exists"] and eng["server"] == "vs1" and eng["path"].endswith("bfnext.txt")
    assert not next(e for e in cat if e["id"] == "dcs:vs2")["exists"]

    r = c.get(f"{BASE}/logs/follow", headers=H, params={"which": "engine:vs1"}).json()
    assert r["lines"] == ["12:00:00 [INFO] up", "12:00:01 [ERROR] login *** failed"]  # redacted
    off, ident = r["offset"], r["ident"]
    with open(log_dir / "bfnext.txt", "a") as fh:
        fh.write("12:00:02 [WARN] slow\n")
    r = c.get(f"{BASE}/logs/follow", headers=H,
              params={"which": "engine:vs1", "offset": off, "ident": ident}).json()
    assert r["lines"] == ["12:00:02 [WARN] slow"] and r["offset"] > off
    # the old tail route takes the new ids too
    t = c.get(f"{BASE}/logs", headers=H, params={"which": "dcs:vs1", "lines": 5}).json()
    assert t["lines"] == ["2026-10-25 12:00:00.000 INFO    APP: started"]
    # ids only: no path from the caller, nothing outside the catalog
    assert c.get(f"{BASE}/logs/follow", headers=H, params={"which": "C:/Windows/win.ini"}).status_code == 400
    assert c.get(f"{BASE}/logs/follow", headers=H, params={"which": "engine:../../x"}).status_code == 400
    assert c.get(f"{BASE}/logs/follow", params={"which": "bot"}).status_code == 403


def test_dcs_control_endpoints(world):
    import time as _t
    from fastapi import FastAPI
    from fastapi.testclient import TestClient

    world.cog.updater = au.Updater(world.cog, log, str(world.tmp / "config" / "upd.json"))
    api = oa.OpsApi(world.cog)
    app = FastAPI()
    api.mount(app)
    vs1, vs2 = world.servers

    def row_of(c, name):
        return next(s for s in c.get(f"{BASE}/dcs", headers=H).json()["servers"] if s["name"] == name)

    def wait_done(c, name):
        for _ in range(200):
            row = row_of(c, name)
            if row["last_action"] and row["last_action"]["state"] != "running":
                return row
            _t.sleep(0.02)
        raise AssertionError("action never finished")

    with TestClient(app) as c:
        lst = c.get(f"{BASE}/dcs", headers=H).json()
        assert lst["actions"] == ["start", "stop", "restart", "mission_restart"]
        row = next(s for s in lst["servers"] if s["name"] == "vs1")
        assert row["status"] == "RUNNING"
        assert row["can"] == {"start": False, "stop": True, "restart": True, "mission_restart": True}
        assert row["blocked"] is None and row["last_action"] is None

        # already running: refused, with why
        r = c.post(f"{BASE}/dcs/start", headers=H, json={"server": "vs1"})
        assert r.status_code == 409 and "already running" in r.json()["error"]
        # unknown server / no server
        r = c.post(f"{BASE}/dcs/stop", headers=H, json={"server": "nope"})
        assert r.status_code == 404 and "vs1" in r.json()["error"]
        assert c.post(f"{BASE}/dcs/stop", headers=H, json={}).status_code == 404

        # stop: shutdown, recorded as orderly so engine probation never counts it as a crash
        r = c.post(f"{BASE}/dcs/stop", headers=H, json={"server": "vs1"})
        assert r.status_code == 200, r.text
        assert r.json()["action"]["action"] == "stop"
        row = wait_done(c, "vs1")
        assert row["last_action"]["state"] == "done" and vs1.calls[-1] == "shutdown"
        assert row["status"] == "SHUTDOWN" and row["can"]["start"] and not row["can"]["mission_restart"]
        assert "vs1" in world.cog.updater._orderly
        r = c.post(f"{BASE}/dcs/mission_restart", headers=H, json={"server": "vs1"})
        assert r.status_code == 409 and "not running" in r.json()["error"]
        assert c.post(f"{BASE}/dcs/stop", headers=H, json={"server": "vs1"}).status_code == 409

        # start a shut-down server: startup()
        assert c.post(f"{BASE}/dcs/start", headers=H, json={"server": "vs1"}).status_code == 200
        assert wait_done(c, "vs1")["status"] == "RUNNING" and vs1.calls[-1] == "startup"
        # STOPPED (mission stopped, DCS up): start() resumes it
        vs1.status = Status.STOPPED
        assert c.post(f"{BASE}/dcs/start", headers=H, json={"server": "vs1"}).status_code == 200
        wait_done(c, "vs1")
        assert vs1.calls[-1] == "start"

        # restart a running server goes through the updater (history + orderly)
        vs2.calls.clear()
        assert c.post(f"{BASE}/dcs/restart", headers=H, json={"server": "vs2"}).status_code == 200
        wait_done(c, "vs2")
        assert vs2.calls == ["shutdown", "startup"]
        assert any(h.get("event") == "dcs_restart" for h in world.cog.updater.state.get("history", []))

        # mission restart: Server.restart(); a failure is reported, not swallowed
        assert c.post(f"{BASE}/dcs/mission_restart", headers=H, json={"server": "vs2"}).status_code == 200
        row = wait_done(c, "vs2")
        assert row["last_action"]["state"] == "done" and vs2.calls[-1] == "mission_restart"
        vs2.fail_restart = "mission file missing"
        assert c.post(f"{BASE}/dcs/mission_restart", headers=H, json={"server": "vs2"}).status_code == 200
        row = wait_done(c, "vs2")
        assert row["last_action"]["state"] == "failed" and "mission file missing" in row["last_action"]["error"]
        assert any("failed" in n for n in world.cog.notices)

        # while the auto-updater checks for / stages a release: refused
        class Held:
            def locked(self):
                return True
        real_lock = world.cog.updater._lock
        world.cog.updater._lock = Held()
        world.cog.updater._busy = "staging engine-v9"
        r = c.post(f"{BASE}/dcs/restart", headers=H, json={"server": "vs1"})
        assert r.status_code == 409 and "staging engine-v9" in r.json()["error"]
        assert row_of(c, "vs1")["blocked"]
        world.cog.updater._lock = real_lock
        world.cog.updater._busy = None
        # ... and while a staged build's restart of that server is running
        world.cog._stage_restarting = {"vs1": _t.time()}
        r = c.post(f"{BASE}/dcs/stop", headers=H, json={"server": "vs1"})
        assert r.status_code == 409 and "staged build" in r.json()["error"]
        world.cog._stage_restarting = {}
        # an action still running blocks a second one on the same server
        api._dcs_actions["vs1"] = {"action": "restart", "state": "running"}
        assert c.post(f"{BASE}/dcs/stop", headers=H, json={"server": "vs1"}).status_code == 409
        api._dcs_actions.pop("vs1")

        # an old DCSServerBot without Server.restart: a clear 501
        class Old(FakeServer):
            restart = None
        b = vs1.instance.locals["extensions"]["BFBinaries"]
        world.cog.bot.servers["old"] = Old("old", world.tmp / "vs1", vs1.node, b["dll_path"], b["staging_dir"])
        assert c.post(f"{BASE}/dcs/mission_restart", headers=H, json={"server": "old"}).status_code == 501
        del world.cog.bot.servers["old"]
        # the key still guards every DCS route
        assert c.post(f"{BASE}/dcs/stop", json={"server": "vs1"}).status_code == 403


def test_backup_bridge_to_the_manager(world):
    mdir = world.tmp / "FowlEngine"
    world.cfg["ops_api"] = {"manager_dir": str(mdir)}
    api, c = _ops_client(world)
    # the box's Manager has remote backups off (or is too old): said, not a bare 404
    r = c.get(f"{BASE}/backup", headers=H)
    assert r.status_code == 409 and "not turned on" in r.json()["error"]
    assert c.post(f"{BASE}/backup/start", headers=H, json={}).status_code == 409

    remote = mdir / "remote"
    remote.mkdir(parents=True)
    status = {"enabled": True, "updated_unix": time.time(), "hostname": "RANGE-PC", "job": None,
              "backups": [{"path": "D:\\FowlEngineBackups\\FowlEngine-backup-x.zip", "bytes": 5}]}
    (remote / "backup-status.json").write_text(json.dumps(status))
    g = c.get(f"{BASE}/backup", headers=H).json()
    assert g["ok"] and g["hostname"] == "RANGE-PC" and not g["stale"]

    assert c.post(f"{BASE}/backup/start", headers=H, json={"password": "short"}).status_code == 400
    r = c.post(f"{BASE}/backup/start", headers=H, json={"password": "long enough pw"})
    assert r.status_code == 200, r.text
    req = json.loads((remote / "requests" / f"{r.json()['request']}.json").read_text())
    assert req["kind"] == "backup" and req["password"] == "long enough pw"
    assert c.post(f"{BASE}/backup/verify", headers=H, json={}).status_code == 400
    r = c.post(f"{BASE}/backup/verify", headers=H, json={"zip": "D:\\FowlEngineBackups\\FowlEngine-backup-x.zip"})
    assert r.status_code == 200
    assert json.loads((remote / "requests" / f"{r.json()['request']}.json").read_text())["kind"] == "verify"
    assert c.post(f"{BASE}/backup/cancel", headers=H).status_code == 200
    assert not list((remote / "requests").glob("*.tmp"))
    # restore is never remote
    r = c.post(f"{BASE}/backup/restore", headers=H, json={"zip": "x"})
    assert r.status_code == 403 and "on the box" in r.json()["error"]

    # a Manager service that stopped reporting, or has it off: refused with why
    (remote / "backup-status.json").write_text(json.dumps({**status, "updated_unix": time.time() - 3600}))
    r = c.post(f"{BASE}/backup/start", headers=H, json={})
    assert r.status_code == 409 and "is it running" in r.json()["error"]
    (remote / "backup-status.json").write_text(json.dumps({**status, "enabled": False}))
    assert "turned off" in c.post(f"{BASE}/backup/start", headers=H, json={}).json()["error"]


# ---- procman: the opt-in bfdb --worker process ------------------------------------


class _FakeProc:
    def __init__(self, code=None, pid=4242):
        self.returncode = code
        self.pid = pid

    def poll(self):
        return self.returncode


def test_worker_is_off_by_default(tmp_path):
    pm, _ = _bare_pm(tmp_path, news_llm_key="sk-env", news_image_key="sk-img")
    assert not pm.worker_enabled
    args = pm._build_args("pw", False)
    assert "--worker-mode" not in args and "--worker" not in args
    env = pm._bfdb_env()
    assert (env["BFDB_NEWS_LLM_KEY"], env["BFDB_NEWS_IMAGE_KEY"]) == ("sk-env", "sk-img")


def test_worker_args_and_keys_when_on(tmp_path):
    pm, _ = _bare_pm(tmp_path, worker=True, news_llm_url="http://127.0.0.1:11434/v1/chat/completions",
                     news_llm_key="sk-env", atc_tts_key="sk-tts", news_image_provider="pollinations",
                     netidx_base="/local/bflib", log_file=str(tmp_path / "Logs" / "bfdb.log"),
                     admin_username="admin", discord_client_id="1", discord_client_secret="dsecret",
                     dcsserverbot_url="http://127.0.0.1:9876/stats", dcsserverbot_api_key="botkey")
    flag = lambda args, f: args[args.index(f) + 1]  # noqa: E731
    bfdb = pm._build_args("pw", False)
    assert (flag(bfdb, "--worker-mode"), flag(bfdb, "--worker-listen")) == ("external", "127.0.0.1:8890")
    # bfdb still knows the pictures' settings (it keeps their caps and store)
    assert flag(bfdb, "--news-image-provider") == "pollinations"
    env = pm._bfdb_env()
    assert "BFDB_NEWS_LLM_KEY" not in env and "BFDB_ATC_TTS_KEY" not in env

    w = pm._build_worker_args(True)
    assert w[0] == "--worker"
    assert flag(w, "--db") == os.path.join(str(tmp_path), "bfdb")
    assert flag(w, "--worker-url") == "ws://127.0.0.1:8890/internal/worker"
    assert flag(w, "--news-llm-url").startswith("http://127.0.0.1:11434")
    assert flag(w, "--base") == "/local/bflib"
    assert flag(w, "--gci-config") == pm.gci_json_path
    assert flag(w, "--log-file") == str(tmp_path / "Logs" / "bfdb-worker.log")
    line = " ".join(w)
    for secret in ("pw", "dsecret", "botkey", "sk-env", "sk-tts"):
        assert secret not in w and secret not in line.split(), line
    assert "--admin-password" not in w and "--dcsserverbot-api-key" not in w
    wenv = pm._worker_env()
    assert (wenv["BFDB_NEWS_LLM_KEY"], wenv["BFDB_ATC_TTS_KEY"]) == ("sk-env", "sk-tts")
    # multi-instance: the instances file, and no single-server flags
    wi = pm._build_worker_args(False, instances_file=str(tmp_path / "instances.json"))
    assert flag(wi, "--instances") == str(tmp_path / "instances.json")
    assert "--base" not in wi and "--gci-config" not in wi
    # a custom listen address reaches both ends
    pm.cfg["worker_listen"] = "127.0.0.1:9911"
    assert flag(pm._build_args("pw", False), "--worker-listen") == "127.0.0.1:9911"
    assert flag(pm._build_worker_args(False), "--worker-url") == "ws://127.0.0.1:9911/internal/worker"


def test_older_bfdb_without_the_worker_keeps_voice_in_process():
    args = ["--db", "x", "--worker-mode", "external", "--worker-listen", "127.0.0.1:8890"]
    kept, dropped = pmmod.drop_unsupported_flags(args, {"--db"})
    assert kept == ["--db", "x"] and dropped == ["--worker-mode", "--worker-listen"]


def test_dead_worker_is_relaunched_alone(tmp_path, monkeypatch):
    pm, notes = _bare_pm(tmp_path, worker=True)
    pm._bfdb = _FakeProc()                     # bfdb up
    pm._worker = _FakeProc(code=101)           # the worker crashed
    pm._worker_launch = (False, None)
    pm._worker_last_start = 0.0
    launched = []
    monkeypatch.setattr(pm, "_start_worker", lambda: launched.append(1))
    asyncio.run(pm._supervise_worker())
    assert launched == [1] and pm.worker_relaunches == 1 and pm.worker_last_exit_code == 101
    assert len(notes) == 1 and "worker exited" in notes[0]
    # inside the cooldown it waits
    pm._worker_last_start = time.time()
    asyncio.run(pm._supervise_worker())
    assert launched == [1]
    # exit 3 (lost bfdb on purpose) relaunches without a notice
    pm._worker_last_start = 0.0
    pm._worker = _FakeProc(code=3)
    asyncio.run(pm._supervise_worker())
    assert launched == [1, 1] and len(notes) == 1
    # with bfdb down, bfdb's own supervision restarts both
    pm._bfdb = _FakeProc(code=1)
    pm._worker = _FakeProc(code=101)
    asyncio.run(pm._supervise_worker())
    assert launched == [1, 1]


def test_worker_stops_before_bfdb(tmp_path):
    pm, _ = _bare_pm(tmp_path, worker=True)
    order = []
    pm._worker = _FakeProc()

    async def fake_term(proc, label):
        order.append(label)

    async def fake_stop_bfdb():
        order.append("bfdb")
    pm._terminate = fake_term
    pm._stop_bfdb = fake_stop_bfdb
    asyncio.run(pm._stop_unlocked())
    assert order == ["bfdb worker", "bfdb"] and pm._worker is None


def test_backup_bridge_refuses_while_the_box_is_busy(world):
    """The Manager runs one job per box (bfmanager backup.rs, "one job per box"):
    a remote backup or check asked for while one runs is refused with who has
    the box, instead of being queued to fail in the service."""
    mdir = world.tmp / "FowlEngine"
    world.cfg["ops_api"] = {"manager_dir": str(mdir)}
    api, c = _ops_client(world)
    remote = mdir / "remote"
    remote.mkdir(parents=True)
    zip_path = "D:\\FowlEngineBackups\\FowlEngine-backup-x.zip"
    status = {"enabled": True, "updated_unix": time.time(), "job": None,
              "backups": [{"path": zip_path, "bytes": 5}]}

    def requests():
        d = remote / "requests"
        return list(d.glob("*.json")) if d.is_dir() else []

    # the service's own job (an earlier remote request)
    running = {"kind": "backup", "running": True, "started_by": "a remote request over the OPS API",
               "started_at": "2026-10-27T14:02:11+00:00"}
    (remote / "backup-status.json").write_text(json.dumps({**status, "job": running}))
    r = c.post(f"{BASE}/backup/start", headers=H, json={})
    assert r.status_code == 409, r.text
    e = r.json()["error"]
    assert e.startswith("a backup is already running on this box (started by a remote request over the OPS API at ")
    assert c.post(f"{BASE}/backup/verify", headers=H, json={"zip": zip_path}).status_code == 409
    # cancel is what you do about it
    assert c.post(f"{BASE}/backup/cancel", headers=H).status_code == 200
    for f in requests():
        f.unlink()

    # one started in the Manager window on the box: only its owner file says so
    (remote / "backup-status.json").write_text(json.dumps(status))
    owner = {"kind": "restore", "started_by": "Fowl Engine Manager on this box (BACKUP tab)",
             "started_at": "2026-10-27T14:05:00+00:00", "pid": os.getpid()}
    (remote / "job-owner.json").write_text(json.dumps(owner))
    r = c.post(f"{BASE}/backup/start", headers=H, json={})
    assert r.status_code == 409 and "a restore is already running" in r.json()["error"]
    assert "(BACKUP tab)" in r.json()["error"] and not requests()

    # left behind by a Manager that died mid-job: not busy
    (remote / "job-owner.json").write_text(json.dumps({**owner, "pid": 2 ** 22 + 12345}))
    assert c.post(f"{BASE}/backup/start", headers=H, json={}).status_code == 200
    (remote / "job-owner.json").unlink()
    assert c.post(f"{BASE}/backup/verify", headers=H, json={"zip": zip_path}).status_code == 200


def test_log_read_token_reaches_bfdb_through_its_environment(world, monkeypatch):
    # What deploy/autofix reads the issue report with: off the command line.
    monkeypatch.delenv("BFDB_LOG_READ_TOKEN", raising=False)
    pm = world.cog.procman
    assert "BFDB_LOG_READ_TOKEN" not in pm._bfdb_env()
    world.cfg["bfdb"]["log_read_token"] = "tok-123"
    pm.reload_config(world.cfg)
    assert pm._bfdb_env()["BFDB_LOG_READ_TOKEN"] == "tok-123"
    assert "tok-123" not in " ".join(pm._build_args("pw", False))
    assert oa.is_secret_key("log_read_token")


def test_history_dsn_goes_to_bfdb_only_and_its_password_stays_hidden(world, monkeypatch):
    monkeypatch.delenv("BFDB_HISTORY_PG_DSN", raising=False)
    pm = world.cog.procman
    assert "BFDB_HISTORY_PG_DSN" not in pm._bfdb_env()          # off unless set
    dsn = "postgresql://fowl_history:not-real@127.0.0.1:5432/fowl_history"
    world.cfg["bfdb"]["history_pg_dsn"] = dsn
    pm.reload_config(world.cfg)
    assert pm._bfdb_env()["BFDB_HISTORY_PG_DSN"] == dsn
    assert "not-real" not in " ".join(pm._build_args("pw", False))
    monkeypatch.setenv("BFDB_HISTORY_PG_DSN", dsn)
    assert "BFDB_HISTORY_PG_DSN" not in pm._worker_env()
    # The dashboard shows a mask, can save the page with it, cannot change it.
    old = {"bfdb": {"history_pg_dsn": dsn}}
    new = {"bfdb": {"history_pg_dsn": dsn}}
    assert oa.mask_secrets(new) == 1 and "not-real" not in str(new)
    oa.unmask_secrets(new, old)
    assert new == old
    assert oa.protected_changes({"bfdb": {"history_pg_dsn": "postgresql://elsewhere/x"}}, old)


# ---- player bug reports (/fe_bug -> OPS bugs -> the auto-fix runner) ----------------


def test_bug_reports_are_scrubbed_rate_limited_and_anonymous(tmp_path):
    bugs = br.BugReports(log, str(tmp_path / "bugs.json"), secrets=lambda: ["hunter2-secret"])
    with pytest.raises(ValueError):
        bugs.add(user_id="1", text="too short", trusted=False)
    b = bugs.add(user_id="1", text="F10 menu freezes at 10.0.0.12 when I pick JTAC hunter2-secret", trusted=False,
                 now=1000)
    assert b["id"].startswith("bug-") and b["status"] == "open" and b["trusted"] is False
    assert "10.0.0.12" not in b["text"] and "hunter2-secret" not in b["text"]
    assert not any(k.startswith("_") for k in b)          # no reporter identity leaves the box
    for i in range(2):
        bugs.add(user_id="1", text=f"another long enough report {i}", trusted=False, now=1001 + i)
    with pytest.raises(ValueError, match="last hour"):
        bugs.add(user_id="1", text="a fourth report inside the hour", trusted=False, now=1100)
    bugs.add(user_id="1", text="a fourth report after the hour", trusted=False, now=5000)
    assert bugs.reporter(b["id"]) == "1"
    assert bugs.set_status(b["id"], "fixed", "shipped") and not bugs.set_status("bug-nope", "fixed")
    with pytest.raises(ValueError):
        bugs.set_status(b["id"], "bogus")
    assert b["id"] not in [x["id"] for x in bugs.listing()]
    assert b["id"] in [x["id"] for x in bugs.listing(include_closed=True)]
    again = br.BugReports(log, str(tmp_path / "bugs.json"))  # survives a bot restart
    assert again.summary() == {"open": 3, "trusted_open": 0, "total": 4}


def test_a_bug_report_tracks_its_forum_post_and_the_reporters_follow_ups(tmp_path):
    bugs = br.BugReports(log, str(tmp_path / "bugs.json"), secrets=lambda: ["hunter2-secret"])
    b = bugs.add(user_id="7", text="CTLD crates vanish at the FARP after a restart", trusted=False, now=1000)
    bugs.set_thread(b["id"], 555)
    assert bugs.thread(b["id"]) == 555 and bugs.by_thread(555)["id"] == b["id"] and bugs.by_thread(1) is None
    assert "_thread" not in bugs.by_thread(555)                         # stays on the box
    assert not bugs.add_detail(b["id"], "8", "someone else chiming in")  # only the reporter adds to it
    assert bugs.add_detail(b["id"], "7", "on vs1 in the Hornet, ~1900Z, key hunter2-secret")
    text = bugs.by_thread(555)["text"]
    assert "More from the reporter: on vs1 in the Hornet" in text and "hunter2-secret" not in text
    bugs.set_status(b["id"], "fixed")
    assert not bugs.add_detail(b["id"], "7", "more after it was closed")
    assert br.BugReports(log, str(tmp_path / "bugs.json")).thread(b["id"]) == 555


def test_ops_api_serves_bug_reports(world):
    from fastapi import FastAPI
    from fastapi.testclient import TestClient

    world.cog.bugs = br.BugReports(log, str(world.tmp / "config" / "bugs.json"))
    told = []

    async def tell(bid, status, note):
        told.append((bid, status, note))
    world.cog.tell_bug_reporter = tell
    bug = world.cog.bugs.add(user_id="42", text="the carrier menu says no carrier near me", trusted=True)
    api = oa.OpsApi(world.cog)
    app = FastAPI()
    api.mount(app)
    c = TestClient(app)
    base = "/stats/fowlengine/ops"
    H = {"X-API-Key": "KEY123"}
    assert c.get(f"{base}/bugs").status_code == 403
    got = c.get(f"{base}/bugs", headers=H).json()
    assert got["summary"]["trusted_open"] == 1 and got["bugs"][0]["id"] == bug["id"]
    assert "_user" not in got["bugs"][0]
    assert c.post(f"{base}/bugs/status", headers=H, json={"id": "bug-nope", "status": "fixed"}).status_code == 404
    assert c.post(f"{base}/bugs/status", headers=H, json={"id": bug["id"], "status": "bogus"}).status_code == 400
    r = c.post(f"{base}/bugs/status", headers=H, json={"id": bug["id"], "status": "fixed", "note": "in engine-x"})
    assert r.status_code == 200, r.text
    assert c.get(f"{base}/bugs", headers=H).json()["bugs"] == []
    assert told == [(bug["id"], "fixed", "in engine-x")]
