"""DCSServerBot events the FowlEngine plugin listens to.

Today that is DCS's own `kill` game event, passed on to bfdb so the kill
feed credits cluster weapon kills the engine can't attribute (dcskills.py).
Turn it off for a server with `dcs_kills: false` in its fowlengine.yaml
section.
"""
import asyncio

from core import EventListener, Server, event

from . import dcskills
from .common import bfdb_admin_post, srv_path


class FowlEngineEventListener(EventListener["FowlEngine"]):

    def __init__(self, plugin):
        super().__init__(plugin)
        self.kills = dcskills.KillQueue()
        self._flushing: set[str] = set()
        self._warned: set[str] = set()

    @event(name="onGameEvent")
    async def onGameEvent(self, server: Server, data: dict) -> None:
        if data.get("eventName") != "kill":
            return
        config = self.plugin.get_config(server) or {}
        if not config.get("dcs_kills", True) or self.plugin._is_range(server):
            return
        rec = dcskills.kill_record(data, lambda pid: server.get_player(id=pid))
        if rec is None:
            return
        self.kills.add(server.name, rec)
        if server.name not in self._flushing:
            self._flushing.add(server.name)
            asyncio.create_task(self._flush(server))

    async def _flush(self, server: Server) -> None:
        try:
            await asyncio.sleep(dcskills.FLUSH_SECS)
            config = self.plugin.get_config(server) or {}
            api_url = config.get("api_url", "http://localhost:8880")
            username, password = config.get("admin_username"), config.get("admin_password")
            if not username or not password:
                if server.name not in self._warned:
                    self._warned.add(server.name)
                    self.log.warning(
                        f"FowlEngine: DCS kill events for {server.name} are not sent to the kill feed: "
                        "admin_username/admin_password are not set in fowlengine.yaml")
                self.kills.take(server.name, dcskills.MAX_QUEUE)
                return
            while self.kills.pending(server.name):
                batch = self.kills.take(server.name)
                try:
                    status, _ = await bfdb_admin_post(
                        api_url, username, password,
                        srv_path("/api/admin/dcs-kills", server.name),
                        {"kills": batch})
                except Exception as ex:
                    status, err = None, ex
                else:
                    err = None
                if status == 200:
                    continue
                if status is not None and 400 <= status < 500:
                    # bfdb refuses the batch itself (an older bfdb without the
                    # route answers 404): trying it again won't help
                    self.log.warning(f"FowlEngine: bfdb refused {len(batch)} DCS kill events "
                                     f"for {server.name} (HTTP {status})")
                    continue
                # bfdb is down or busy: keep them for the next kill's flush
                self.kills.put_back(server.name, batch)
                self.log.debug(f"FowlEngine: posting DCS kill events for {server.name} failed: "
                               f"{err or status}")
                break
        finally:
            self._flushing.discard(server.name)
