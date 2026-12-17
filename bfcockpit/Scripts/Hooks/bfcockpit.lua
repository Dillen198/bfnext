-- BFNext cockpit plugin -- an in-game panel that replaces walking the F10
-- radio menu, drawn with DCS's own GUI widgets and fed by the campaign API.
--
-- INSTALL: run bfcockpit-install.exe. It puts these in each DCS profile:
--   Saved Games\DCS\Scripts\Hooks\bfcockpit.lua                (this file)
--   Saved Games\DCS\Mods\Services\BFCockpit\                   (settings page)
--   Saved Games\DCS\Mods\Services\BFCockpit\bin\bfcockpit_net.dll  (HTTPS)
--
-- SETTINGS: Options -> Special -> Vector Strike sets the show/hide key, the
-- comms-key behaviour and the panel size. Everything else lives in
--   Saved Games\DCS\Config\BFCockpit.lua
-- which this script writes on first run; the window's position, size and
-- opacity are saved back into it automatically.
--
-- WHAT IS ON IT:
--   MENU    your whole F10 menu; clicking an item shows exactly what F10 says
--   CARGO   what your aircraft can spawn, how many crates each thing needs,
--           what you are carrying and what is lying nearby
--   STATUS  side, points, lives, crates, aircraft, position, nearest objective
--   EWR     threat / friendly picture, ground intel, EWR on/off and units
--   JTAC    your side's JTACs, nearest first: laser code, what each is
--           lasing, what it sees, threats near its target; a button to its
--           F10 commands
--   LOG     every message the server sent you, newest first
--   WIKI    wiki.vectorstrike.org in DCS's browser (the panel's own wiki
--           pages if it does not load). Works outside multiplayer too
--
-- UPDATES: when the server has a newer version this downloads its installer
-- (from the project's GitHub release for that version) and starts it hidden;
-- it installs when you close DCS. Turn it off on the Special page.
--
-- THE WHEEL: a Flow-style radial menu for doing things without reading a
-- panel. Tap its key (Ctrl+Alt+W unless changed), point at an item with your
-- head (TrackIR / VR) or the mouse, then click it or tap the key again. F10
-- submenus open as their own rings; your pinned F10 commands come first (the
-- star in the MENU tab), then presets for the kind of aircraft you are in.
-- Everything about it is on the Special options page.
--
-- HOW IT IS BUILT, AND WHY: version 1 hosted a web page in DCS's embedded
-- Chromium (WebViewWidget). When that browser comes up changed between DCS
-- builds, a page it cannot load is an empty grey box with no console, and
-- after a month of diagnostics it still showed blank for players. So version 2
-- has no browser at all. The panel is plain dxgui widgets -- Window, Button,
-- Static, ScrollPane, the same ones the briefing and ESC menus use --
-- created in code with skins copied from DCS's own, which render identically
-- in every build and in VR. The approach is the one rkusa/dcs-scratchpad has
-- shipped for years.
--
-- DATA: everything comes from the campaign's HTTPS API (/api/cockpit/*), the
-- same endpoints the web cockpit page uses. DCS's Lua has no TLS, and a
-- blocking request on this thread would freeze the sim, so the requests go
-- through bfcockpit_net.dll (bfcockpit/net in the repo): `request` queues one
-- and returns at once, `poll` hands back whatever has finished. It is polled
-- once per frame and nothing here ever waits on the network.
--
-- SHOWING AND HIDING: a dxgui window that is setVisible(false) stops
-- receiving its hotkeys, which is why version 1 could only be summoned through
-- the comms menu. So the window is created once and never hidden for real:
-- "hidden" is DCS's own near-invisible chat-minimised skin, no cursor, no
-- children, and a 1x1 size so it cannot catch a click meant for a cockpit
-- switch. Its hotkey keeps working from anywhere. The comms key still opens
-- it too: `onShowRadioMenu` is handed to every Hooks script whatever has focus.
--
-- TROUBLESHOOTING: everything logs to Saved Games\DCS\Logs\dcs.log; search it
-- for "BFCOCKPIT".

-- Bump on every change to this file. bfdb reads this exact line out of the
-- copy it was built with to answer /api/cockpit/plugin/version, and the panel
-- compares that with its own to tell the player when to update. Keep the
-- format exactly as it is.
local BFCOCKPIT_VERSION = "3.8.0"

local net = require('net')

local function logmsg(msg)
    net.log("BFCOCKPIT: " .. tostring(msg))
end

logmsg("script loading, version " .. BFCOCKPIT_VERSION)

-- ── Modules ──────────────────────────────────────────────────────────

local function try_require(name)
    local ok, mod = pcall(require, name)
    if not ok then
        logmsg("FATAL: require('" .. name .. "') failed: " .. tostring(mod))
        return nil
    end
    return mod
end

local dxgui      = try_require('dxgui')
local Window     = try_require('Window')
local Static     = try_require('Static')
local Button     = try_require('Button')
local ScrollPane = try_require('ScrollPane')
local Skin       = try_require('Skin')

if not (dxgui and Window and Static and Button and ScrollPane and Skin) then
    logmsg("FATAL: required GUI modules missing, panel disabled")
    return
end

-- The WIKI tab's search box, the module rkusa/dcs-scratchpad types into.
-- Optional: without it the tab has no box and everything else still works.
local EditBox = nil
do
    local ok, mod = pcall(require, 'EditBox')
    if ok and type(mod) == 'table' then EditBox = mod else logmsg("EditBox not available: " .. tostring(mod)) end
end

-- The HTTPS helper lives in the plugin's own folder, next to its settings
-- page. Version 2.0 put it in Scripts\BFCockpit, which is still searched so an
-- old install keeps working until the installer is re-run.
local NET_DIRS = {
    lfs.writedir() .. "Mods\\Services\\BFCockpit\\bin\\",
    lfs.writedir() .. "Scripts\\BFCockpit\\",
}
for _, d in ipairs(NET_DIRS) do package.cpath = package.cpath .. ";" .. d .. "?.dll" end
local http
-- Set when the DLL was built for another version of this script (its build
-- stamp, bfcockpit/net/build.rs). The installer always ships a matching
-- pair; a mismatch is a hand-copied or half-updated install, which may lack
-- what this script uses. Shown in the panel's status line.
local net_mismatch = nil
do
    local ok, mod = pcall(require, 'bfcockpit_net')
    if ok and type(mod) == 'table' then
        http = mod
        local built_for = mod.script_version
        logmsg("bfcockpit_net " .. tostring(mod.version) .. " loaded (built for script "
            .. tostring(built_for) .. ", commit " .. tostring(mod.git) .. ")")
        if type(built_for) ~= 'string' then
            net_mismatch = "bfcockpit_net.dll is older than this script"
        elseif built_for ~= BFCOCKPIT_VERSION then
            net_mismatch = "bfcockpit_net.dll is from version " .. built_for .. ", this script is " .. BFCOCKPIT_VERSION
        end
        if net_mismatch then logmsg("WARNING: " .. net_mismatch .. " -- re-run the Vector Strike installer") end
    else
        logmsg("bfcockpit_net.dll not loaded (" .. tostring(mod) .. ") -- expected in " .. NET_DIRS[1])
    end
end

-- ── Settings ─────────────────────────────────────────────────────────

local CONFIG_PATH = lfs.writedir() .. "Config\\BFCockpit.lua"

local DEFAULTS = {
    -- The campaign API. Point it at http://127.0.0.1:8880 if you run bfdb
    -- yourself.
    api = "https://api.vectorstrike.org",

    -- The training range's API, asked when the campaign API does not know
    -- the server. On the range only the air-refuelling lights run.
    range_api = "https://range-api.vectorstrike.org",

    -- Pin to one bfdb instance id (e.g. "vs1") instead of letting the server
    -- name decide. Leave nil unless the panel shows the wrong server. A pin
    -- also tells the panel to trust whatever server you are on with its key
    -- (see "Panel key" in the script), so take it out before playing elsewhere.
    instance = nil,

    -- 0.3 (ghost) .. 1.0 (solid).
    opacity = 0.95,

    -- The hosted sites the DASH and WIKI tabs show in DCS's own browser.
    dashboard_url = "https://dashboard.vectorstrike.org",
    wiki_url = "https://wiki.vectorstrike.org",

    -- Used only until the Special options page has been saved once; after
    -- that the page wins.
    open_on_radio_menu = true,
    toggle_key = "ctrl+alt+c",

    -- "auto" reads VR.enable from your Config/options.lua; "on"/"off" force it.
    vr = "auto",

    -- Size of everything in the panel, until the Special page sets one.
    scale = nil,

    -- The wheel, until the Special page sets these.
    wheel_key = "ctrl+alt+w",
    wheel_head = true,
    wheel_reach = 10,   -- degrees of head turn to reach the ring
    wheel_dwell = 0,    -- seconds of looking that fires an item; 0 = off
    wheel_size = 1.0,
    wheel_theme = "green",  -- green | blue | amber | red | white
    wheel_opacity = 0.9,
    wheel_open_at = "center", -- center | cursor (always centre in VR)
    wheel_nav = "arrows",     -- keys while the wheel is open: arrows | numpad | ctrlalt | off

    -- Wheels built in the panel's WHEEL tab, per airframe type.
    wheels = {},

    -- F10 commands pinned to the wheel, per airframe type:
    -- { ["UH-1H"] = { { label = "...", path = { "Cargo", "..." } }, ... } }
    wheel_pins = {},

    -- On a cold start on a Nimitz-class carrier, start in the hangar and
    -- be towed up to the flight deck (DECK tab). false = stay on deck.
    hangar_start = true,
    -- Ask the server (bflib's deck.rs) to work the elevators for everyone
    -- and spawn the tug. Off: the elevator moves on your screen only. (Was
    -- deck_server, off by default until the servers ran deck.rs.)
    deck_crew = true,

    -- Remembered geometry. nil = pick a sensible size and centre it.
    window = { x = nil, y = nil, w = nil, h = nil },

    debug = false,
}

local cfg = {}

local function deep_copy(t)
    if type(t) ~= 'table' then return t end
    local out = {}
    for k, v in pairs(t) do out[k] = deep_copy(v) end
    return out
end

-- Fill in anything the user's config file omits, so adding a setting to this
-- script never breaks an existing install.
local function apply_defaults(into, defaults)
    for k, v in pairs(defaults) do
        if type(v) == 'table' then
            if type(into[k]) ~= 'table' then into[k] = {} end
            apply_defaults(into[k], v)
        elseif into[k] == nil then
            into[k] = v
        end
    end
end

local function serialize(value, indent)
    indent = indent or ""
    local t = type(value)
    if t == 'string' then
        return string.format("%q", value)
    elseif t == 'number' or t == 'boolean' then
        return tostring(value)
    elseif t == 'table' then
        local inner = indent .. "    "
        local keys = {}
        for k in pairs(value) do keys[#keys + 1] = k end
        table.sort(keys, function(a, b) return tostring(a) < tostring(b) end)
        local parts = { "{\n" }
        for _, k in ipairs(keys) do
            -- Numbers stay numbers, or a saved list comes back with "1", "2"
            -- keys and ipairs sees nothing in it.
            local key = type(k) == 'number' and tostring(k) or string.format("%q", tostring(k))
            parts[#parts + 1] = inner .. "[" .. key .. "] = "
                .. serialize(value[k], inner) .. ",\n"
        end
        parts[#parts + 1] = indent .. "}"
        return table.concat(parts)
    end
    return "nil"
end

local function load_config()
    cfg = deep_copy(DEFAULTS)

    local chunk, err = loadfile(CONFIG_PATH)
    if not chunk then
        local msg = tostring(err)
        -- Lua 5.1's loadfile says "no file" / "cannot open" on the normal
        -- first run, when there is simply nothing there yet.
        if not (string.find(msg, "no file", 1, true)
                or string.find(msg, "No such file", 1, true)
                or string.find(msg, "cannot open", 1, true)) then
            logmsg("config load failed, using defaults: " .. msg)
        end
        return
    end

    -- Sandboxed: the file should only assign a table, and an error in it
    -- must not take the panel down with it.
    local env = {}
    setfenv(chunk, env)
    local ok, run_err = pcall(chunk)
    if not ok then
        logmsg("config file errored, using defaults: " .. tostring(run_err))
        return
    end

    local user = env.cockpit or env.BFCockpit or env.cfg
    if type(user) ~= 'table' then
        logmsg("config file defined no `cockpit` table, using defaults")
        return
    end

    for k, v in pairs(user) do cfg[k] = deep_copy(v) end

    -- Version 1 stored the web page's address (".../cockpit"); the API lives
    -- on the same host. Carry a custom one over rather than silently pointing
    -- a self-hosted install back at the public server.
    if user.api == nil and type(user.url) == 'string' then
        local origin = user.url:match("^(https?://[^/]+)")
        if origin then cfg.api = origin end
    end
    -- Version 1 settings that no longer mean anything.
    cfg.url, cfg.hotkeys, cfg.open_on_start = nil, nil, nil
    -- deck_server defaulted off before the servers ran the deck crew; every
    -- saved file has it, so it is dropped for deck_crew rather than renamed.
    cfg.deck_server = nil

    apply_defaults(cfg, DEFAULTS)
    logmsg("config loaded from " .. CONFIG_PATH)
end

local function save_config()
    local ok, err = pcall(function()
        local f, open_err = io.open(CONFIG_PATH, "w")
        if not f then error(tostring(open_err)) end
        f:write("-- BFNext cockpit plugin settings.\n")
        f:write("-- Written by Scripts/Hooks/bfcockpit.lua; safe to hand-edit.\n")
        f:write("-- The key, comms behaviour and size are set in Options -> Special -> Vector Strike.\n")
        f:write("-- Window position, size and opacity are updated automatically.\n\n")
        f:write("cockpit = " .. serialize(cfg) .. "\n")
        f:close()
    end)
    if not ok then
        logmsg("could not write config: " .. tostring(err))
    elseif cfg.debug then
        logmsg("config saved")
    end
end

load_config()

-- ── DCS's own options ────────────────────────────────────────────────
-- Config\options.lua holds both the VR switch and what the player chose on
-- Options -> Special -> Vector Strike (options.plugins["BFCockpit"], see
-- Mods\Services\BFCockpit\Options\optionsDb.lua). Read as a file rather than
-- through DCS's options module, which this Lua state does not always have.
local function read_dcs_options()
    local chunk = loadfile(lfs.writedir() .. "Config\\options.lua")
    if not chunk then return nil end
    local env = {}
    setfenv(chunk, env)
    if not pcall(chunk) then return nil end
    return type(env.options) == 'table' and env.options or nil
end

local function detect_vr(opts)
    if cfg.vr == "on" then return true end
    if cfg.vr == "off" then return false end
    local vr = opts and opts.VR
    if type(vr) ~= 'table' then return false end
    -- ED has spelled this both ways across versions.
    return vr.enable == true or vr.enabled == true
end

-- What is in force right now, from the Special page when it has been saved,
-- otherwise from BFCockpit.lua.
local settings = {}

local function compute_settings()
    local opts = read_dcs_options()
    local p = opts and type(opts.plugins) == 'table' and opts.plugins["BFCockpit"] or nil
    if type(p) ~= 'table' then p = nil end
    local s = { vr = detect_vr(opts), from_special = p ~= nil }
    -- Options -> System -> Scale GUI.
    s.gui_scale = opts and type(opts.graphics) == 'table' and tonumber(opts.graphics.scaleGui) or 1

    -- "[ctrl+][alt+][shift+]key" from a key dropdown and its three boxes.
    local function key_from(key, ctrl, alt, shift, fallback)
        if p and type(p[key]) == 'string' and p[key] ~= "" then
            local parts = {}
            if p[ctrl] ~= false then parts[#parts + 1] = "ctrl" end
            if p[alt] ~= false then parts[#parts + 1] = "alt" end
            if p[shift] == true then parts[#parts + 1] = "shift" end
            parts[#parts + 1] = p[key]
            return table.concat(parts, "+")
        end
        if type(fallback) == 'string' and fallback ~= "" then return fallback end
        return nil
    end
    local function opt(name, fallback)
        if p and p[name] ~= nil then return p[name] end
        return fallback
    end

    s.toggle_key = key_from("toggleKey", "toggleCtrl", "toggleAlt", "toggleShift", cfg.toggle_key)
    s.wheel_key = key_from("wheelKey", "wheelCtrl", "wheelAlt", "wheelShift", cfg.wheel_key)
    if s.wheel_key and s.wheel_key == s.toggle_key then
        logmsg("the wheel and the panel have the same key (" .. s.wheel_key .. "); the panel keeps it")
        s.wheel_key = nil
    end
    s.open_on_comms = opt("openOnComms", cfg.open_on_radio_menu) ~= false
    s.auto_update = opt("autoUpdate", cfg.auto_update) ~= false
    s.wheel_head = opt("wheelHead", cfg.wheel_head) ~= false
    s.wheel_reach = math.max(3, tonumber(opt("wheelReach", cfg.wheel_reach)) or 10)
    s.wheel_dwell = math.max(0, tonumber(opt("wheelDwell", cfg.wheel_dwell)) or 0)
    s.wheel_size = math.max(0.5, math.min(2.0, tonumber(opt("wheelSize", cfg.wheel_size)) or 1.0))
    s.wheel_theme = tostring(opt("wheelTheme", cfg.wheel_theme) or "green")
    s.wheel_opacity = math.max(0.4, math.min(1.0, tonumber(opt("wheelOpacity", cfg.wheel_opacity)) or 0.9))
    s.wheel_open_at = tostring(opt("wheelOpenAt", cfg.wheel_open_at) or "center")
    s.wheel_nav = tostring(opt("wheelNav", cfg.wheel_nav) or "arrows")
    s.aar_lights = opt("aarLights", cfg.aar_lights) ~= false
    s.aar_size = math.max(0.5, math.min(2.0, tonumber(opt("aarSize", cfg.aar_size)) or 1.0))
    s.aar_pos = tostring(opt("aarPos", cfg.aar_pos) or "right")

    local scale = p and tonumber(p.uiScale) or nil
    if not scale or scale <= 0 then scale = tonumber(cfg.scale) end
    if not scale or scale <= 0 then
        -- Auto: larger in VR; smaller on a small screen, where 100% would
        -- cover too much of it (a 1366x768 laptop, a 1280x800 Deck).
        local ok, _, sh = pcall(function() return dxgui.GetScreenSize() end)
        sh = ok and tonumber(sh) or 1080
        scale = s.vr and 1.35 or (sh < 820 and 0.8) or (sh < 1000 and 0.9) or 1.0
    end
    s.scale = math.max(0.5, math.min(2.5, scale))
    -- Text on its own: smaller or larger writing at the same layout.
    s.text_scale = math.max(0.6, math.min(1.5, tonumber(opt("textScale", cfg.text_scale)) or 1.0))
    return s
end

settings = compute_settings()
-- Scale GUI as DCS started with it. It needs a restart to change, so a value
-- saved in options.lua since then is not what is on screen.
local GUI_SCALE = settings.gui_scale or 1
logmsg(string.format("VR %s, scale %.2f, key %s, wheel key %s, comms key %s (from %s)",
    settings.vr and "on" or "off", settings.scale, tostring(settings.toggle_key), tostring(settings.wheel_key),
    settings.open_on_comms and "opens it" or "does not", settings.from_special and "Special options" or "BFCockpit.lua"))

local function px(n) return math.floor(n * settings.scale + 0.5) end

-- ── Skins ────────────────────────────────────────────────────────────
-- Built from DCS's own skins, deep-copied (Skin.x() returns the cached table
-- every other DCS window shares) and recoloured. Starting from a real skin
-- rather than writing one from nothing means any field this file does not
-- set still has a value DCS knows how to draw.

local C = {
    bg        = "0x0d1009f2",
    header    = "0x1a2212ff",
    text      = "0xcdd4beff",
    dim       = "0x7d8a68ff",
    accent    = "0x8ec83fff",
    bad       = "0xe06c6cff",
    warn      = "0xe0a050ff",
    blue      = "0x6fa8dcff",
    btn       = "0x27341eff",
    btn_hover = "0x364a28ff",
    btn_off   = "0x14190fff",
    ink       = "0x0d1009ff",
    border    = "0x3a4a2eff",
    answer    = "0x1d2a14ff",
}

local FONT      = "DejaVuLGCSansCondensed.ttf"
local FONT_BOLD = "DejaVuLGCSansCondensed-Bold.ttf"
local FONT_MONO = "DejaVuLGCSansMono.ttf"

local function text_style(color, font, size, halign)
    return {
        blur = 0,
        color = color,
        font = font,
        -- Every font in the panel and the wheel comes through here, so the
        -- Text size setting is applied once, at this point.
        fontSize = math.max(7, math.floor(size * (settings.text_scale or 1) + 0.5)),
        horzAlign = { type = halign or "min" },
        vertAlign = { type = "middle", offset = 0 },
        shadowOffset = { horz = 0, vert = 0 },
    }
end

local skins = {}
local FONT_PX = 13

-- "0xRRGGBBAA" with its alpha multiplied by `k`.
local function fade(color, k)
    local a = tonumber(color:sub(9, 10), 16) or 255
    return color:sub(1, 8) .. string.format("%02x", math.floor(a * math.max(0, math.min(1, k)) + 0.5))
end

-- Window: dark body, our header colours, no close button (the panel has its
-- own) and a header tall enough to grab in VR. `body` is the body's colour.
local function window_skin(body)
    local w = deep_copy(Skin.windowSkin())
    local sd = w.skinData
    sd.params.headerHeight = px(24)
    sd.states.released[1].bkg = { center_center = body }
    local h = sd.skins.header.skinData
    h.params.hasCloseButton = false
    for _, st in pairs(h.states) do
        for i in pairs(st) do
            st[i].bkg = { center_center = C.header }
            st[i].text = text_style(C.accent, FONT_BOLD, px(13))
        end
    end
    return w
end

local function build_skins()
    skins.window = window_skin(C.bg)

    -- What the window wears while "hidden". DCS's own, so it is known to
    -- draw nothing visible (scratchpad has relied on it for years).
    skins.hidden = Skin.windowSkinChatMin()

    local function button(bg, fg, hover_bg, pressed_bg, pressed_fg, font, halign)
        local b = deep_copy(Skin.buttonSkin())
        local st = b.skinData.states
        local function state(bkg, color)
            return { [1] = { bkg = { center_center = bkg },
                             text = text_style(color, font, px(FONT_PX), halign) } }
        end
        st.released = state(bg, fg)
        st.hover    = state(hover_bg, fg)
        st.pressed  = state(pressed_bg, pressed_fg)
        st.disabled = state(C.btn_off, C.dim)
        return b
    end
    -- Menu rows read left to right like F10 does; toolbar buttons centre.
    skins.row      = button(C.btn, C.text, C.btn_hover, C.accent, C.ink, FONT, "min")
    skins.row_sub  = button(C.btn, C.accent, C.btn_hover, C.accent, C.ink, FONT_BOLD, "min")
    skins.tool     = button(C.btn, C.text, C.btn_hover, C.accent, C.ink, FONT_BOLD, "middle")
    skins.tab_on   = button(C.accent, C.ink, C.accent, C.accent, C.ink, FONT_BOLD, "middle")
    skins.go       = button(C.accent, C.ink, C.btn_hover, C.text, C.ink, FONT_BOLD, "middle")

    local function static(color, font, size, bkg)
        local s = deep_copy(Skin.staticSkin())
        s.skinData.params.textWrapping = false
        for _, st in pairs(s.skinData.states) do
            for i in pairs(st) do
                st[i].text = text_style(color, font, size)
                if bkg then st[i].bkg = { center_center = bkg } end
            end
        end
        return s
    end
    skins.text   = static(C.text, FONT, px(FONT_PX))
    skins.label  = static(C.dim, FONT, px(FONT_PX))
    skins.head   = static(C.accent, FONT_BOLD, px(14))
    skins.bad    = static(C.bad, FONT, px(FONT_PX))
    skins.warn   = static(C.warn, FONT, px(FONT_PX))
    skins.good   = static(C.accent, FONT, px(FONT_PX))
    skins.blue   = static(C.blue, FONT_BOLD, px(FONT_PX))
    skins.red    = static(C.bad, FONT_BOLD, px(FONT_PX))
    skins.mono   = static(C.text, FONT_MONO, px(12))
    skins.status = static(C.dim, FONT, px(12))
    skins.answer = static(C.text, FONT, px(FONT_PX), C.answer)
    skins.h1     = static(C.accent, FONT_BOLD, px(16))
    skins.bold   = static(C.text, FONT_BOLD, px(FONT_PX))

    -- The WIKI tab's search box: DCS's own edit box, in the panel's colours.
    skins.edit = nil
    pcall(function()
        local e = deep_copy(Skin.editBoxSkin())
        for _, st in pairs(e.skinData.states) do
            for i in pairs(st) do
                st[i].bkg = { center_center = C.btn }
                -- [2] is the hint ("Find a page...")
                st[i].text = text_style(i == 1 and C.text or C.dim, FONT, px(FONT_PX))
            end
        end
        local caret = type(e.skinData.skins) == 'table' and e.skinData.skins.caret or nil
        local cs = caret and caret.skinData and caret.skinData.states
        if cs and cs.released and cs.released[1] then cs.released[1].bkg = { center_center = C.accent } end
        e.skinData.params.selectionColor = C.btn_hover
        skins.edit = e
    end)

    local p = deep_copy(Skin.scrollPaneSkin())
    for _, st in pairs(p.skinData.states) do
        for i in pairs(st) do
            local bkg = st[i].bkg
            if type(bkg) == 'table' then
                for k, v in pairs(bkg) do
                    if type(v) == 'string' then bkg[k] = C.border end
                end
            end
        end
    end
    skins.pane = p

    -- The Vector Strike emblem, from the plugin's Theme folder. Only when the
    -- file is there: an install made by hand may not have it, and a missing
    -- picture is better than a broken one.
    local emblem = lfs.writedir() .. [[Mods\Services\BFCockpit\Theme\emblem-64.png]]
    local has_emblem = false
    pcall(function() has_emblem = lfs.attributes(emblem, "mode") == "file" end)
    skins.emblem = nil
    if has_emblem then
        local e = deep_copy(Skin.staticSkin())
        for _, st in pairs(e.skinData.states) do
            for i in pairs(st) do
                st[i].text = text_style(C.text, FONT, px(FONT_PX))
                st[i].picture = {
                    file = emblem,
                    color = "0xffffffff",
                    horzAlign = { type = "middle", offset = 0 },
                    vertAlign = { type = "middle", offset = 0 },
                    size = { horz = px(18), vert = px(18) },
                    userTexSampler = 0,
                }
            end
        end
        skins.emblem = e
        local big = deep_copy(e)
        for _, st in pairs(big.skinData.states) do
            for i in pairs(st) do
                st[i].picture.size = { horz = px(52 * settings.wheel_size), vert = px(52 * settings.wheel_size) }
            end
        end
        skins.emblem_big = big
    end
end

-- ── Who and where we are ─────────────────────────────────────────────

-- The name the server advertises in the server list. bfdb matches it against
-- each instance's `dcs_server_name`, which is how one bfdb fronting several
-- DCS servers hands back the right campaign. Read the way DCS's own role
-- screen reads it (mul_select_role.lua). NOT player 1's name: that is the
-- account hosting the server ("Vector Admin" on Vector Strike, seen live
-- 2026-10-20), which version 1 sent and bfdb rightly did not recognise.
local function server_name()
    local ok, name = pcall(function()
        local s = net.get_server_settings()
        return type(s) == 'table' and s.name or nil
    end)
    if ok and type(name) == 'string' and name ~= "" then return name end
    return nil
end

local function in_multiplayer()
    local ok, mp = pcall(DCS.isMultiplayer)
    return ok and mp == true
end

-- ── Panel key ────────────────────────────────────────────────────────
-- The player id DCS gives this connection is a small counter anybody can
-- guess, so on its own it proves nothing. The panel makes up a random key,
-- tells the campaign engine about it in a chat line sent as you (the server
-- swallows "-cockpitkey" lines before anyone sees them, and never logs them),
-- and quotes it on every request. Only a client that can send chat as you can
-- register a key for you. See bflib/src/cockpit.rs, "Overlay keys".
--
-- The chat line goes only to a server the campaign API knows (see "Is this a
-- Vector Strike server?" below): on anybody else's server it would be an
-- ordinary chat line, in front of everyone and in their logs.
--
-- The key comes from the OS's CSPRNG through bfcockpit_net.dll. A DLL older
-- than 3.4 has no random_key, and then Lua 5.1's math.random has to do: it is
-- not a strong generator, so the seed mixes several things only this machine
-- knows at this moment. bfdb rate-limits wrong keys either way.
local KEY_CHARS = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789"
local KEY_LEN = 40
local cockpit_key = nil
-- os.clock() after which the engine will have seen the key: the chat line is
-- handled on the server's next frame, and a request that beat it would be
-- turned away.
local key_ready_at = nil
local key_sent_at = -1e9

local server_confirmed  -- forward, see "Is this a Vector Strike server?"

local function weak_key()
    local addr = tonumber(tostring({}):match("(%x+)$") or "0", 16) or 0
    local seed = (os.time() * 1000003 + math.floor(os.clock() * 1000000) + addr) % 2147483647
    math.randomseed(seed)
    -- Throw away the first few outputs: MSVC's rand() barely moves on them.
    for _ = 1, 10 do math.random() end
    local out = {}
    for i = 1, KEY_LEN do
        if i % 10 == 0 then
            math.randomseed((math.random(1, 2147483646) + math.floor(os.clock() * 1000000)) % 2147483647)
        end
        local n = math.random(1, #KEY_CHARS)
        out[i] = KEY_CHARS:sub(n, n)
    end
    return table.concat(out)
end

local function new_key()
    if http and http.random_key then
        local ok, key, err = pcall(http.random_key, KEY_LEN)
        if ok and type(key) == 'string' then return key end
        logmsg("random_key failed (" .. tostring(ok and err or key) .. "), using math.random")
    end
    return weak_key()
end

-- (Re)send our key. At most every 15 s however often it is asked for, so a
-- server that keeps refusing cannot turn this into chat spam.
local function register_key()
    if not server_confirmed() then return end
    local now = os.clock()
    if now - key_sent_at < 15 then return end
    if not cockpit_key then cockpit_key = new_key() end
    key_sent_at = now
    local ok, err = pcall(function()
        net.send_chat("-cockpitkey " .. cockpit_key, false)
    end)
    if ok then
        key_ready_at = now + 1.5
    else
        logmsg("could not register panel key: " .. tostring(err))
    end
end

-- What "Is this a Vector Strike server?" found out, for the server `name`.
local function fresh_server_check()
    -- api: the API this server answered on, when it is not cfg.api (the
    -- range's); range: true on the training range.
    return { name = nil, answer = nil, asking = false, retry_at = -1e9, api = nil, range = false }
end
local server_check = fresh_server_check()

local function forget_key()
    cockpit_key, key_ready_at, key_sent_at = nil, nil, -1e9
    server_check = fresh_server_check()
end

-- ── API client ───────────────────────────────────────────────────────

local function urlencode(s)
    return (string.gsub(tostring(s or ""), "([^%w%-%.%_%~])", function(c)
        return string.format("%%%02X", string.byte(c))
    end))
end

local pending = {}  -- request id -> callback(data, err, status)
local pending_raw = {}  -- id -> callback(result), for http.update

-- The key goes in an X-Cockpit-Key header, which stays out of proxy and access
-- logs. In the URL (`?ckey=`) only when the DLL is too old to send headers,
-- or this server's bfdb is too old to read them (see api_call).
local key_in_query = not (http and http.headers)

-- `params.instance` / `params.server` replace the one this adds itself.
local function api_url(path, params, authed, root)
    local parts = { (tostring(root or server_check.api or cfg.api):gsub("/+$", "")), path }
    local sep = "?"
    local function add(k, v)
        if v == nil then return end
        parts[#parts + 1] = sep .. k .. "=" .. urlencode(v)
        sep = "&"
    end
    if authed then
        local ok, id = pcall(net.get_my_player_id)
        add("playerid", ok and id or nil)
        if key_in_query then add("ckey", cockpit_key) end
    end
    if params and (params.instance or params.server) then
        -- named by the caller: added with the other params below
    elseif cfg.instance then
        add("instance", cfg.instance)
    else
        add("server", server_name())
    end
    add("plugin", BFCOCKPIT_VERSION)
    for k, v in pairs(params or {}) do add(k, v) end
    return table.concat(parts)
end

-- cb(data, err, status): data is the decoded JSON on a 2xx, otherwise err is
-- a sentence fit to show the player.
local function api_call(method, path, params, body, authed, cb, root)
    if not http then
        cb(nil, "bfcockpit_net.dll is missing -- re-run the Vector Strike installer", 0)
        return
    end
    local json = nil
    if body ~= nil then
        local ok, s = pcall(net.lua2json, body)
        if not ok then cb(nil, "could not encode request: " .. tostring(s), 0) return end
        json = s
    end
    local url = api_url(path, params, authed, root)
    if cfg.debug then logmsg(method .. " " .. url:gsub("ckey=[^&]*", "ckey=<hidden>")) end
    local headers = nil
    if authed and cockpit_key and http.headers then
        headers = { ["X-Cockpit-Key"] = cockpit_key }
        if not key_in_query then
            -- A bfdb from before the header answers a call whose key it can't
            -- see "this cockpit overlay is out of date (no key)": quote the
            -- key in the URL from then on.
            local inner = cb
            cb = function(data, e, status)
                if status == 401 and not key_in_query and tostring(e):find("(no key)", 1, true) then
                    key_in_query = true
                    logmsg("this server's bfdb does not read X-Cockpit-Key yet -- sending the key in the URL")
                end
                inner(data, e, status)
            end
        end
    end
    local id, err = http.request(method, url, json, 15, headers)
    if not id then
        cb(nil, "request failed: " .. tostring(err), 0)
        return
    end
    pending[id] = cb
end

local function deliver(r)
    local raw = pending_raw[r.id]
    if raw then
        pending_raw[r.id] = nil
        raw(r)
        return
    end
    local cb = pending[r.id]
    pending[r.id] = nil
    if not cb then return end
    if r.status == 0 then
        cb(nil, "can't reach the campaign server (" .. tostring(r.error) .. ")", 0)
        return
    end
    local data = nil
    if r.body and r.body ~= "" then
        local ok, decoded = pcall(net.json2lua, r.body)
        if ok then data = decoded end
    end
    if r.status >= 200 and r.status < 300 then
        if data == nil and type(r.body) == 'string' and r.body:match("^%s*<") then
            -- A bfdb without this route answers it with the dashboard's web
            -- page (200, HTML) rather than a 404: the same thing to the panel.
            cb(nil, "not supported by this server yet", 404)
        else
            cb(data, nil, r.status)
        end
    elseif r.status == 404 and type(data) ~= 'table' then
        -- A route this server's bfdb does not have yet (an older deploy).
        cb(nil, "not supported by this server yet", 404)
    else
        local msg = type(data) == 'table' and data.error or nil
        cb(nil, msg and tostring(msg) or ("server answered HTTP " .. r.status), r.status)
    end
end

local function pump_network()
    if not http then return end
    local ok, done = pcall(http.poll)
    if not ok or type(done) ~= 'table' then return end
    for _, r in ipairs(done) do
        local ok2, err = pcall(deliver, r)
        if not ok2 then logmsg("response handler errored: " .. tostring(err)) end
    end
end

-- ── Is this a Vector Strike server? ──────────────────────────────────
-- Asked of the campaign API before the key goes out over chat, by the name
-- this DCS server advertises -- the name bfdb routes on (`dcs_server_name`):
--  1. /api/cockpit/plugin/version?instance=<name> answers 200 only when that
--     name is one of bfdb's instances (non-public ones too: the cockpit
--     routes are open to them), and 400 "unknown instance" otherwise.
--  2. Failing that, /api/instances: a bfdb with a single campaign that never
--     set its `dcs_server_name` routes every name to that campaign, and can't
--     tell its own server from any other. That one is taken at its word.
-- A pinned `instance` in the config is the player saying which server this
-- is, and skips the question. The answer holds until the next server.

local function server_answer(name, yes, why)
    if server_check.name ~= name then return end
    server_check.asking = false
    if yes == nil then
        -- no answer (network, server error): ask again shortly
        server_check.retry_at = os.clock() + 15
        logmsg("could not ask whether this is a Vector Strike server: " .. tostring(why))
        return
    end
    server_check.answer = yes
    server_check.retry_at = os.clock() + 60
    logmsg((yes and "server confirmed: " or "not sending the panel key: ") .. why)
    if yes then register_key() end
end

-- The campaign API did not know `name`: perhaps the training range's does.
local function ask_range(name, why)
    local root = cfg.range_api
    if type(root) ~= 'string' or root == "" then return server_answer(name, false, why) end
    api_call("GET", "/api/cockpit/plugin/version", { instance = name }, nil, false, function(_, err, status)
        if server_check.name ~= name then return end
        if status == 200 then
            server_check.api, server_check.range = root, true
            return server_answer(name, true, "the training range API knows " .. name)
        elseif status == 400 or status == 404 then
            return server_answer(name, false, why)
        end
        return server_answer(name, nil, err)
    end, root)
end

local function ask_about_server(name)
    server_check.asking = true
    api_call("GET", "/api/cockpit/plugin/version", { instance = name }, nil, false, function(_, err, status)
        if status == 200 then
            return server_answer(name, true, "the campaign API knows " .. name)
        elseif status ~= 400 then
            return server_answer(name, nil, err)
        end
        -- `?server=<name>` rides along (api_url): a bfdb with several
        -- instances turns an unknown one away with 400 here as well.
        api_call("GET", "/api/instances", nil, nil, false, function(data, err2, status2)
            if status2 == 400 then
                return ask_range(name, name .. " is not a server the campaign API knows")
            elseif type(data) ~= 'table' then
                return server_answer(name, nil, err2)
            end
            local rows = type(data.instances) == 'table' and data.instances or {}
            local unnamed = #rows == 1 and type(rows[1]) == 'table'
                and not (type(rows[1].dcs_server_name) == 'string' and rows[1].dcs_server_name ~= "")
            if unnamed then
                server_answer(name, true, "the campaign API has one campaign and no server names")
            else
                ask_range(name, name .. " is not a server the campaign API knows")
            end
        end)
    end)
end

-- true once this server is confirmed; otherwise starts (or waits on) the
-- question and returns false.
server_confirmed = function()
    if cfg.instance then return true end
    local name = server_name()
    if not name then return false end
    if server_check.name ~= name then
        server_check = fresh_server_check()
        server_check.name = name
    end
    if server_check.answer == true then return true end
    if not server_check.asking and os.clock() >= server_check.retry_at then
        ask_about_server(name)
    end
    return false
end

-- What the panel says on a server that is not confirmed, or nil.
local function server_refused()
    if server_check.range and not cfg.instance then
        return "This is the Vector Strike training range. The panel's campaign features (F10 menu, cargo, "
            .. "EWR) are not on the range; the air-refuelling lights are, behind any tanker."
    end
    if cfg.instance or server_check.answer ~= false then return nil end
    return "The campaign API does not know this server (" .. tostring(server_check.name) .. "), so the panel "
        .. "stays off here and does not send its key. If this is a Vector Strike server, set "
        .. "instance = \"<id>\" in Saved Games\\DCS\\Config\\BFCockpit.lua."
end

-- ── Formatting ───────────────────────────────────────────────────────

local function ddm(v, pos, neg, width)
    local hemi = v >= 0 and pos or neg
    v = math.abs(v)
    local d = math.floor(v)
    local m = (v - d) * 60
    return string.format("%s %0" .. width .. "d°%06.3f'", hemi, d, m)
end

-- A JSON field that is really there. Absent Option<> fields arrive as JSON
-- null, and how net.json2lua spells null is not documented -- so test for
-- what a value is rather than for nil.
local function present(v)
    return type(v) == 'string' or type(v) == 'number'
end

local function list(v)
    return type(v) == 'table' and v or {}
end

local function vparts(v)
    local t = {}
    for n in tostring(v):gmatch("%d+") do t[#t + 1] = tonumber(n) end
    return t
end

local function is_newer(a, b)
    local x, y = vparts(a), vparts(b)
    for i = 1, math.max(#x, #y) do
        local p, q = x[i] or 0, y[i] or 0
        if p ~= q then return p > q end
    end
    return false
end

-- Break text into lines that fit `width_px`. dxgui statics clip rather than
-- wrap reliably, and how wide a line may be is a guess either way, so this
-- errs short: DejaVu Sans Condensed averages a little over half its size.
local function wrap(text, width_px, font_px)
    local per_line = math.max(12, math.floor(width_px / ((font_px or px(FONT_PX)) * (settings.text_scale or 1) * 0.55)))
    local out = {}
    for para in (tostring(text or "") .. "\n"):gmatch("(.-)\r?\n") do
        if para == "" then
            out[#out + 1] = ""
        else
            local line = ""
            for word in para:gmatch("%S+") do
                if line == "" then
                    line = word
                elseif #line + 1 + #word <= per_line then
                    line = line .. " " .. word
                else
                    out[#out + 1] = line
                    line = word
                end
                while #line > per_line do
                    out[#out + 1] = line:sub(1, per_line)
                    line = line:sub(per_line + 1)
                end
            end
            out[#out + 1] = line
        end
    end
    while #out > 0 and out[#out] == "" do table.remove(out) end
    return out
end

local function clock_hms(rfc3339)
    return tostring(rfc3339 or ""):match("T(%d%d:%d%d:%d%d)") or ""
end

-- ── Panel state ──────────────────────────────────────────────────────

-- `fetch` is what each tab keeps fresh while it is showing, and how often.
local TABS = {
    { id = "menu",   label = "MENU",   fetch = { "menu", "status" }, every = 5 },
    { id = "cargo",  label = "CARGO",  fetch = { "cargo", "menu" }, every = 5 },
    { id = "status", label = "STATUS", fetch = { "status" },        every = 3 },
    -- the dashboard fetches for itself (dash_api.tick); "status" is only for
    -- the player's own position on its map
    { id = "dash",   label = "DASH",   fetch = { "status" },        every = 5 },
    { id = "ewr",    label = "EWR",    fetch = { "ewr" },           every = 5 },
    -- "status" for your own position, to put the JTACs in range order
    { id = "jtac",   label = "JTAC",   fetch = { "jtac", "status" }, every = 5 },
    -- your line of the ATO rides on the context reply ("status"); the tab
    -- is there only while you are on a flight (state.ato_tab)
    { id = "ato",    label = "ATO",    fetch = { "status" },        every = 5, when = "ato_tab" },
    { id = "log",    label = "LOG",    fetch = {},                  every = 30 },
    -- the wiki fetches for itself (wiki_api.tick): it needs no key
    { id = "wiki",   label = "WIKI",   fetch = {},                  every = 60 },
    { id = "wheel",  label = "WHEEL",  fetch = { "menu", "status" }, every = 5 },
    -- carrier deck handling runs on its own (deck_api.tick), key or not;
    -- the tab is there only while state.deck_tab says you're on a carrier
    { id = "deck",   label = "DECK",   fetch = {},                  every = 60, when = "deck_tab" },
}

-- How often the message feed is read while the panel is open.
local FEED_EVERY = 3
local FEED_KEEP = 150

local state = {
    tab = "menu",
    menu = nil,          -- last menu, an array of {path, name, command, order}
    here = {},           -- path of the submenu being shown
    cargo = nil,         -- last /cargo
    cargo_cat = nil,     -- deployable category being shown, nil = overview
    status = nil,        -- last /context
    ewr = nil,           -- last report text
    ewr_mode = "enemy",  -- "enemy" | "friendly" | "intel"
    ewr_radius = nil,    -- threat radius the engine last confirmed ("20 nm", "automatic")
    jtac = nil,          -- last /jtac: { side, jtacs, me }
    want_here = nil,     -- { path, until } -- a submenu MENU should open once it exists
    feed = {},           -- messages, oldest first
    feed_next = 0,
    feed_off = false,    -- this server has no /messages yet
    unread = 0,          -- "you" messages not yet seen on the LOG tab
    answer = nil,        -- { text, at } -- what the last action was told
    errors = {},         -- fetch name -> message from its last attempt, or nil
    inflight = {},       -- fetch name -> true while out
    next_fetch = 0,
    next_feed = 0,
    note = nil,          -- { text, bad } shown in the status line
    update = nil,        -- newer plugin version, if the server has one
    checked_version = false,
    deck_tab = false,    -- on a carrier: the DECK tab shows
    ato_tab = false,     -- on a flight in the ATO: the ATO tab shows
}

local window
local visible = false
local geometry_dirty = false
local w_tabs, w_tools = {}, {}
local w_back, w_crumb, w_pane, w_status
local w_emblem               -- the Vector Strike emblem, bottom left
local w_ewr = {}             -- mode buttons on the EWR tab
local pool = { buttons = {}, texts = {}, pics = {} }
local pool_actions = {}      -- button index -> function for its current row
local render                 -- forward
local render_wheel           -- forward
-- What the WIKI tab (see "Wiki") gives the rest of the panel: crumb, back,
-- create, layout, tick, ... -- one table, for Lua 5.1's 200 locals.
local wiki_api = {}
-- The same for the DASH tab (see "Dashboard").
local dash_api = {}
local create_wheel, destroy_wheel, wheel_key_pressed  -- forward, see "Wheel"
local wheel_update, close_wheel  -- forward, see "Wheel"
local pin_index, toggle_pin   -- forward, see "Wheel"
-- The wheel's state; see "Wheel" below.
local wheel = { open = false, stack = {}, shown = {}, hl = nil }
-- Hotkeys registered on the window: name -> key string, and the function
-- each is bound to (kept, since removing a hotkey needs the same function).
local bound = {}
local hotkey_fns = {}

-- Refresh whichever of the panel and the wheel is up.
local function redraw()
    if visible and render then render() end
    if wheel.open and render_wheel then render_wheel() end
end

-- The status line: the outcome of the last thing the player did, for long
-- enough to read it, then back to the update notice or the version.
local NOTE_SECS = 8

local function paint_note()
    if w_status then
        local t = state.note and state.note.text
            or (state.update and state.updating == "downloading" and ("Downloading version " .. state.update .. "..."))
            or (state.update and state.updating == "waiting" and ("Version " .. state.update .. " is downloaded -- it installs when you close DCS"))
            or (state.update and not settings.auto_update and ("Version " .. state.update .. " is available -- turn on auto-update in Options > Special, or re-run the installer"))
            or (state.update and ("Version " .. state.update .. " is available -- re-run the Vector Strike installer"))
            or (net_mismatch and (net_mismatch .. " -- re-run the Vector Strike installer"))
            or ("Vector Strike " .. BFCOCKPIT_VERSION .. (bound.toggle and ("  ·  " .. bound.toggle:upper() .. " panel") or "")
                .. (bound.wheel and ("  ·  " .. bound.wheel:upper() .. " wheel") or ""))
        pcall(function()
            w_status:setText(t)
            w_status:setSkin((state.note and state.note.bad) and skins.bad
                or (state.update and skins.good) or (net_mismatch and skins.bad) or skins.status)
        end)
    end
end

local function set_note(text, bad)
    state.note = text and { text = text, bad = bad, expires = os.clock() + NOTE_SECS } or nil
    paint_note()
end

local function set_answer(text)
    state.answer = text and { text = text, at = os.date("%H:%M:%S"), clock = os.clock() } or nil
end

-- ── Fetching ─────────────────────────────────────────────────────────

local function tab_def(id)
    for _, t in ipairs(TABS) do if t.id == id then return t end end
end

-- A 401 means the engine does not know our key: a mission restart or an
-- engine reload forgets every key. Re-send it (rate-limited) and let the next
-- poll try again.
local function on_auth_error(status)
    if status == 401 then register_key() end
end

local fetchers = {}

fetchers.menu = function(done)
    api_call("GET", "/api/cockpit/menu", nil, nil, true, function(data, err, status)
        on_auth_error(status)
        if data then state.menu = data end
        done(err)
    end)
end

fetchers.cargo = function(done)
    api_call("GET", "/api/cockpit/cargo", nil, nil, true, function(data, err, status)
        on_auth_error(status)
        if data then state.cargo = data end
        done(err)
    end)
end

fetchers.status = function(done)
    api_call("GET", "/api/cockpit/context", nil, nil, true, function(data, err, status)
        on_auth_error(status)
        if data then
            state.status = data
            state.ato_tab = type(data) == 'table' and type(data.ato) == 'table'
        end
        done(err)
    end)
end

fetchers.ewr = function(done)
    local path, params = "/api/cockpit/ewr/report", { friendly = state.ewr_mode == "friendly" and "true" or "false" }
    if state.ewr_mode == "intel" then path, params = "/api/cockpit/ewr/intel", nil end
    local mode = state.ewr_mode
    api_call("GET", path, params, nil, true, function(data, err, status)
        on_auth_error(status)
        -- A reply for the mode we have since left is not this mode's picture.
        if data and mode == state.ewr_mode then state.ewr = tostring(data.report or "") end
        done(err)
    end)
end

fetchers.jtac = function(done)
    api_call("GET", "/api/cockpit/jtac", nil, nil, true, function(data, err, status)
        on_auth_error(status)
        if type(data) == 'table' then state.jtac = data end
        if status == 404 then err = "This server's campaign API has no JTAC list for the panel yet." end
        done(err)
    end)
end

local function fetch(name)
    if state.inflight[name] or not fetchers[name] then return end
    state.inflight[name] = true
    local ok, err = pcall(fetchers[name], function(e)
        state.inflight[name] = nil
        state.errors[name] = e
        redraw()
    end)
    if not ok then
        state.inflight[name] = nil
        logmsg("fetch " .. name .. " errored: " .. tostring(err))
    end
end

-- The message feed: every text message the server sent this player, so the
-- panel can show what F10 answered (crate counts, "you must land first").
local function fetch_feed()
    if state.feed_off or state.inflight.feed then return end
    state.inflight.feed = true
    api_call("GET", "/api/cockpit/messages", { since = tostring(state.feed_next) }, nil, true,
        function(data, err, status)
            state.inflight.feed = nil
            on_auth_error(status)
            if status == 404 then
                state.feed_off = true
                logmsg("this server has no message feed yet")
                return
            end
            if type(data) ~= 'table' then return end
            local first = state.feed_next == 0
            state.feed_next = tonumber(data.next) or state.feed_next
            local newest_you = nil
            for _, m in ipairs(list(data.messages)) do
                if type(m) == 'table' and present(m.text) then
                    state.feed[#state.feed + 1] = m
                    if m.scope == "you" then
                        newest_you = m
                        if not first and state.tab ~= "log" then state.unread = state.unread + 1 end
                    end
                end
            end
            while #state.feed > FEED_KEEP do table.remove(state.feed, 1) end
            -- Something the server said to us since we last looked, and not
            -- just the backlog from before the panel opened: show it where the
            -- player is looking.
            if newest_you and not first then
                set_answer(tostring(newest_you.text))
            end
            if visible and (newest_you or state.tab == "log") then render() end
        end)
end

local function refresh_now()
    state.next_fetch = 0
end

-- Auto-update (on unless turned off in Options -> Special): fetch the
-- installer for the version the server has and start it hidden. It waits
-- for DCS to close, installs into this profile and exits, so the next start
-- is the new version. Once per session; a failure leaves the manual notice.
local function maybe_auto_update()
    if not state.update or state.updating or not settings.auto_update then return end
    if not (http and http.update) then return end
    local id, err = http.update(state.update, lfs.writedir())
    if not id then
        logmsg("auto-update not started: " .. tostring(err))
        state.updating = "failed"
        return
    end
    state.updating = "downloading"
    logmsg("auto-update: fetching " .. state.update)
    pending_raw[id] = function(r)
        if r.status == 200 then
            state.updating = "waiting"
            logmsg("auto-update: " .. state.update .. " " .. tostring(r.body))
        else
            state.updating = "failed"
            logmsg("auto-update failed: " .. tostring(r.error))
        end
        paint_note()
    end
    paint_note()
end

local function check_version()
    if state.checked_version then return end
    state.checked_version = true
    api_call("GET", "/api/cockpit/plugin/version", nil, nil, false, function(data)
        if type(data) == 'table' and data.version and is_newer(data.version, BFCOCKPIT_VERSION) then
            state.update = tostring(data.version)
            logmsg("server has plugin " .. state.update .. ", this is " .. BFCOCKPIT_VERSION)
            maybe_auto_update()
            paint_note()
        end
    end)
end

-- Click an F10 item. The reply is what the handler told the player -- the
-- same text F10 shows in the top right -- and it goes in the answer box.
local function invoke(path)
    set_note("Working...", false)
    api_call("POST", "/api/cockpit/menu/invoke", nil, { path = path }, true, function(data, err, status)
        on_auth_error(status)
        if err then
            set_note(err, true)
            set_answer(err)
        else
            local msg = type(data) == 'table' and present(data.message) and tostring(data.message) or ""
            -- An older engine answers a bare "ok"; its real answer then
            -- arrives through the feed a moment later.
            if msg ~= "" and msg ~= "ok" then set_answer(msg) end
            set_note(nil)
        end
        -- Acting usually changes things: pick the new state up at once, and
        -- read the feed straight away for anything the click set off.
        refresh_now()
        state.next_feed = 0
        redraw()
    end)
end

-- A command in the F10 menu by its label (first match), for the CARGO tab's
-- quick actions -- they are the same F10 commands, not reimplementations.
local function find_command(name)
    for _, it in ipairs(list(state.menu)) do
        if type(it) == 'table' and it.command and it.name == name and type(it.path) == 'table' then
            return it.path
        end
    end
end

local function ewr_post(path, body, what)
    set_note("Working...", false)
    api_call("POST", path, nil, body, true, function(data, err, status)
        on_auth_error(status)
        if err then set_note(err, true) return end
        local said = type(data) == 'table' and (data.state or data.units or data.radius) or nil
        if type(data) == 'table' and present(data.radius) then state.ewr_radius = tostring(data.radius) end
        set_note(what .. (present(said) and (": " .. tostring(said)) or ""), false)
        refresh_now()
    end)
end

-- ── Layout ───────────────────────────────────────────────────────────

local function screen_size()
    local ok, w, h = pcall(dxgui.GetScreenSize)
    if ok and type(w) == 'number' and type(h) == 'number' and w > 0 and h > 0 then
        return w, h
    end
    return 1920, 1080
end

-- In VR a fixed corner is often outside the comfortable field of view, so
-- default to a large centred panel; in 2D keep it modest.
local function default_geometry()
    local sw, sh = screen_size()
    local w, h
    if settings.vr then
        w = math.floor(math.min(sw * 0.5, px(600)))
        h = math.floor(math.min(sh * 0.65, px(660)))
    else
        w = math.floor(math.min(sw * 0.35, px(600)))
        h = math.floor(math.min(sh * 0.6, px(640)))
    end
    return math.floor((sw - w) / 2), math.floor((sh - h) / 2), w, h
end

-- Clamped back on-screen: a remembered position from a different monitor
-- setup must not strand the window somewhere it cannot be reached.
local function geometry()
    local dx, dy, dw, dh = default_geometry()
    local g = cfg.window or {}
    local sw, sh = screen_size()
    -- A size remembered at another Panel size grows or shrinks with it, so
    -- picking 70% makes the window smaller too, not just what is in it.
    local gw, gh, gs = tonumber(g.w), tonumber(g.h), tonumber(g.scale)
    if gw and gh and gs and gs > 0 and math.abs(gs - settings.scale) > 0.001 then
        gw, gh = math.floor(gw * settings.scale / gs + 0.5), math.floor(gh * settings.scale / gs + 0.5)
    end
    -- 580 (520 with eight tabs, 500 with seven): the narrowest the nine tabs
    -- fit at (bfcockpit/tools/luatest.lua checks it)
    local w = math.max(px(580), math.min(gw or dw, sw))
    local h = math.max(px(300), math.min(gh or dh, sh))
    local x = math.max(0, math.min(tonumber(g.x) or dx, sw - w))
    local y = math.max(0, math.min(tonumber(g.y) or dy, sh - h))
    return x, y, w, h
end

-- The client area, below the header. Children are positioned inside it.
local function client_size()
    local ok, w, h = pcall(function() return window:getClientRectSize() end)
    if ok and type(w) == 'number' and type(h) == 'number' and w > 0 then return w, h end
    local _, _, ww, wh = window:getBounds()
    return ww, wh - px(24)
end

local PAD = 8

-- Roughly how many ems wide an upper-case label is in the bold tab font.
local function label_em(s)
    local em = 0
    for c in tostring(s):gmatch(".") do
        em = em + (((c == "W" or c == "M") and 0.95) or ((c == "I" or c == " ") and 0.42)
            or (c:match("%d") and 0.63) or 0.7)
    end
    return em
end

-- bflib pages every long F10 list: nine entries, then a "More >>" submenu
-- holding the next nine, and so on down. The radio menu needs that; a panel
-- that scrolls and a wheel with its own MORE slot don't, so both show the
-- whole chain as one list. Paths keep their "More >>" segments -- they are
-- what the server needs to find the item -- but the player never sees one.
local MORE = "More >>"

-- `path` as the player should read it: without the "More >>" pages.
local function crumb_of(path)
    local out = {}
    for _, p in ipairs(path) do
        if p ~= MORE then out[#out + 1] = p end
    end
    return out
end

local function menu_crumb()
    local c = crumb_of(state.here)
    return "F10 > " .. (#c > 0 and table.concat(c, " > ") or "Other")
end

-- Drop "More >>" pages from the end of state.here: the level they belong to
-- already shows everything on them.
local function trim_more()
    while #state.here > 0 and state.here[#state.here] == MORE do
        table.remove(state.here)
    end
end

-- The root openers ("Actions>>", "Ground Forces>>", "JTAC>>") build their
-- menu when clicked: "Actions>>" makes "Actions". The menu to step into once
-- it shows up, or nil.
-- A menu's own "Refresh this menu" (Actions, Ground Forces) takes the menu
-- down and builds it again, so the panel loses it for a moment and climbs
-- to the root; step back into it the same way.
local REFRESH = "Refresh this menu"
local function opened_by(path, label)
    if tostring(label) == REFRESH and #path >= 2 then return path[1] end
    if #path ~= 1 then return nil end
    local name = tostring(label):match("^(.-)%s*>>$")
    if name and name ~= "" then return name end
    return nil
end

local function show_only(widgets, on)
    for _, w in pairs(widgets) do w:setVisible(on) end
end

local function layout()
    if not window or not visible then return end
    local cw, ch = client_size()
    local pad, row, gap = px(PAD), px(26), px(4)

    -- Toolbar: opacity and close on the right, tabs share what is left.
    local small = px(26)
    local rx = cw - pad - small
    for i = #w_tools, 1, -1 do
        w_tools[i]:setBounds(rx, pad, small, row)
        rx = rx - small - gap
    end
    -- Each tab as wide as its label needs, out of what is left: eight fit
    -- the narrowest panel only because MENU, DASH, EWR, LOG and WIKI give way
    -- to STATUS and CARGO. The widths are a guess at the bold font's glyphs.
    -- A tab with `when` shows only while that state flag is set (or it is
    -- the tab being shown).
    local labels, units, shown = {}, 0, {}
    for i, t in ipairs(TABS) do
        labels[i] = t.id == "log" and state.unread > 0 and ("LOG " .. state.unread) or t.label
        shown[i] = not t.when or state[t.when] or state.tab == t.id
        if shown[i] then
            units = units + label_em(labels[i]) + 1.2
            shown.n = (shown.n or 0) + 1
        end
    end
    local per = math.max(1, (rx - pad) - gap * (shown.n or 1)) / units
    local x = pad
    for i, t in ipairs(TABS) do
        local b = w_tabs[t.id]
        if shown[i] then
            local tab_w = math.min(px(80), math.floor(per * (label_em(labels[i]) + 1.2)))
            b:setBounds(x, pad, tab_w, row)
            b:setSkin(state.tab == t.id and skins.tab_on or skins.tool)
            b:setText(labels[i])
            b:setVisible(true)
            x = x + tab_w + gap
        else
            b:setVisible(false)
            b:setBounds(0, 0, 0, 0)
        end
    end

    -- Second row, per tab.
    local y2 = pad + row + px(6)
    local top = y2
    -- the wiki site brings its own navigation and search
    local wiki_site = state.tab == "wiki" and wiki_api.web_wanted and wiki_api.web_wanted()
    local crumb = (state.tab == "menu") or (state.tab == "cargo" and state.cargo_cat ~= nil)
        or (state.tab == "wiki" and not wiki_site)
    w_back:setVisible(crumb)
    w_crumb:setVisible(crumb)
    show_only(w_ewr, state.tab == "ewr")

    if crumb then
        w_back:setBounds(pad, y2, px(64), row)
        w_crumb:setBounds(pad + px(72), y2, cw - pad * 2 - px(72), row)
        if state.tab == "menu" then
            w_back:setEnabled(#state.here > 0)
            w_crumb:setText(menu_crumb())
        elseif state.tab == "wiki" then
            w_back:setEnabled(wiki_api.can_back and wiki_api.can_back() or false)
            w_crumb:setText(wiki_api.crumb and wiki_api.crumb() or "WIKI")
        else
            w_back:setEnabled(true)
            w_crumb:setText("CARGO > " .. tostring(state.cargo_cat))
        end
        top = y2 + row + px(6)
    elseif state.tab == "ewr" then
        local bw = math.floor((cw - pad * 2 - gap * 2) / 3)
        local modes = { "enemy", "friendly", "intel" }
        for i, m in ipairs(modes) do
            w_ewr[m]:setBounds(pad + (i - 1) * (bw + gap), y2, bw, row)
            w_ewr[m]:setSkin(state.ewr_mode == m and skins.tab_on or skins.tool)
        end
        top = y2 + row + px(6)
    end
    -- The wiki's search box, on a row of its own under the crumb.
    if wiki_api.widgets then show_only(wiki_api.widgets(), state.tab == "wiki" and not wiki_site) end
    if state.tab == "wiki" and not wiki_site and wiki_api.layout then top = top + wiki_api.layout(pad, top, cw, row, gap) end

    local status_h = px(20)
    local em = w_emblem and px(22) or 0
    if w_emblem then w_emblem:setBounds(pad, ch - pad - status_h, em, status_h) end
    w_status:setBounds(pad + em, ch - pad - status_h, cw - pad * 2 - em, status_h)
    w_pane:setBounds(pad, top, cw - pad * 2, math.max(px(40), ch - pad - status_h - px(4) - top))
    -- On the DASH and WIKI tabs a browser takes the pane's place.
    if dash_api.place then dash_api.place(pad, top, cw - pad * 2, math.max(px(40), ch - pad - status_h - px(4) - top)) end
end

-- ── Content rows ─────────────────────────────────────────────────────
-- The scrolling content is a list of rows drawn from two pools of widgets
-- that grow as needed and are never destroyed: dxgui keeps every callback in
-- a module-level table, so rebuilding rows on every poll would leak, and
-- reusing them also avoids any flicker.

local function pooled_button(i)
    local b = pool.buttons[i]
    if b then return b end
    b = Button.new("")
    b:setSkin(skins.row)
    b:addMouseUpCallback(function()
        local fn = pool_actions[i]
        if fn then
            local ok, err = pcall(fn)
            if not ok then logmsg("row action errored: " .. tostring(err)) end
        end
    end)
    w_pane:insertWidget(b)
    pool.buttons[i] = b
    return b
end

local pic_row_cache = {}

local function pooled_pic(i)
    local t = pool.pics[i]
    if t then return t end
    t = Static.new("")
    w_pane:insertWidget(t)
    pool.pics[i] = t
    return t
end

-- A picture skin for a panel row: an icon tinted the panel's text colour.
local function row_pic_skin(file, w, h)
    local key = file .. w .. h
    local s = pic_row_cache[key]
    if not s then
        s = deep_copy(Skin.staticSkin())
        for _, st in pairs(s.skinData.states) do
            for i in pairs(st) do
                st[i].picture = { file = file, color = C.text, horzAlign = { type = "middle", offset = 0 },
                                  vertAlign = { type = "middle", offset = 0 }, size = { horz = w, vert = w }, userTexSampler = 0 }
            end
        end
        pic_row_cache[key] = s
    end
    return s
end

local function pooled_text(i)
    local t = pool.texts[i]
    if t then return t end
    t = Static.new("")
    t:setSkin(skins.text)
    w_pane:insertWidget(t)
    pool.texts[i] = t
    return t
end

-- The usable width of a content row, for the renderers' wrapping.
local function content_width()
    local pw = select(1, w_pane:getSize())
    -- Leave room for the scroll bar the skin draws on the right.
    return pw - px(38)
end

-- rows: each { text=, skin=, button=bool, action=fn, enabled=bool,
--              x=, w=, h=, same_line=bool, mono=bool }
-- `x`/`w` place a row inside the line (for side-by-side buttons);
-- `same_line` puts it on the previous row's line; `dy` moves it down inside
-- its line without making the line taller (the DASH map's "you" marker).
local function draw_rows(rows)
    local width = content_width()
    local button_h, text_h, mono_h, gap = px(26), px(19), px(16), px(3)
    local y, nb, nt, np = px(4), 0, 0, 0
    local line_h = 0
    for _, r in ipairs(rows) do
        local h = r.h or (r.button and button_h) or (r.mono and mono_h) or text_h
        if r.same_line then
            line_h = math.max(line_h, h)
        else
            y = y + line_h
            line_h = h + gap
        end
        local x = px(4) + (r.x or 0)
        local w = r.w or (width - (r.x or 0))
        local ry = y + (r.dy or 0)
        if r.pic then
            np = np + 1
            local pc = pooled_pic(np)
            pc:setSkin(r.pic_skin or row_pic_skin(r.pic, math.min(w, h) - px(2), h))
            pc:setBounds(x, ry, w, h)
            pc:setVisible(true)
        elseif r.button then
            nb = nb + 1
            local b = pooled_button(nb)
            b:setText(r.text or "")
            b:setSkin(r.skin or skins.row)
            b:setBounds(x, ry, w, h)
            b:setEnabled(r.enabled ~= false)
            b:setVisible(true)
            pool_actions[nb] = r.action
        else
            nt = nt + 1
            local t = pooled_text(nt)
            t:setText(r.text or "")
            t:setSkin(r.skin or skins.text)
            t:setBounds(x, ry, w, h)
            t:setVisible(true)
        end
    end
    for i = nb + 1, #pool.buttons do
        pool.buttons[i]:setVisible(false)
        pool.buttons[i]:setBounds(0, 0, 0, 0)
        pool_actions[i] = nil
    end
    for i = nt + 1, #pool.texts do
        pool.texts[i]:setVisible(false)
        pool.texts[i]:setBounds(0, 0, 0, 0)
    end
    for i = np + 1, #pool.pics do
        pool.pics[i]:setVisible(false)
        pool.pics[i]:setBounds(0, 0, 0, 0)
    end
    pcall(function() w_pane:updateWidgetsBounds() end)
end

local function same_prefix(path, prefix)
    if #path ~= #prefix + 1 then return false end
    for i = 1, #prefix do
        if path[i] ~= prefix[i] then return false end
    end
    return true
end

local function submenu_exists(items, path)
    if #path == 0 then return true end
    for _, it in ipairs(items) do
        if not it.command and #it.path == #path then
            local all = true
            for i = 1, #path do
                if it.path[i] ~= path[i] then all = false break end
            end
            if all then return true end
        end
    end
    return false
end

local function copy_path(p)
    local out = {}
    for i, v in ipairs(p) do out[i] = v end
    return out
end

-- The items directly in `prefix`, its "More >>" pages folded in, in the
-- order F10 shows them. The page submenus themselves are left out.
local function menu_level(items, prefix)
    local out = {}
    local here = copy_path(prefix)
    while true do
        local more = false
        for _, it in ipairs(items) do
            if type(it) == 'table' and type(it.path) == 'table' and same_prefix(it.path, here) then
                if not it.command and it.path[#it.path] == MORE then
                    more = true
                else
                    out[#out + 1] = it
                end
            end
        end
        if not more then break end
        here[#here + 1] = MORE
    end
    return out
end

local function message_rows(text, skin)
    local rows = {}
    for _, line in ipairs(wrap(text, content_width())) do
        rows[#rows + 1] = { text = line, skin = skin or skins.label }
    end
    return rows
end

local function add_text(rows, text, skin)
    for _, line in ipairs(wrap(text, content_width())) do
        rows[#rows + 1] = { text = line, skin = skin or skins.text }
    end
end

-- The answer box: what the last click (or the server since) told the player.
local function add_answer(rows)
    local a = state.answer
    if not a then return end
    rows[#rows + 1] = { text = "  " .. a.at .. "  -- the server says:", skin = skins.label }
    for _, line in ipairs(wrap(a.text, content_width() - px(12))) do
        rows[#rows + 1] = { text = "  " .. line, skin = skins.answer }
    end
    rows[#rows + 1] = { text = "", h = px(6) }
end

local renderers = {}

renderers.menu = function()
    local items = state.menu
    if state.errors.menu and not items then return message_rows(state.errors.menu, skins.bad) end
    if not items then return message_rows("Reading your F10 menu...") end

    -- A submenu another tab asked for (the JTAC tab's button): open it as
    -- soon as it exists, which for one F10 expands on click is a refresh
    -- after the click.
    local want = state.want_here
    if want then
        if submenu_exists(items, want.path) then
            state.here, state.want_here = copy_path(want.path), nil
        elseif os.clock() > want.until_t then
            state.want_here = nil
        end
    end

    -- The submenu we were in can vanish under us (an objective flips, a
    -- crate is picked up). Climb until we are somewhere that exists.
    while #state.here > 0 and not submenu_exists(items, state.here) do
        table.remove(state.here)
    end
    trim_more()
    -- A root opener was clicked: step into the menu it built once it is here.
    -- Given a few seconds; an opener that failed must not yank the player
    -- somewhere later on.
    local open = state.open_after
    if open and os.clock() > open.until_t then
        state.open_after = nil
    elseif open and submenu_exists(items, { open.name }) then
        state.here = { open.name }
        state.open_after = nil
    end
    w_crumb:setText(menu_crumb())
    w_back:setEnabled(#state.here > 0)

    local rows = {}
    if state.errors.menu then add_text(rows, state.errors.menu, skins.bad) end
    add_answer(rows)
    local any = false
    for _, it in ipairs(menu_level(items, state.here)) do
        any = true
        local path = copy_path(it.path)
        if it.command then
            -- The star pins this command to the wheel for this airframe.
            local star_w = px(30)
            local label = tostring(it.name)
            rows[#rows + 1] = { button = true, text = "  " .. label, skin = skins.row,
                                w = content_width() - star_w - px(4),
                                action = function()
                                    local name = opened_by(path, label)
                                    state.open_after = name and { name = name, until_t = os.clock() + 15 } or nil
                                    invoke(path)
                                end }
            rows[#rows + 1] = { button = true, same_line = true, x = content_width() - star_w, w = star_w,
                                text = pin_index(path) and "★" or "☆", skin = skins.tool,
                                action = function()
                                    toggle_pin(path, label)
                                    render()
                                end }
        else
            rows[#rows + 1] = { button = true, text = "  " .. tostring(it.name) .. "  >", skin = skins.row_sub,
                                action = function()
                                    state.here = path
                                    render()
                                end }
        end
    end
    if not any then
        add_text(rows, #state.here > 0 and "This menu is empty." or "No F10 menu for this slot.", skins.label)
    end
    return rows
end

-- Deployables grouped by the first part of their menu path ("Air Defense",
-- "Logistics", ...), the way F10 groups them.
local function cargo_categories(c)
    local order, by = {}, {}
    for _, d in ipairs(list(c.deployables)) do
        if type(d) == 'table' then
            local cat = (type(d.path) == 'table' and #d.path > 1 and d.path[1]) or "Other"
            if not by[cat] then by[cat] = {}; order[#order + 1] = cat end
            table.insert(by[cat], d)
        end
    end
    return order, by
end

local function crate_rows(rows, cr, indent)
    if type(cr) ~= 'table' then return end
    local width = content_width()
    local req = tonumber(cr.required) or 1
    local spawn = type(cr.spawn) == 'table' and cr.spawn or nil
    local spawn_n = type(cr.spawn_n) == 'table' and cr.spawn_n or nil
    local btn_w = px(84)
    local all_w = px(96)
    local buttons_w = btn_w + ((spawn_n and req > 1 and req <= 9) and (all_w + px(4)) or 0)
    local label = string.format("%s%s  --  need %d%s", indent or "", tostring(cr.name), req,
        present(cr.weight_kg) and string.format(", %d kg each", tonumber(cr.weight_kg) or 0) or "")
    rows[#rows + 1] = { text = label, skin = skins.text, w = width - buttons_w - px(6) }
    local x = width - buttons_w
    rows[#rows + 1] = { button = true, same_line = true, x = x, w = btn_w, skin = skins.tool,
                        text = "SPAWN 1", enabled = spawn ~= nil,
                        action = spawn and function() invoke(copy_path(spawn)) end or nil }
    if spawn_n and req > 1 and req <= 9 then
        local p = copy_path(spawn_n)
        p[#p + 1] = tostring(req)
        rows[#rows + 1] = { button = true, same_line = true, x = x + btn_w + px(4), w = all_w, skin = skins.go,
                            text = "SPAWN ALL " .. req, action = function() invoke(p) end }
    end
    -- A base-supply crate says what it is loaded with: a split warehouse has
    -- one crate for fuel, one for air-to-air missiles, and so on.
    if present(cr.carries) then
        rows[#rows + 1] = { text = (indent or "") .. "    carries " .. tostring(cr.carries), skin = skins.label }
    end
end

renderers.cargo = function()
    local c = state.cargo
    if state.errors.cargo and not c then
        local rows = message_rows(state.errors.cargo, skins.bad)
        add_text(rows, "Use MENU > Cargo in the meantime -- every cargo command is there.", skins.label)
        return rows
    end
    if type(c) ~= 'table' then return message_rows("Reading your cargo...") end
    if not c.in_slot then return message_rows("Get in an aircraft to see what it can carry.") end

    local rows = {}
    if state.errors.cargo then add_text(rows, state.errors.cargo, skins.bad) end
    add_answer(rows)
    local width = content_width()

    -- One category of deployables, every crate with how many it needs.
    if state.cargo_cat then
        local _, by = cargo_categories(c)
        local deps = by[state.cargo_cat]
        if not deps then
            state.cargo_cat = nil
            return renderers.cargo()
        end
        for _, d in ipairs(deps) do
            local name = type(d.path) == 'table' and table.concat(d.path, " / ", math.min(2, #d.path)) or tostring(d.name)
            local cost = tonumber(d.cost) or 0
            rows[#rows + 1] = { text = name .. (cost > 0 and string.format("   (%d pts)", cost) or ""), skin = skins.head }
            local total = 0
            for _, cr in ipairs(list(d.crates)) do total = total + (tonumber(cr.required) or 0) end
            if total > 0 then
                rows[#rows + 1] = { text = string.format("Needs %d crate%s in all, unpacked together:", total, total == 1 and "" or "s"), skin = skins.label }
            end
            for _, cr in ipairs(list(d.crates)) do crate_rows(rows, cr, "  ") end
            if type(d.repair) == 'table' then
                rows[#rows + 1] = { text = "  Repair kit (fixes a damaged one):", skin = skins.label }
                crate_rows(rows, d.repair, "  ")
            end
            rows[#rows + 1] = { text = "", h = px(6) }
        end
        return rows
    end

    -- Overview: on board, nearby, quick actions, supply, categories.
    local carrying = list(c.carrying)
    local troops = list(c.troops)
    rows[#rows + 1] = { text = "ON BOARD", skin = skins.head }
    local cap = present(c.crate_slots) and (" / " .. tostring(c.crate_slots)) or ""
    local tcap = present(c.troop_slots) and (" / " .. tostring(c.troop_slots)) or ""
    rows[#rows + 1] = { text = string.format("Crates %d%s    Troops %d%s", #carrying, cap, #troops, tcap), skin = skins.text }
    for _, n in ipairs(carrying) do rows[#rows + 1] = { text = "  • " .. tostring(n), skin = skins.text } end
    for _, n in ipairs(troops) do rows[#rows + 1] = { text = "  • " .. tostring(n) .. " (troops)", skin = skins.text } end

    rows[#rows + 1] = { text = "", h = px(4) }
    rows[#rows + 1] = { text = "NEARBY CRATES", skin = skins.head }
    local nearby = list(c.nearby)
    if #nearby == 0 then
        rows[#rows + 1] = { text = "None close enough to load or unpack.", skin = skins.label }
    end
    for _, n in ipairs(nearby) do
        rows[#rows + 1] = { text = string.format("  %s  --  %d m, bearing %03d°", tostring(n.name),
            tonumber(n.distance_m) or 0, tonumber(n.bearing_deg) or 0), skin = skins.text }
    end

    -- The F10 cargo commands this slot has, two to a line.
    local actions = {
        "Unpack Nearby Crate(s)", "Load Nearby Crate", "Unload Crate",
        "List Cargo", "List Nearby Crates", "Destroy Nearby Crate",
    }
    local half = math.floor((width - px(4)) / 2)
    local col = 0
    for _, name in ipairs(actions) do
        local path = find_command(name)
        if path then
            rows[#rows + 1] = { button = true, same_line = col == 1, x = col * (half + px(4)), w = half,
                                skin = skins.tool, text = name:upper(),
                                action = function() invoke(copy_path(path)) end }
            col = 1 - col
        end
    end

    local supply = list(c.supply)
    if #supply > 0 then
        rows[#rows + 1] = { text = "", h = px(4) }
        rows[#rows + 1] = { text = "BASE SUPPLY", skin = skins.head }
        for _, cr in ipairs(supply) do crate_rows(rows, cr, "") end
    end

    local order, by = cargo_categories(c)
    if #order > 0 then
        rows[#rows + 1] = { text = "", h = px(4) }
        rows[#rows + 1] = { text = "BUILD SOMETHING -- pick a category", skin = skins.head }
        for _, cat in ipairs(order) do
            local n = #by[cat]
            rows[#rows + 1] = { button = true, skin = skins.row_sub,
                                text = string.format("  %s   (%d)  >", cat, n),
                                action = function()
                                    state.cargo_cat = cat
                                    render()
                                end }
        end
    end
    return rows
end

renderers.status = function()
    local s = state.status
    if state.errors.status and not s then return message_rows(state.errors.status, skins.bad) end
    if type(s) ~= 'table' then return message_rows("Reading your status...") end

    local rows = {}
    local lw = px(110)
    local function kv(k, v, vskin)
        rows[#rows + 1] = { text = k, skin = skins.label, w = lw }
        rows[#rows + 1] = { text = tostring(v), skin = vskin or skins.text, x = lw, same_line = true }
    end
    local side = tostring(s.side or "")
    rows[#rows + 1] = { text = tostring(s.name or "?"), skin = skins.head }
    kv("Coalition", side:upper(), side == "blue" and skins.blue or (side == "red" and skins.red or skins.text))
    kv("Points", s.points or 0)
    if type(s.lives) == 'table' and #s.lives > 0 then
        local parts = {}
        for _, l in ipairs(s.lives) do
            if type(l) == 'table' then parts[#parts + 1] = tostring(l[1]) .. " " .. tostring(l[2]) end
        end
        kv("Lives", table.concat(parts, ", "))
    end
    kv("Crates", s.crates or 0)

    local slot = s.slot
    if type(slot) ~= 'table' then
        rows[#rows + 1] = { text = "" }
        rows[#rows + 1] = { text = "Not in an aircraft -- pick a slot to see more.", skin = skins.label }
        return rows
    end
    rows[#rows + 1] = { text = "" }
    rows[#rows + 1] = { text = tostring(slot.airframe or "?") .. "  " .. tostring(slot.unit_name or ""), skin = skins.head }
    kv("Position", ddm(tonumber(slot.lat) or 0, "N", "S", 2) .. "  " .. ddm(tonumber(slot.lon) or 0, "E", "W", 3))
    kv("Altitude", string.format("%d ft", tonumber(slot.alt_ft) or 0))
    kv("Heading", string.format("%03d°  %d kts", tonumber(slot.heading_deg) or 0, tonumber(slot.speed_kts) or 0))
    kv("State", slot.in_air and "Airborne" or "On the ground")
    if present(slot.home_objective) then kv("Home", slot.home_objective) end
    if present(slot.at_objective) then kv("At", slot.at_objective) end
    local n = slot.nearest
    if type(n) == 'table' then
        local owner = tostring(n.owner or "")
        kv("Nearest", string.format("%s (%s) %.1f nm @ %03d°", tostring(n.name), owner,
            (tonumber(n.distance_m) or 0) / 1852, tonumber(n.bearing_deg) or 0),
            owner == "blue" and skins.blue or (owner == "red" and skins.red or skins.text))
    end
    local hold = tonumber(slot.takeoff_ok_in_secs)
    if hold and hold > 0 then
        kv("Takeoff in", string.format("%d:%02d", math.floor(hold / 60), hold % 60), skins.bad)
    end
    if state.errors.status then
        rows[#rows + 1] = { text = "" }
        add_text(rows, state.errors.status, skins.bad)
    end
    return rows
end

renderers.ewr = function()
    local rows = {}
    -- EWR settings: the same switches as F10's EWR menu.
    local width = content_width()
    local third = math.floor((width - px(8)) / 3)
    rows[#rows + 1] = { button = true, x = 0, w = third, skin = skins.tool, text = "EWR CALLS ON/OFF",
                        action = function() ewr_post("/api/cockpit/ewr/toggle", {}, "EWR calls") end }
    rows[#rows + 1] = { button = true, same_line = true, x = third + px(4), w = third, skin = skins.tool, text = "IMPERIAL",
                        action = function() ewr_post("/api/cockpit/ewr/units", { imperial = true }, "EWR units") end }
    rows[#rows + 1] = { button = true, same_line = true, x = (third + px(4)) * 2, w = third, skin = skins.tool, text = "METRIC",
                        action = function() ewr_post("/api/cockpit/ewr/units", { imperial = false }, "EWR units") end }
    -- Threat radius: unprompted EWR text and GCI voice calls only cover
    -- hostile air inside it. Each press steps to the next value.
    local radius = state.ewr_radius or "?"
    rows[#rows + 1] = { button = true, x = 0, w = width, skin = skins.tool,
                        text = "THREAT RADIUS: " .. string.upper(radius) .. "  (NEXT)",
                        action = function()
                            local steps = { automatic = 10, ["10 nm"] = 20, ["20 nm"] = 30, ["30 nm"] = 40, ["40 nm"] = 60 }
                            ewr_post("/api/cockpit/ewr/radius", { nm = steps[radius] or 0 }, "Threat radius")
                        end }
    rows[#rows + 1] = { text = "", h = px(4) }

    if state.errors.ewr and not state.ewr then
        add_text(rows, state.errors.ewr, skins.bad)
        return rows
    end
    if not state.ewr then
        add_text(rows, state.ewr_mode == "intel" and "Asking for ground intel..." or "Asking the EWR network...", skins.label)
        return rows
    end
    if state.errors.ewr then add_text(rows, state.errors.ewr, skins.bad) end
    local text = state.ewr ~= "" and state.ewr
        or (state.ewr_mode == "intel" and "No ground intel." or "Nothing on the scope.")
    for line in (text .. "\n"):gmatch("(.-)\r?\n") do
        rows[#rows + 1] = { text = line, skin = skins.mono, mono = true }
    end
    return rows
end

-- ── JTAC ──
-- Your side's JTACs from /api/cockpit/jtac (the engine's close-air-support
-- picture, the one the voice controller reads): where each is, its laser
-- code, what it is lasing or looking at, and the air defences near its
-- target. Nearest first when your own position is known.
--
-- Each JTAC has the everyday orders as buttons (shift, auto, IR pointer,
-- smoke, 9-line) and the contacts it sees as a list: click one in laser
-- range and it lases that one. They go to /api/cockpit/jtac/command, which
-- the engine runs as your own `-jtac <id> <cmd>`, so the answer also comes
-- up in chat. Laser codes, artillery, bombers and drone moves stay in F10
-- (JTAC > location > JTAC), which the button at the top opens.

-- Contacts listed per JTAC; the rest are counted.
local JTAC_UNITS_SHOWN = 10

local JTAC_MENU = { "JTAC" }
local JTAC_EXPAND = { "JTAC>>" }  -- the F10 entry before it is first opened

-- Metres and true bearing from (lat1, lon1) to (lat2, lon2).
local function range_bearing(lat1, lon1, lat2, lon2)
    local r = math.rad
    local p1, p2, dl = r(lat1), r(lat2), r(lon2 - lon1)
    local a = math.sin((p2 - p1) / 2) ^ 2 + math.cos(p1) * math.cos(p2) * math.sin(dl / 2) ^ 2
    local d = 2 * 6371000 * math.asin(math.min(1, math.sqrt(a)))
    local y = math.sin(dl) * math.cos(p2)
    local x = math.cos(p1) * math.sin(p2) - math.sin(p1) * math.cos(p2) * math.cos(dl)
    return d, (math.deg(math.atan2(y, x)) + 360) % 360
end

local function nm(m) return string.format("%.1f nm", (tonumber(m) or 0) / 1852) end

local CARDINAL = { "N", "NE", "E", "SE", "S", "SW", "W", "NW" }
local function cardinal(deg) return CARDINAL[math.floor(((tonumber(deg) or 0) + 22.5) / 45) % 8 + 1] end

-- "4 T-72B, 2 BTR-80"
local function groups_text(groups)
    local parts = {}
    for _, g in ipairs(list(groups)) do
        if type(g) == 'table' then parts[#parts + 1] = tostring(tonumber(g.count) or 1) .. " " .. tostring(g.typ or "?") end
    end
    return table.concat(parts, ", ")
end

-- One order to a JTAC, as `-jtac <id> <cmd>`.
local function jtac_order(j, cmd, what)
    set_note("Working...", false)
    local body = { jtac = tostring(j.id or ""), cmd = cmd }
    api_call("POST", "/api/cockpit/jtac/command", nil, body, true, function(data, err, status)
        on_auth_error(status)
        if err then
            set_note(err, true)
        else
            set_note(tostring(j.callsign or j.id or "JTAC"):upper() .. " " .. what .. ": sent", false)
        end
        -- The engine runs it on its next tick: read the JTAC back, and the
        -- feed for its answer.
        refresh_now()
        state.next_feed = 0
        redraw()
    end)
end

-- The order buttons and the target list under one JTAC.
local function jtac_controls(rows, j, width)
    local third = math.floor((width - px(8)) / 3)
    local function btn(i, same, text, cmd, what)
        rows[#rows + 1] = { button = true, same_line = same, x = (third + px(4)) * i, w = third, skin = skins.tool,
                            text = text, action = function() jtac_order(j, cmd, what) end }
    end
    rows[#rows + 1] = { text = "", h = px(3) }
    btn(0, false, "SHIFT", "shift", "shift")
    -- An older engine doesn't say: then the button just toggles.
    local auto = j.autoshift == nil and "AUTO" or (j.autoshift and "AUTO: ON" or "AUTO: OFF")
    btn(1, true, auto, "autoshift", "auto")
    btn(2, true, j.ir_pointer and "IR: ON" or "IR: OFF", "pointer", "IR pointer")
    if type(j.target) == 'table' then
        btn(0, false, "SMOKE", "smoke", "smoke")
        btn(1, true, "9-LINE", "9line", "9-line")
        if j.focused then btn(2, true, "CLEAR FOCUS", "focus clear", "clear focus") end
    elseif j.focused then
        btn(0, false, "CLEAR FOCUS", "focus clear", "clear focus")
    end

    local units = list(j.units)
    if #units == 0 then return end
    rows[#rows + 1] = { text = "", h = px(3) }
    add_text(rows, "Targets -- click one to lase it:", skins.label)
    for i, u in ipairs(units) do
        if i > JTAC_UNITS_SHOWN then
            add_text(rows, string.format("+%d more", #units - JTAC_UNITS_SHOWN), skins.label)
            break
        end
        if type(u) == 'table' then
            local line = string.format("%s   %03d° %s%s", tostring(u.typ or "?"), tonumber(u.brg) or 0,
                nm(u.rng_m), u.threat and "   THREAT" or "")
            if u.target then
                add_text(rows, "> LASING  " .. line, skins.good)
            elseif u.lasable then
                local key, typ = tostring(u.key or ""), tostring(u.typ or "target")
                rows[#rows + 1] = { button = true, x = 0, w = width, skin = skins.tool, text = line .. "   LASE >",
                                    action = function() jtac_order(j, "lase " .. key, "lase " .. typ) end }
            else
                add_text(rows, line .. "   out of laser range", skins.label)
            end
        end
    end
end

-- MENU at F10 > JTAC, expanding it first when F10 has not built it yet.
local function open_jtac_menu()
    local items = state.menu
    state.tab = "menu"
    state.here = {}
    if type(items) == 'table' and submenu_exists(items, JTAC_MENU) then
        state.here = copy_path(JTAC_MENU)
    else
        local expand = false
        for _, it in ipairs(list(items)) do
            if it.command and type(it.path) == 'table' and #it.path == 1 and it.path[1] == JTAC_EXPAND[1] then
                expand = true
            end
        end
        if expand then invoke(copy_path(JTAC_EXPAND)) end
        state.want_here = { path = copy_path(JTAC_MENU), until_t = os.clock() + 15 }
    end
    refresh_now()
    render()
end

renderers.jtac = function()
    local rows = {}
    local width = content_width()
    rows[#rows + 1] = { button = true, x = 0, w = width, skin = skins.go, text = "JTAC COMMANDS IN F10 (CODES, ARTY, BOMBERS)  >",
                        action = open_jtac_menu }
    rows[#rows + 1] = { text = "", h = px(4) }

    local d = state.jtac
    if state.errors.jtac and not d then
        add_text(rows, state.errors.jtac, skins.bad)
        return rows
    end
    if type(d) ~= 'table' then
        add_text(rows, "Asking for your side's JTACs...", skins.label)
        return rows
    end
    if state.errors.jtac then add_text(rows, state.errors.jtac, skins.bad) end
    local side = tostring(d.side or "")
    if side ~= "blue" and side ~= "red" then
        add_text(rows, "Pick a slot on a side to see its JTACs.", skins.label)
        return rows
    end

    -- Nearest first, from your own position when the server knows it.
    local slot = type(state.status) == 'table' and type(state.status.slot) == 'table' and state.status.slot or nil
    local mlat, mlon = slot and tonumber(slot.lat), slot and tonumber(slot.lon)
    local js = {}
    for _, j in ipairs(list(d.jtacs)) do
        if type(j) == 'table' then
            local e = { j = j }
            if mlat and mlon and tonumber(j.lat) and tonumber(j.lon) then
                e.rng, e.brg = range_bearing(mlat, mlon, tonumber(j.lat), tonumber(j.lon))
            end
            js[#js + 1] = e
        end
    end
    table.sort(js, function(a, b)
        if a.rng and b.rng then return a.rng < b.rng end
        return a.rng ~= nil and b.rng == nil
    end)
    if #js == 0 then
        add_text(rows, "Your side has no JTACs in the field. Deploy one from F10 > Actions, or ask for one.", skins.label)
        return rows
    end
    add_text(rows, string.format("%d JTAC%s on %s", #js, #js == 1 and "" or "s", side:upper()),
        side == "blue" and skins.blue or skins.red)

    for _, e in ipairs(js) do
        local j = e.j
        rows[#rows + 1] = { text = "", h = px(6) }
        local kind = j.airborne and "airborne" or "ground"
        rows[#rows + 1] = { text = string.format("%s   CODE %s   %s", tostring(j.callsign or j.id or "JTAC"):upper(),
            tostring(j.laser_code or "?"), kind:upper()), skin = skins.head }
        if e.rng then
            add_text(rows, string.format("From you %03d° %s", math.floor(e.brg + 0.5), nm(e.rng)), skins.text)
        end
        if present(j.location_name) then
            add_text(rows, string.format("Working %s, %03d° %s from it", tostring(j.location_name),
                tonumber(j.location_brg) or 0, nm(j.location_rng_m)), skins.label)
        end
        if tonumber(j.lat) and tonumber(j.lon) then
            add_text(rows, string.format("At %s %s  %d ft", ddm(tonumber(j.lat), "N", "S", 2), ddm(tonumber(j.lon), "E", "W", 3),
                math.floor((tonumber(j.alt_m) or 0) * 3.28084 + 0.5)), skins.label)
        end
        local t = j.target
        if type(t) == 'table' then
            local what = tostring(t.typ or "target")
            if (tonumber(t.group_size) or 0) > 1 then what = what .. " (" .. tostring(t.group_size) .. " in the area)" end
            add_text(rows, (t.lasing and "LASING " or "TARGET ") .. what, t.lasing and skins.good or skins.warn)
            add_text(rows, string.format("  %03d° %s from the JTAC, elev %d ft", tonumber(t.brg) or 0, nm(t.rng_m),
                tonumber(t.elev_ft) or 0), skins.text)
            if tonumber(t.lat) and tonumber(t.lon) then
                add_text(rows, "  " .. ddm(tonumber(t.lat), "N", "S", 2) .. " " .. ddm(tonumber(t.lon), "E", "W", 3), skins.text)
            end
        else
            add_text(rows, "No target", skins.label)
        end
        local n = tonumber(j.contact_count) or 0
        if n > 0 then
            local g = groups_text(j.contacts)
            add_text(rows, string.format("Sees %d%s", n, g ~= "" and (": " .. g) or ""), skins.text)
        end
        local th = groups_text(j.threats)
        if th ~= "" then add_text(rows, "Threats near the target: " .. th, skins.bad) end
        local f = tonumber(j.nearest_friendly_m)
        if f then
            add_text(rows, string.format("Friendlies %d m %s of the target%s", math.floor(f + 0.5),
                cardinal(j.nearest_friendly_brg), f < 1000 and " -- DANGER CLOSE" or ""), f < 1000 and skins.bad or skins.label)
        end
        local extra = {}
        if j.ir_pointer then extra[#extra + 1] = "IR pointer on" end
        if j.artillery_available then extra[#extra + 1] = "artillery available" end
        if #extra > 0 then add_text(rows, table.concat(extra, "  ·  "), skins.label) end
        jtac_controls(rows, j, width)
    end
    return rows
end

-- The ATO tab: the flight you are on (from the dashboard's ATO), its task,
-- window, target, package, radios and steerpoints, so nobody has to
-- alt-tab to the briefing. The server adds it to the context as `ato`.
renderers.ato = function()
    local rows = {}
    rows[#rows + 1] = { text = "", h = px(4) }
    local st = state.status
    if type(st) ~= 'table' then
        if state.errors.status then add_text(rows, state.errors.status, skins.bad)
        else add_text(rows, "Asking for your flight...", skins.label) end
        return rows
    end
    local a = st.ato
    if st.ato == nil and not st.slot then
        add_text(rows, "Pick a slot to see your flight.", skins.label)
        return rows
    end
    if type(a) ~= 'table' then
        add_text(rows, "You are not on a flight in the ATO. Claim one on the dashboard's Briefing > ATO page, or join a flight a friend made.", skins.label)
        return rows
    end
    rows[#rows + 1] = { text = string.format("%s   %s", tostring(a.callsign or a.flight or ""):upper(), tostring(a.task or "")), skin = skins.head }
    local mins = tonumber(a.minutes) or 0
    local when, wskin
    if a.state == "live" then when, wskin = string.format("IN WINDOW %s, %d min left", tostring(a.window or ""), mins), skins.good
    elseif a.state == "upcoming" then
        when, wskin = string.format("WINDOW %s, opens in %s", tostring(a.window or ""),
            mins >= 90 and string.format("%dh %02dm", math.floor(mins / 60), mins % 60) or (mins .. " min")), skins.warn
    else when, wskin = string.format("WINDOW %s closed", tostring(a.window or "")), skins.label end
    add_text(rows, when, wskin)
    if present(a.detail) and tostring(a.detail):upper() ~= tostring(a.task or ""):upper() then add_text(rows, tostring(a.detail), skins.text) end

    local slot = type(st.slot) == 'table' and st.slot or nil
    local mlat, mlon = slot and tonumber(slot.lat), slot and tonumber(slot.lon)
    local t = a.target
    if type(t) == 'table' then
        rows[#rows + 1] = { text = "", h = px(4) }
        add_text(rows, "TARGET " .. tostring(t.title or ""), skins.head)
        if tonumber(t.lat) and tonumber(t.lon) then
            local where = ddm(tonumber(t.lat), "N", "S", 2) .. " " .. ddm(tonumber(t.lon), "E", "W", 3)
            if mlat and mlon then
                local rng, brg = range_bearing(mlat, mlon, tonumber(t.lat), tonumber(t.lon))
                where = where .. string.format("   %03d° %s from you", math.floor(brg + 0.5), nm(rng))
            end
            add_text(rows, where, skins.text)
        end
    end

    local crew = {}
    for _, m in ipairs(list(a.crew)) do
        if type(m) == 'table' then crew[#crew + 1] = tostring(m.callsign or "") .. (present(m.name) and (" " .. tostring(m.name)) or "") end
    end
    if #crew > 0 then add_text(rows, "Crew: " .. table.concat(crew, ", "), skins.label) end
    local pkg = {}
    for _, p in ipairs(list(a.package)) do
        if type(p) == 'table' then
            pkg[#pkg + 1] = string.format("%s %s %s%s", tostring(p.flight or ""):upper(), tostring(p.task or ""),
                tostring(p.window or ""), p.ai and " (AI)" or ((tonumber(p.crew) or 0) == 0 and " (open)" or ""))
        end
    end
    if #pkg > 0 then
        rows[#rows + 1] = { text = "", h = px(4) }
        add_text(rows, "PACKAGE", skins.head)
        for _, line in ipairs(pkg) do add_text(rows, line, skins.text) end
    end

    local radios = list(a.radios)
    if #radios > 0 then
        rows[#rows + 1] = { text = "", h = px(4) }
        add_text(rows, "RADIOS", skins.head)
        for _, c in ipairs(radios) do
            if type(c) == 'table' then
                add_text(rows, string.format("%s CH%-2s %7.3f %s  %s", tostring(c.radio or ""), tostring(c.preset or "?"),
                    tonumber(c.freq_mhz) or 0, tostring(c.modulation or "AM"), tostring(c.label or "")), skins.text)
            end
        end
    end

    local points = list(a.points)
    if #points > 0 then
        rows[#rows + 1] = { text = "", h = px(4) }
        add_text(rows, "STEERPOINTS" .. (present(a.aircraft) and ("  (" .. tostring(a.aircraft) .. ")") or ""), skins.head)
        for _, w in ipairs(points) do
            if type(w) == 'table' and tonumber(w.lat) and tonumber(w.lon) then
                add_text(rows, string.format("%2d %-10s %s %s %6d ft%s", tonumber(w.n) or 0, tostring(w.name or ""):sub(1, 10),
                    ddm(tonumber(w.lat), "N", "S", 2), ddm(tonumber(w.lon), "E", "W", 3), tonumber(w.alt_ft) or 0,
                    w.target and "  TGT" or ""), w.target and skins.warn or skins.text)
            end
        end
    end
    rows[#rows + 1] = { text = "", h = px(4) }
    if present(a.dtc) then
        add_text(rows, "Cartridge: " .. tostring(a.dtc) .. " -- download it from the flight on the dashboard and load it on the DTC page before you start up.", skins.label)
    else
        add_text(rows, "No cartridge attached to the flight yet. Make one from the flight plan on the dashboard's ATO page.", skins.label)
    end
    if present(a.notes) then add_text(rows, "Notes: " .. tostring(a.notes), skins.label) end
    return rows
end

local SCOPE_SKIN = { you = "good", side = "blue", all = "text", chat = "label" }
local SCOPE_TAG = { you = "YOU", side = "SIDE", all = "ALL", chat = "CHAT" }

renderers.log = function()
    state.unread = 0
    if state.feed_off then
        return message_rows("This server does not send its messages to the panel yet. They still appear in the top right of your screen as usual.")
    end
    if #state.feed == 0 then
        return message_rows(key_ready_at and "Nothing yet. Everything the server tells you will be listed here." or "Waiting for the server...")
    end
    local rows = {}
    for i = #state.feed, 1, -1 do
        local m = state.feed[i]
        local skin = skins[SCOPE_SKIN[m.scope] or "text"]
        rows[#rows + 1] = { text = clock_hms(m.at) .. "  " .. (SCOPE_TAG[m.scope] or ""), skin = skins.label }
        for _, line in ipairs(wrap(m.text, content_width() - px(12))) do
            rows[#rows + 1] = { text = "  " .. line, skin = skin }
        end
        rows[#rows + 1] = { text = "", h = px(4) }
    end
    return rows
end

render = function()
    if not window or not visible then return end
    local ok, err = pcall(function()
        layout()
        if state.tab == "wiki" and wiki_api.web_shown and wiki_api.web_shown() then
            -- the wiki site is in the pane's place
            draw_rows({})
        elseif state.tab == "wiki" then
            -- Public pages: no key and no server check, so the wiki reads
            -- anywhere, single player included.
            draw_rows(renderers.wiki())
            if wiki_api.after_draw then wiki_api.after_draw() end
        -- The dashboard needs no key either: in single player it shows the
        -- campaign's main server, in multiplayer this one once it is known.
        -- The deck crew is local: it works anywhere, single player too.
        elseif state.tab == "deck" then
            draw_rows(renderers.deck())
        elseif state.tab == "dash" and not (in_multiplayer() and server_refused()) then
            draw_rows(renderers.dash())
        -- No server, no engine, no key to register: nothing would ever load.
        elseif not in_multiplayer() then
            draw_rows(message_rows("The panel works on the Vector Strike multiplayer servers. Join one and open it again."))
        elseif server_refused() then
            draw_rows(message_rows(server_refused()))
        else
            draw_rows(renderers[state.tab]())
        end
    end)
    if not ok then logmsg("render errored: " .. tostring(err)) end
end

-- ── Window ───────────────────────────────────────────────────────────

local show, hide, toggle

-- The Panel size the current window was built at: its pixel size belongs to
-- that, not to whatever the setting has just been changed to.
local built_scale = nil

local function remember_geometry()
    if not window or not visible then return end
    local ok, x, y, w, h = pcall(function() return window:getBounds() end)
    if not ok or type(h) ~= 'number' then return end
    cfg.window = { x = x, y = y, w = w, h = h, scale = built_scale or settings.scale }
    geometry_dirty = true
end

local function flush_geometry()
    if not geometry_dirty then return end
    save_config()
    geometry_dirty = false
end

local function tool_button(label, tip, fn)
    local b = Button.new(label)
    b:setSkin(skins.tool)
    pcall(function() b:setTooltipText(tip) end)
    b:addMouseUpCallback(function()
        local ok, err = pcall(fn)
        if not ok then logmsg(tip .. " errored: " .. tostring(err)) end
    end)
    window:insertWidget(b)
    return b
end

local function label_widget(text)
    local s = Static.new(text)
    s:setSkin(skins.label)
    window:insertWidget(s)
    return s
end

-- With Scale GUI at anything but 1, DCS draws a window whose opacity is below
-- 1 as its frame and title only: every button and line of text in it goes.
-- There the window stays solid and the see-through setting fades its body.
local function apply_opacity()
    local op = math.max(0.3, math.min(1.0, tonumber(cfg.opacity) or 0.95))
    if math.abs(GUI_SCALE - 1) < 0.001 then
        window:setOpacity(op)
    else
        window:setOpacity(1)
        window:setSkin(op < 1 and window_skin(fade(C.bg, op)) or skins.window)
    end
end

local function set_opacity(v)
    cfg.opacity = math.max(0.3, math.min(1.0, v))
    if window and visible then
        local ok, err = pcall(apply_opacity)
        if not ok then logmsg("opacity failed: " .. tostring(err)) end
    end
    geometry_dirty = true
end

local function select_tab(id)
    if state.tab == id then return end
    -- the search box lets go of the keyboard when the wiki is left
    if id ~= "wiki" and wiki_api.unfocus then wiki_api.unfocus() end
    state.tab = id
    if id == "log" then state.unread = 0 end
    refresh_now()
    render()
end

-- Bind (or re-bind) the panel and wheel keys. Called at creation and whenever
-- the Special options page changes them, so a new key works without a
-- restart. Both live on the panel window, which is never really hidden.
local function bind_keys()
    local want = { toggle = settings.toggle_key, wheel = settings.wheel_key }
    for _, name in ipairs({ "toggle", "wheel" }) do
        local key = want[name]
        if key ~= bound[name] then
            if bound[name] then
                pcall(function() window:removeHotKeyCallback(bound[name], hotkey_fns[name]) end)
                bound[name] = nil
            end
            if type(key) == 'string' and key ~= "" then
                local ok, err = pcall(function() window:addHotKeyCallback(key, hotkey_fns[name]) end)
                if ok then
                    bound[name] = key
                    logmsg(name .. " key " .. key)
                else
                    logmsg("could not bind " .. name .. " key " .. key .. ": " .. tostring(err))
                end
            end
        end
    end
    paint_note()
end

local function unbind_keys()
    for name, key in pairs(bound) do
        pcall(function() window:removeHotKeyCallback(key, hotkey_fns[name]) end)
    end
    bound = {}
end

local function children()
    local list_ = { w_back, w_crumb, w_pane, w_status, w_emblem }
    for _, t in ipairs(TABS) do list_[#list_ + 1] = w_tabs[t.id] end
    for _, b in ipairs(w_tools) do list_[#list_ + 1] = b end
    return list_
end

-- Widgets that only some tabs show; layout() decides which.
local function tab_widgets()
    local list_ = {}
    for _, w in pairs(w_ewr) do list_[#list_ + 1] = w end
    if wiki_api.widgets then
        for _, w in ipairs(wiki_api.widgets()) do list_[#list_ + 1] = w end
    end
    if dash_api.widgets then
        for _, w in ipairs(dash_api.widgets()) do list_[#list_ + 1] = w end
    end
    return list_
end

local function create()
    build_skins()
    -- A fresh window gets fresh widgets: create() also runs again when DCS
    -- has thrown the last window away (see `revive`) or the size changed.
    w_tabs, w_tools, w_ewr = {}, {}, {}
    pool, pool_actions = { buttons = {}, texts = {}, pics = {} }, {}
    bound = {}
    local x, y, w, h = geometry()
    built_scale = settings.scale
    window = Window.new(x, y, w, h, "Vector Strike")
    window:setSkin(skins.window)
    do  -- what DCS reports, for diagnosing layout reports from dcs.log
        local sw, sh = screen_size()
        local _, bx, by, bw, bh = pcall(function() return window:getBounds() end)
        local _, cw, ch = pcall(function() return window:getClientRectSize() end)
        logmsg(string.format("window: screen %sx%s, asked %d,%d %dx%d, bounds %s,%s %sx%s, client %sx%s, Scale GUI %s, panel %.2f, text %.2f",
            tostring(sw), tostring(sh), x, y, w, h, tostring(bx), tostring(by), tostring(bw), tostring(bh),
            tostring(cw), tostring(ch), tostring(settings.gui_scale), settings.scale, settings.text_scale or 1))
    end
    window:setDraggable(true)
    window:setResizable(true)
    -- Above the cockpit, below DCS's own modal dialogs.
    window:setZOrder(113)

    for _, t in ipairs(TABS) do
        local id = t.id
        w_tabs[id] = tool_button(t.label, t.label, function() select_tab(id) end)
    end
    w_tools = {
        tool_button("-", "More see-through", function() set_opacity((tonumber(cfg.opacity) or 0.95) - 0.1) end),
        tool_button("+", "More solid", function() set_opacity((tonumber(cfg.opacity) or 0.95) + 0.1) end),
        tool_button("X", "Close", function() hide() end),
    }

    w_back = tool_button("< Back", "Up one level", function()
        if state.tab == "cargo" then
            state.cargo_cat = nil
        elseif state.tab == "wiki" then
            return wiki_api.back()
        elseif #state.here > 0 then
            table.remove(state.here)
            trim_more()
        end
        render()
    end)
    w_crumb = label_widget("F10")

    local function ewr_mode(mode)
        return function()
            if state.ewr_mode == mode then return end
            state.ewr_mode = mode
            state.ewr = nil
            refresh_now()
            render()
        end
    end
    w_ewr.enemy = tool_button("THREATS", "Enemy air picture", ewr_mode("enemy"))
    w_ewr.friendly = tool_button("FRIENDLIES", "Friendly air picture", ewr_mode("friendly"))
    w_ewr.intel = tool_button("GROUND INTEL", "Known enemy ground units", ewr_mode("intel"))
    if wiki_api.create then wiki_api.create() end
    if dash_api.create then dash_api.create() end


    w_pane = ScrollPane.new()
    w_pane:setSkin(skins.pane)
    pcall(function() w_pane:setVertScrollBarStep(px(28)) end)
    window:insertWidget(w_pane)

    w_status = Static.new("")
    w_status:setSkin(skins.status)
    window:insertWidget(w_status)

    w_emblem = nil
    if skins.emblem then
        w_emblem = Static.new("")
        w_emblem:setSkin(skins.emblem)
        window:insertWidget(w_emblem)
    end

    window:addSizeCallback(function()
        if not visible then return end
        remember_geometry()
        render()
    end)
    window:addPositionCallback(function() remember_geometry() end)

    -- Must be visible for its hotkey to be live; hide() below only makes it
    -- look and behave hidden.
    window:setVisible(true)
    hotkey_fns.toggle = hotkey_fns.toggle or function() toggle() end
    hotkey_fns.wheel = hotkey_fns.wheel or function() if wheel_key_pressed then wheel_key_pressed() end end
    bind_keys()
    if create_wheel then create_wheel() end

    visible = true
    hide()
    logmsg(string.format("window created (%d,%d %dx%d), hidden until opened", x, y, w, h))
end

hide = function()
    if not window or not visible then return end
    remember_geometry()
    visible = false
    local ok, err = pcall(function()
        if wiki_api.unfocus then wiki_api.unfocus() end
        -- the browsers ignore setVisible: shrink them (dash_api.place) first,
        -- since that also decides whether the pane shows
        if dash_api.place then dash_api.place(0, 0, 0, 0) end
        for _, c in ipairs(children()) do c:setVisible(false) end
        for _, c in ipairs(tab_widgets()) do c:setVisible(false) end
        window:setSkin(skins.hidden)
        window:setHasCursor(false)
        local x, y = window:getPosition()
        window:setBounds(x, y, 1, 1)
    end)
    if not ok then logmsg("hide failed: " .. tostring(err)) end
    if cfg.debug then logmsg("hidden") end
    flush_geometry()
end

show = function()
    if not window then return end
    local mp = in_multiplayer()
    if not visible then
        visible = true
        local ok, err = pcall(function()
            local x, y, w, h = geometry()
            -- Every time, not just at creation: DCS can hide our window
            -- behind our back (see `revive`), and reskinning an invisible
            -- window shows nothing.
            window:setVisible(true)
            window:setSkin(skins.window)
            window:setBounds(x, y, w, h)
            apply_opacity()
            window:setHasCursor(true)
            for _, c in ipairs(children()) do c:setVisible(true) end
        end)
        if not ok then logmsg("show failed: " .. tostring(err)) end
        if cfg.debug then logmsg("shown") end
    end
    check_version()
    if mp and not key_ready_at then register_key() end
    paint_note()
    refresh_now()
    state.next_feed = 0
    render()
end

toggle = function()
    if visible then hide() else show() end
end

-- ── Wheel ────────────────────────────────────────────────────────────
-- A Flow-style radial menu. A ring of 2..10 segments around a hub; pointing
-- at a group (an F10 submenu, or a group you made in the WHEEL editor) fans
-- its contents out on an arc just outside that segment, and pushing further
-- out picks one of them -- no clicking into submenus. Picking a group itself
-- opens it as the whole ring, for when it holds more than the arc shows.
--
-- The art is pre-rendered (bfcockpit/tools/wheelgen.py) as white textures in
-- Mods\Services\BFCockpit\Theme\wheel, placed by its layout.lua, and tinted
-- per theme through each picture's colour: one set of images, any colour.
--
-- One pointer, fed by whichever moved last:
--   - the mouse, over a transparent pad that covers the wheel;
--   - the head: where you looked when the wheel opened is the hub; turning
--     your head (TrackIR / VR moves the DCS camera) moves the pointer, the
--     "reach" setting reaching the middle of the ring and twice that the arc.
--     The aircraft's own heading and pitch are taken out.
-- Click, tap the wheel key again, or (optionally) keep looking, to fire what
-- is under it. The hub goes back a level, or closes the wheel at the top.
--
-- What is on it, per airframe type: what you built in the panel's WHEEL tab,
-- or until then a preset for the kind of aircraft plus anything pinned with
-- the star in the MENU tab. Live-info slots show a value instead of firing a
-- command (nearest objective, crates aboard, takeoff hold, points, last
-- message); picking one opens the panel where that comes from.


-- The wheel is its own function: Lua 5.1 allows 200 locals per function,
-- and the file's top level is near that. What the rest of the file needs
-- from it is exported through the forward declarations near the top.
local function wheel_module()
local bind_nav, unbind_nav   -- keys-only control, see "Wheel: keys only"

local WHEEL_DIR = lfs.writedir() .. [[Mods\Services\BFCockpit\Theme\wheel\]]
local WL = nil                -- the generated layout.lua
do
    local f = loadfile(WHEEL_DIR .. "layout.lua")
    if f then
        local ok, l = pcall(f)
        if ok and type(l) == 'table' and type(l.geom) == 'table' then WL = l end
    end
    if not WL then logmsg("wheel art not found in " .. WHEEL_DIR .. " -- re-run the installer") end
end

local THEMES = {
    green = { 0x8e, 0xc8, 0x3f },
    blue  = { 0x4f, 0xa3, 0xe0 },
    amber = { 0xe0, 0xa0, 0x50 },
    red   = { 0xe0, 0x6c, 0x6c },
    white = { 0xd8, 0xdd, 0xe0 },
}
local INK_RGB  = { 0x0d, 0x10, 0x09 }
local TEXT_RGB = { 0xcd, 0xd4, 0xbe }
local DIM_RGB  = { 0x8a, 0x96, 0x78 }
local BAD_RGB  = { 0xe0, 0x6c, 0x6c }

local function hexc(rgb, a)
    a = math.max(0, math.min(255, math.floor((a or 255) + 0.5)))
    return string.format("0x%02x%02x%02x%02x", rgb[1], rgb[2], rgb[3], a)
end

local function accent() return THEMES[settings.wheel_theme] or THEMES.green end

-- Canvas units to pixels. 100% wheel size is 0.75 of the canvas.
local function ws()
    -- Larger in VR: the GUI panel sits a fixed distance from your eyes and
    -- the headset's pixels are bigger, so the default size is hard to read.
    return 0.75 * settings.wheel_size * (settings.vr and 1.3 or 1.0)
end

local ICON_RULES = {
    { "unpack", "crate_open" }, { "unload", "unload" }, { "load", "load" },
    { "destroy", "destroy" }, { "delete", "destroy" }, { "nearby", "radar_sweep" },
    { "list", "list" }, { "spawn", "spawn" }, { "c-130", "transport" },
    { "cargo", "crate" }, { "crate", "crate" }, { "base supply", "hangar" },
    { "troop", "troops" }, { "csar", "csar" }, { "pilot", "csar" },
    { "jtac", "jtac" }, { "target", "target" }, { "smoke", "smoke" },
    { "objective", "flag" }, { "info", "info" }, { "action", "bolt" },
    { "deploy", "launcher" }, { "flight", "jet" }, { "wingman", "jet" },
    { "ewr", "ewr" }, { "gci", "ewr" }, { "recon", "recon" },
    { "repair", "wrench" }, { "fuel", "fuel" }, { "weapon", "bomb" },
    { "logistic", "hangar" }, { "ground", "tank" }, { "helo", "helo" },
}

local function icon_for(label)
    local l = tostring(label or ""):lower()
    for _, r in ipairs(ICON_RULES) do
        if l:find(r[1], 1, true) then return r[2] end
    end
    return "generic"
end

-- The icons the editor cycles through, in the order wheelgen.py made them.
local function icon_list()
    return (WL and type(WL.icons) == 'table') and WL.icons or { "generic" }
end

local PANEL_TABS = {
    menu = { label = "F10 MENU", icon = "panel" },
    cargo = { label = "CARGO", icon = "crate" },
    status = { label = "STATUS", icon = "info" },
    dash = { label = "DASHBOARD", icon = "flag" },
    ewr = { label = "EWR", icon = "ewr" },
    log = { label = "LOG", icon = "chat" },
    wheel = { label = "WHEEL EDITOR", icon = "gear" },
    wiki = { label = "WIKI", icon = "list" },
    deck = { label = "CARRIER DECK", icon = "compass" },
}

-- Live-info slots. value() returns a short label for the ring and a longer
-- line for the hub.
local INFO = {
    nearest = {
        name = "NEAREST OBJECTIVE", icon = "compass", tab = "status",
        value = function()
            local s = state.status
            local n = type(s) == 'table' and type(s.slot) == 'table' and s.slot.nearest or nil
            if type(n) ~= 'table' then return "NO OBJ", "No objective nearby" end
            local nm = (tonumber(n.distance_m) or 0) / 1852
            local brg = tonumber(n.bearing_deg) or 0
            return string.format("%.0fNM %03d°", nm, brg),
                string.format("%s (%s) %.1f nm @ %03d°", tostring(n.name), tostring(n.owner), nm, brg)
        end,
    },
    crates = {
        name = "CRATES ABOARD", icon = "crate", tab = "cargo",
        value = function()
            local c = state.cargo
            if type(c) == 'table' and c.in_slot then
                local on = list(c.carrying)
                local cap = present(c.crate_slots) and ("/" .. tostring(c.crate_slots)) or ""
                return #on .. cap .. " CRATES", #on > 0 and table.concat(on, ", ") or "Nothing aboard"
            end
            local s = state.status
            return tostring(type(s) == 'table' and s.crates or 0) .. " CRATES", ""
        end,
    },
    takeoff = {
        name = "TAKEOFF", icon = "clock", tab = "status",
        value = function()
            local s = state.status
            local h = type(s) == 'table' and type(s.slot) == 'table' and tonumber(s.slot.takeoff_ok_in_secs) or nil
            if h and h > 0 then
                return string.format("WAIT %d:%02d", math.floor(h / 60), h % 60), "Takeoff hold"
            end
            return "CLEARED", "No takeoff hold"
        end,
    },
    points = {
        name = "POINTS", icon = "medal", tab = "status",
        value = function()
            local s = state.status
            if type(s) ~= 'table' then return "-- PTS", "" end
            return tostring(s.points or 0) .. " PTS", tostring(s.side or ""):upper() .. "  " .. tostring(s.name or "")
        end,
    },
    message = {
        name = "LAST MESSAGE", icon = "chat", tab = "log",
        value = function()
            local m = state.feed[#state.feed]
            if not m then return "NO MSG", "Nothing from the server yet" end
            return "MESSAGE", tostring(m.text)
        end,
    },
}
local INFO_ORDER = { "nearest", "crates", "takeoff", "points", "message" }

local function airframe()
    local s = state.status
    local slot = type(s) == 'table' and s.slot or nil
    if type(slot) == 'table' and present(slot.airframe) then return tostring(slot.airframe) end
    return "any"
end

local function path_key(p) return table.concat(p, "\31") end

local function f10_children(path)
    local out = {}
    for _, it in ipairs(menu_level(list(state.menu), path)) do
        out[#out + 1] = { kind = it.command and "f10" or "f10menu", label = tostring(it.name), path = copy_path(it.path) }
    end
    return out
end

local function f10_menu_exists(path)
    if #path == 0 then return true end
    for _, it in ipairs(list(state.menu)) do
        if type(it) == 'table' and not it.command and type(it.path) == 'table'
            and path_key(it.path) == path_key(path) then
            return true
        end
    end
    return false
end

local function f10_roots()
    local out = {}
    for _, it in ipairs(list(state.menu)) do
        if type(it) == 'table' and not it.command and type(it.path) == 'table' and #it.path == 1 then
            out[#out + 1] = it.path[1]
        end
    end
    return out
end

-- What a ring starts with for the kind of aircraft: one whose F10 menu has
-- cargo gets the logistics set, anything else the combat set. Entries whose
-- F10 menu this slot lacks are left out.
local PRESETS = {
    transport = {
        { menu = "Cargo" }, { menu = "C-130 Cargo" }, { menu = "Troops" }, { info = "crates" },
        { menu = "Objectives" }, { menu = "Actions" }, { info = "nearest" }, { panel = "menu" },
    },
    combat = {
        { menu = "JTAC" }, { menu = "GCI/EWR" }, { panel = "ewr" }, { info = "nearest" },
        { menu = "Objectives" }, { menu = "Actions" }, { menu = "Flight" }, { panel = "menu" },
    },
}

local function default_wheel()
    local items = {}
    -- 2.2 kept pins in wheel_pins; they lead the default wheel.
    local pins = type(cfg.wheel_pins) == 'table' and cfg.wheel_pins[airframe()] or nil
    for _, pin in ipairs(list(pins)) do
        if type(pin) == 'table' and type(pin.path) == 'table' then
            items[#items + 1] = { kind = "f10", label = tostring(pin.label or pin.path[#pin.path]), path = copy_path(pin.path) }
        end
    end
    local transport = f10_menu_exists({ "Cargo" }) or f10_menu_exists({ "C-130 Cargo" })
    for _, e in ipairs(transport and PRESETS.transport or PRESETS.combat) do
        if e.menu then
            if f10_menu_exists({ e.menu }) then
                items[#items + 1] = { kind = "f10menu", label = e.menu, path = { e.menu } }
            end
        elseif e.info then
            items[#items + 1] = { kind = "info", what = e.info }
        elseif e.panel then
            items[#items + 1] = { kind = "panel", tab = e.panel }
        end
    end
    return { items = items }
end

-- This airframe's wheel: the saved one, or the default (not saved).
local function wheel_def()
    local w = type(cfg.wheels) == 'table' and cfg.wheels[airframe()] or nil
    if type(w) == 'table' and type(w.items) == 'table' then return w, true end
    return default_wheel(), false
end

-- The wheel to edit: saves a copy of the default the first time it changes.
local function editable_wheel()
    if type(cfg.wheels) ~= 'table' then cfg.wheels = {} end
    local w, custom = wheel_def()
    if not custom then
        w = deep_copy(w)
        cfg.wheels[airframe()] = w
    end
    return w
end

local function save_wheels()
    save_config()
end

-- ── Wheel: resolving items into what is drawn ──

local DESTRUCTIVE = { "destroy", "delete", "disband", "abort", "scuttle", "remove", "clear" }

local function is_destructive(label)
    local l = tostring(label):lower()
    for _, w in ipairs(DESTRUCTIVE) do
        if l:find(w, 1, true) then return true end
    end
    return false
end

-- item -> entry { item, kind, label, icon, group, children(), danger, hub }
local function entry_of(item)
    if type(item) ~= 'table' then return nil end
    local k = item.kind
    if k == "f10" and type(item.path) == 'table' then
        local label = tostring(item.label or item.path[#item.path])
        return { item = item, kind = k, label = label, icon = item.icon or icon_for(label),
                 danger = is_destructive(label), hub = table.concat(crumb_of(item.path), " > ") }
    elseif k == "f10menu" and type(item.path) == 'table' then
        if not f10_menu_exists(item.path) then return nil end
        local label = tostring(item.label or item.path[#item.path])
        local path = item.path
        return { item = item, kind = k, label = label, icon = item.icon or icon_for(label), group = true,
                 children = function() return f10_children(path) end, hub = "F10 > " .. table.concat(crumb_of(path), " > ") }
    elseif k == "group" then
        local label = tostring(item.label or "GROUP")
        return { item = item, kind = k, label = label, icon = item.icon or "group", group = true,
                 children = function() return list(item.children) end, hub = "Your group" }
    elseif k == "panel" and PANEL_TABS[item.tab] then
        local t = PANEL_TABS[item.tab]
        return { item = item, kind = k, label = t.label, icon = item.icon or t.icon, hub = "Opens the panel" }
    elseif k == "info" and INFO[item.what] then
        local inf = INFO[item.what]
        local short, long = inf.value()
        return { item = item, kind = k, label = short, icon = item.icon or inf.icon, info = inf, hub = long, name = inf.name }
    elseif k == "more" then
        return item
    end
    return nil
end

local function resolve(items, max_n)
    local out = {}
    for _, it in ipairs(items) do
        local e = entry_of(it)
        if e then out[#out + 1] = e end
    end
    if #out > max_n then
        local rest = {}
        for i = max_n, #out do rest[#rest + 1] = out[i].item end
        local cut = {}
        for i = 1, max_n - 1 do cut[i] = out[i] end
        cut[max_n] = { kind = "more", label = "MORE", icon = "more", group = true,
                       children = function() return rest end, hub = (#rest) .. " more" }
        out = cut
    end
    return out
end

-- ── Wheel: state, pointer, firing ──

local w_wheel
local WW = {}                 -- the wheel's widgets, by layer
local pic_cache = {}
local wheel_origin = { x = 0, y = 0 }
local MAX_ARC = 9

local function slot_mid(i, n) return -90 + (i - 1) * 360 / n end
local function angle_diff(a, b) return math.abs(((a - b) + 540) % 360 - 180) end

local function close_arc() wheel.arc = nil end

local function open_arc(i)
    local e = wheel.entries[i]
    if not (e and e.group and WL) then
        wheel.arc = nil
        return
    end
    local kids = resolve(e.children(), MAX_ARC)
    if #kids == 0 then wheel.arc = nil return end
    local G = WL.geom
    local mid = slot_mid(i, #wheel.entries)
    local start = math.floor((mid - #kids * G.child_span / 2) / G.arc_step + 0.5) * G.arc_step
    wheel.arc = { owner = i, entries = kids, start = start }
end

local function rebuild_ring()
    local frame = wheel.stack[#wheel.stack]
    wheel.entries = resolve(frame.items(), (WL and WL.geom.max_ring) or 10)
    if wheel.hl_main and wheel.hl_main > #wheel.entries then wheel.hl_main = nil end
    if wheel.arc then
        local owner = wheel.arc.owner
        if owner <= #wheel.entries then open_arc(owner) else wheel.arc = nil end
    end
end

-- Where the pointer is, in canvas units from the hub.
local function hit(x, y)
    if not WL then return "none" end
    local G = WL.geom
    local n = #wheel.entries
    local r = math.sqrt(x * x + y * y)
    local ang = math.deg(math.atan2(y, x))
    if r < G.r_in - 4 then return "hub" end
    if wheel.arc and r > G.r_out + 4 and r <= G.sub_out + 50 then
        for j = 1, #wheel.arc.entries do
            local mid = wheel.arc.start + (j - 1) * G.child_span + G.child_span / 2
            if angle_diff(ang, mid) <= G.child_span / 2 then return "arc", j end
        end
    end
    if n == 0 or r > G.sub_out + 50 then return "none" end
    local best, bi = 1e9, nil
    for i = 1, n do
        local d = angle_diff(ang, slot_mid(i, n))
        if d < best then best, bi = d, i end
    end
    return "main", bi
end

local function point_at(x, y, source, now)
    wheel.ptr = { x = x, y = y, source = source }
    local zone, i = hit(x, y)
    local before = (wheel.hl_main or 0) .. ":" .. (wheel.hl_arc or 0) .. ":" .. (wheel.arc and wheel.arc.owner or 0)
    if zone == "main" then
        wheel.hl_main, wheel.hl_arc = i, nil
        if not wheel.arc or wheel.arc.owner ~= i then open_arc(i) end
    elseif zone == "arc" then
        wheel.hl_arc = i
        wheel.hl_main = wheel.arc.owner
    else
        wheel.hl_main, wheel.hl_arc = nil, nil
        if zone == "hub" then close_arc() end
    end
    wheel.on_hub = zone == "hub"
    local after = (wheel.hl_main or 0) .. ":" .. (wheel.hl_arc or 0) .. ":" .. (wheel.arc and wheel.arc.owner or 0)
    if before ~= after then
        wheel.hl_since = now or os.clock()
        wheel.armed = nil
        render_wheel()
    end
end

close_wheel = function()
    wheel.open, wheel.hl_main, wheel.hl_arc, wheel.arc, wheel.armed = false, nil, nil, nil, nil
    wheel.key_hold = nil
    if unbind_nav then unbind_nav() end
    if w_wheel then
        pcall(function()
            w_wheel:setHasCursor(false)
            w_wheel:setVisible(false)
        end)
    end
end

-- Camera direction, degrees, relative to the aircraft when its attitude can
-- be read. nil when this server does not export the camera.
local function head_angles()
    if type(Export) ~= 'table' or type(Export.LoGetCameraPosition) ~= 'function' then return nil end
    local ok, cam = pcall(Export.LoGetCameraPosition)
    if not ok or type(cam) ~= 'table' or type(cam.x) ~= 'table' then return nil end
    local f = cam.x
    local yaw = math.atan2(tonumber(f.z) or 0, tonumber(f.x) or 0)
    local pitch = math.asin(math.max(-1, math.min(1, tonumber(f.y) or 0)))
    if type(Export.LoGetSelfData) == 'function' then
        local ok2, me = pcall(Export.LoGetSelfData)
        if ok2 and type(me) == 'table' and tonumber(me.Heading) then
            yaw = yaw - tonumber(me.Heading)
            pitch = pitch - (tonumber(me.Pitch) or 0)
        end
    end
    return math.deg(yaw), math.deg(pitch)
end

-- Make where the player is looking now the hub.
local function rebase()
    local yaw, pitch = head_angles()
    wheel.base_yaw, wheel.base_pitch = yaw, pitch
    wheel.last_yaw, wheel.last_pitch = yaw, pitch
end

local function push_frame(title, items_fn)
    wheel.stack[#wheel.stack + 1] = { title = title, items = items_fn }
    wheel.hl_main, wheel.hl_arc, wheel.arc, wheel.armed = nil, nil, nil, nil
    rebase()
    rebuild_ring()
end

local function wheel_back()
    if #wheel.stack > 1 then
        table.remove(wheel.stack)
        wheel.hl_main, wheel.hl_arc, wheel.arc, wheel.armed = nil, nil, nil, nil
        rebase()
        rebuild_ring()
        render_wheel()
    else
        close_wheel()
    end
end

local function fire_entry(e)
    if not e then return end
    if e.kind == "f10" then
        local key = path_key(e.item.path)
        if e.danger and wheel.armed ~= key then
            wheel.armed, wheel.armed_until = key, os.clock() + 3
        else
            wheel.armed = nil
            set_answer(nil)
            invoke(e.item.path)
        end
    elseif e.group then
        push_frame(e.label, e.children)
    elseif e.kind == "panel" or e.kind == "info" then
        close_wheel()
        state.tab = e.kind == "panel" and e.item.tab or e.info.tab
        show()
        return
    end
    render_wheel()
end

local function fire_current()
    if wheel.hl_arc and wheel.arc then
        fire_entry(wheel.arc.entries[wheel.hl_arc])
    elseif wheel.hl_main then
        fire_entry(wheel.entries[wheel.hl_main])
    else
        wheel_back()
    end
end

-- The last place the GUI saw the mouse, for "open at the cursor".
local last_mouse = nil

local function open_wheel()
    if not (w_wheel and WL) then
        set_note("The wheel's art is missing -- re-run the Vector Strike installer.", true)
        return
    end
    wheel.open = true
    wheel.stack = { { title = "VECTOR STRIKE", items = function() return wheel_def().items end } }
    wheel.hl_main, wheel.hl_arc, wheel.arc, wheel.armed, wheel.ptr = nil, nil, nil, nil, nil
    rebase()
    rebuild_ring()
    local ok, err = pcall(function()
        local s = ws()
        local w = math.floor(WL.canvas * s)
        local h = math.floor((WL.canvas + 44) * s)
        local sw, sh = screen_size()
        local cx, cy = sw / 2, sh / 2
        -- In VR, DCS draws the GUI on a panel locked to the head, so the
        -- wheel always opens in the middle of it, where you are looking.
        if settings.wheel_open_at == "cursor" and last_mouse and not settings.vr then
            cx, cy = last_mouse.x, last_mouse.y
        end
        local x = math.floor(math.max(0, math.min(sw - w, cx - w / 2)))
        local y = math.floor(math.max(0, math.min(sh - h, cy - WL.canvas * s / 2)))
        wheel_origin = { x = x, y = y }
        w_wheel:setBounds(x, y, w, h)
        w_wheel:setVisible(true)
        w_wheel:setHasCursor(true)
    end)
    if not ok then logmsg("could not open the wheel: " .. tostring(err)) end
    wheel.key_hold = nil
    bind_nav()
    if in_multiplayer() and not key_ready_at then register_key() end
    refresh_now()
    state.next_feed = 0
    render_wheel()
end


-- ── Wheel: keys only ──
-- Everything the pointer does, from keys -- for VR players who would rather
-- not wave a head or a mouse, and for HOTAS hats and buttons mapped to keys by
-- the stick's own software. The keys are taken only while the wheel is open,
-- so they never get in the way of flying:
--   prev / next   step round the ring (or along the arc)
--   out           move out onto the highlighted group's arc
--   into          back from the arc to the ring
--   fire          run what is highlighted (as does tapping the wheel key)
--   back          the hub: back a level, or close at the top
-- While keys drive, head pointing is held until the head clearly moves, so a
-- VR headset's small movements cannot steal the selection.

local NAV_SETS = {
    arrows  = { prev = "left", next = "right", out = "up", into = "down", fire = "return", back = "backspace" },
    numpad  = { prev = "[4]", next = "[6]", out = "[8]", into = "[2]", fire = "[5]", back = "[0]" },
    ctrlalt = { prev = "ctrl+alt+left", next = "ctrl+alt+right", out = "ctrl+alt+up", into = "ctrl+alt+down",
                fire = "ctrl+alt+return", back = "ctrl+alt+backspace" },
}
local NAV_HINTS = {
    arrows  = "← → move  ·  ↑ arc  ·  enter fire  ·  backspace back",
    numpad  = "4 6 move  ·  8 arc  ·  5 fire  ·  0 back",
    ctrlalt = "ctrl+alt + arrows · enter fire · backspace back",
}
local nav_bound = {}         -- key -> the function bound to it

local function key_hold()
    local yaw, pitch = head_angles()
    wheel.key_hold = { yaw = yaw, pitch = pitch }
    wheel.ptr = { x = 0, y = 0, source = "keys" }
    wheel.hl_since = os.clock()
end

local function select_ring(i)
    local n = #wheel.entries
    if n == 0 then return end
    i = ((i - 1) % n) + 1
    if wheel.hl_main ~= i or wheel.hl_arc then wheel.armed = nil end
    wheel.hl_main, wheel.hl_arc, wheel.on_hub = i, nil, false
    if not wheel.arc or wheel.arc.owner ~= i then open_arc(i) end
    key_hold()
    render_wheel()
end

local function select_arc(j)
    local arc = wheel.arc
    if not arc or #arc.entries == 0 then return end
    j = ((j - 1) % #arc.entries) + 1
    if wheel.hl_arc ~= j then wheel.armed = nil end
    wheel.hl_arc, wheel.hl_main, wheel.on_hub = j, arc.owner, false
    key_hold()
    render_wheel()
end

local NAV = {
    next = function()
        if wheel.hl_arc then select_arc(wheel.hl_arc + 1) else select_ring((wheel.hl_main or 0) + 1) end
    end,
    prev = function()
        if wheel.hl_arc then select_arc(wheel.hl_arc - 1) else select_ring((wheel.hl_main or 1) - 1) end
    end,
    out = function()
        if not wheel.hl_main then return select_ring(1) end
        if not wheel.hl_arc and wheel.arc and wheel.arc.owner == wheel.hl_main then
            select_arc(math.ceil(#wheel.arc.entries / 2))
        end
    end,
    into = function()
        if wheel.hl_arc then select_ring(wheel.hl_main) end
    end,
    fire = function()
        if wheel.hl_main or wheel.hl_arc then
            fire_current()
        else
            select_ring(1)
        end
    end,
    back = function() wheel_back() end,
}

bind_nav = function()
    unbind_nav()
    local set = NAV_SETS[settings.wheel_nav]
    if not set or not window then return end
    for name, key in pairs(set) do
        -- never shadow the panel or wheel key itself
        if key ~= bound.toggle and key ~= bound.wheel then
            local fn = function()
                local ok, err = pcall(NAV[name])
                if not ok then logmsg("wheel key " .. name .. " errored: " .. tostring(err)) end
            end
            local ok = pcall(function() window:addHotKeyCallback(key, fn) end)
            if ok then nav_bound[key] = fn end
        end
    end
end

unbind_nav = function()
    for key, fn in pairs(nav_bound) do
        pcall(function() window:removeHotKeyCallback(key, fn) end)
    end
    nav_bound = {}
end

wheel_key_pressed = function()
    if not wheel.open then
        open_wheel()
    elseif wheel.hl_main or wheel.hl_arc then
        fire_current()
    else
        close_wheel()
    end
end

-- ── Wheel: drawing ──

local function pic_skin(file, color, w, h)
    local key = file .. "|" .. color .. "|" .. w .. "|" .. h
    local s = pic_cache[key]
    if not s then
        s = deep_copy(Skin.staticSkin())
        for _, st in pairs(s.skinData.states) do
            for i in pairs(st) do
                st[i].picture = {
                    file = file, color = color,
                    horzAlign = { type = "min", offset = 0 }, vertAlign = { type = "min", offset = 0 },
                    size = { horz = w, vert = h }, userTexSampler = 0,
                }
            end
        end
        pic_cache[key] = s
    end
    return s
end

local text_cache = {}
local function text_skin(rgb, size, bold)
    local key = hexc(rgb) .. size .. tostring(bold)
    local s = text_cache[key]
    if not s then
        s = deep_copy(Skin.staticSkin())
        s.skinData.params.textWrapping = false
        for _, st in pairs(s.skinData.states) do
            for i in pairs(st) do st[i].text = text_style(hexc(rgb), bold and FONT_BOLD or FONT, size, "middle") end
        end
        text_cache[key] = s
    end
    return s
end

-- Place a texture at a canvas rect.
local function put_pic(wdg, file, color, x, y, w, h)
    local s = ws()
    local pw, ph = math.max(1, math.floor(w * s + 0.5)), math.max(1, math.floor(h * s + 0.5))
    local key = file .. color .. pw .. ph
    if wdg.__k ~= key then
        wdg:setSkin(pic_skin(WHEEL_DIR .. file, color, pw, ph))
        wdg.__k = key
    end
    wdg:setBounds(math.floor(x * s + 0.5), math.floor(y * s + 0.5), pw, ph)
    wdg:setVisible(true)
end

local function put_text(wdg, text, rgb, size, bold, cx, cy, w, h)
    local s = ws()
    local px_size = math.max(8, math.floor(size * s * 1.33 + 0.5))
    local key = hexc(rgb) .. px_size .. tostring(bold)
    if wdg.__k ~= key then
        wdg:setSkin(text_skin(rgb, px_size, bold))
        wdg.__k = key
    end
    wdg:setText(text)
    wdg:setBounds(math.floor((cx - w / 2) * s + 0.5), math.floor((cy - h / 2) * s + 0.5), math.floor(w * s), math.floor(h * s))
    wdg:setVisible(true)
end

local function hide_w(wdg) if wdg then wdg:setVisible(false) end end

-- Shorten to n characters, keeping the case.
local function clip(text, n)
    text = tostring(text or "")
    if #text <= n then return text end
    return text:sub(1, n - 1) .. "…"
end

-- Labels on the ring are upper case.
local function short(text, n)
    return clip(tostring(text or ""):upper(), n)
end

render_wheel = function()
    if not (w_wheel and wheel.open and WL) then return end
    local ok, err = pcall(function()
        local G = WL.geom
        local c = WL.canvas / 2
        local acc = accent()
        local op = settings.wheel_opacity
        local n = #wheel.entries
        local rm = (G.r_in + G.r_out) / 2

        for i = 1, G.max_ring do
            local e = wheel.entries[i]
            if e and n >= 2 then
                local r = WL.ring[n][i]
                local base = "r" .. n .. "_" .. i
                local hot = wheel.hl_main == i and not wheel.hl_arc
                local owner = wheel.arc and wheel.arc.owner == i
                if hot then
                    put_pic(WW.ring_glow[i], base .. "_glow.png", hexc(acc, 150), r.x, r.y, r.w, r.h)
                else
                    hide_w(WW.ring_glow[i])
                end
                local fill = hot and hexc(acc, 240) or (owner and hexc(acc, 110 * op) or hexc(INK_RGB, 214 * op))
                local line = (hot or owner) and hexc(acc, 255) or hexc(acc, 80)
                if e.danger and not hot then line = hexc(BAD_RGB, 170) end
                put_pic(WW.ring_fill[i], base .. "_fill.png", fill, r.x, r.y, r.w, r.h)
                put_pic(WW.ring_line[i], base .. "_line.png", line, r.x, r.y, r.w, r.h)
                local a = math.rad(slot_mid(i, n))
                local ix, iy = c + (rm - 6) * math.cos(a), c + (rm - 6) * math.sin(a)
                local isz = n > 8 and 34 or 40
                local fg = hot and INK_RGB or (e.danger and BAD_RGB or TEXT_RGB)
                put_pic(WW.ring_icon[i], "icons/" .. e.icon .. ".png", hexc(fg), ix - isz / 2, iy - isz / 2 - 9, isz, isz)
                put_text(WW.ring_label[i], short(e.label, n > 8 and 10 or 13), fg, n > 8 and 9 or 10, true,
                    ix, iy + isz / 2 + 2, 120, 18)
                if e.group then
                    local gx, gy = c + (G.r_out - 10) * math.cos(a), c + (G.r_out - 10) * math.sin(a)
                    put_text(WW.ring_mark[i], "•", (hot or owner) and (hot and INK_RGB or acc) or acc, 12, true, gx, gy, 16, 16)
                else
                    hide_w(WW.ring_mark[i])
                end
            else
                hide_w(WW.ring_glow[i]); hide_w(WW.ring_fill[i]); hide_w(WW.ring_line[i])
                hide_w(WW.ring_icon[i]); hide_w(WW.ring_label[i]); hide_w(WW.ring_mark[i])
            end
        end

        local arc = wheel.arc
        for j = 1, MAX_ARC do
            local e = arc and arc.entries[j]
            if e then
                local a0 = arc.start + (j - 1) * G.child_span
                local k = math.floor((a0 % 360) / G.arc_step + 0.5) % (360 / G.arc_step)
                local r = WL.arc[k]
                local base = "a" .. k
                local hot = wheel.hl_arc == j
                if hot then
                    put_pic(WW.arc_glow[j], base .. "_glow.png", hexc(acc, 140), r.x, r.y, r.w, r.h)
                else
                    hide_w(WW.arc_glow[j])
                end
                put_pic(WW.arc_fill[j], base .. "_fill.png", hot and hexc(acc, 245) or hexc(INK_RGB, 226 * op), r.x, r.y, r.w, r.h)
                put_pic(WW.arc_line[j], base .. "_line.png", e.danger and hexc(BAD_RGB, 180) or hexc(acc, hot and 255 or 100), r.x, r.y, r.w, r.h)
                local mid = math.rad(a0 + G.child_span / 2)
                local am = (G.sub_in + G.sub_out) / 2
                local ix, iy = c + (am - 4) * math.cos(mid), c + (am - 4) * math.sin(mid)
                local fg = hot and INK_RGB or (e.danger and BAD_RGB or TEXT_RGB)
                put_pic(WW.arc_icon[j], "icons/" .. e.icon .. ".png", hexc(fg), ix - 15, iy - 22, 30, 30)
                put_text(WW.arc_label[j], short(e.label, 11), fg, 8, true, ix, iy + 14, 96, 16)
            else
                hide_w(WW.arc_glow[j]); hide_w(WW.arc_fill[j]); hide_w(WW.arc_line[j])
                hide_w(WW.arc_icon[j]); hide_w(WW.arc_label[j])
            end
        end

        -- hub
        local hr = WL.hub
        put_pic(WW.hub_fill, "hub_fill.png", hexc(INK_RGB, 236 * math.max(op, 0.8)), hr.x, hr.y, hr.w, hr.h)
        put_pic(WW.hub_line, "hub_line.png", wheel.on_hub and hexc(acc, 255) or hexc(acc, 190), hr.x, hr.y, hr.w, hr.h)
        if WW.emblem then
            put_pic(WW.emblem, "../emblem-64.png", "0xffffffff", c - 28, c - 74, 56, 56)
        end
        local frame = wheel.stack[#wheel.stack]
        local title, sub
        local cur = (wheel.hl_arc and arc and arc.entries[wheel.hl_arc]) or (wheel.hl_main and wheel.entries[wheel.hl_main])
        if not in_multiplayer() then
            title, sub = "VECTOR STRIKE", "Join a Vector Strike server"
        elseif not state.menu then
            title, sub = "VECTOR STRIKE", "Reading F10..."
        elseif wheel.armed and cur then
            title, sub = "AGAIN TO CONFIRM", short(cur.label, 24)
        elseif cur then
            local owner_e = wheel.hl_arc and wheel.entries[wheel.hl_main] or nil
            title = owner_e and (short(owner_e.label, 10) .. " › " .. short(cur.label, 12)) or short(cur.name or cur.label, 22)
            sub = cur.hub or ""
        elseif wheel.on_hub then
            title, sub = #wheel.stack > 1 and "‹ BACK" or "CLOSE", ""
        else
            title = short(frame.title, 22)
            local parts = { airframe() }
            local s = state.status
            if type(s) == 'table' then parts[#parts + 1] = tostring(s.points or 0) .. " pts" end
            sub = table.concat(parts, "  ·  ")
        end
        put_text(WW.hub_title, title, wheel.armed and BAD_RGB or acc, 11, true, c, c + 0, 176, 22)
        put_text(WW.hub_sub, clip(sub, 34), DIM_RGB, 8, false, c, c + 22, 176, 18)
        local hint = ""
        if wheel.ptr and wheel.ptr.source == "keys" then
            hint = NAV_HINTS[settings.wheel_nav] or ""
        elseif wheel.hl_main or wheel.hl_arc then
            hint = "click · or tap the key"
        end
        put_text(WW.hub_hint, hint, DIM_RGB, 7, false, c, c + 42, 196, 16)

        -- the server's latest answer, under the wheel, for a few seconds
        local a = state.answer
        if a and a.clock and os.clock() - a.clock < 12 then
            local sw_, sh_ = WL.strip.w, WL.strip.h
            local sx, sy = c - sw_ / 2, WL.canvas - 8
            put_pic(WW.strip_fill, "strip_fill.png", hexc(INK_RGB, 232), sx, sy, sw_, sh_)
            put_pic(WW.strip_line, "strip_line.png", hexc(acc, 160), sx, sy, sw_, sh_)
            put_text(WW.strip_tag, "SERVER", acc, 9, true, sx + 46, sy + sh_ / 2, 80, 20)
            put_text(WW.strip_text, clip(a.text, 70), TEXT_RGB, 9, false, sx + 46 + (sw_ - 92) / 2 + 30, sy + sh_ / 2, sw_ - 110, 20)
        else
            hide_w(WW.strip_fill); hide_w(WW.strip_line); hide_w(WW.strip_tag); hide_w(WW.strip_text)
        end
    end)
    if not ok then logmsg("wheel render errored: " .. tostring(err)) end
end

local function draw_pointer()
    local p = wheel.ptr
    if not (p and p.source == "head" and WL) then
        hide_w(WW.dot); hide_w(WW.dot_glow)
        return
    end
    local G = WL.geom
    local c = WL.canvas / 2
    local r = math.sqrt(p.x * p.x + p.y * p.y)
    local lim = G.sub_out + 12
    local x, y = p.x, p.y
    if r > lim then x, y = x / r * lim, y / r * lim end
    local acc = accent()
    pcall(function()
        put_pic(WW.dot_glow, "dot_glow.png", hexc(acc, 120), c + x - WL.dot.glow_r, c + y - WL.dot.glow_r, WL.dot.glow_r * 2, WL.dot.glow_r * 2)
        put_pic(WW.dot, "dot.png", hexc(acc, 255), c + x - WL.dot.r, c + y - WL.dot.r, WL.dot.r * 2, WL.dot.r * 2)
    end)
end

-- Mouse coordinates from dxgui are screen coordinates (DCS's own
-- me_contextMenu.lua feeds them to FindWidgetAtScreenPoint); convert to
-- canvas units from the hub. Falls back to widget-local in case a build ever
-- hands those over instead.
local function mouse_to_canvas(x, y)
    local s = ws()
    local ww = WL.canvas * s
    local lx, ly = x, y
    if x >= wheel_origin.x and x <= wheel_origin.x + ww and y >= wheel_origin.y and y <= wheel_origin.y + ww then
        lx, ly = x - wheel_origin.x, y - wheel_origin.y
    end
    return lx / s - WL.canvas / 2, ly / s - WL.canvas / 2
end

-- Every frame while open: head pointer, dwell, confirm timeout.
wheel_update = function(now)
    if not wheel.open then return end
    if wheel.armed and now > (wheel.armed_until or 0) then
        wheel.armed = nil
        render_wheel()
    end
    if settings.wheel_head and WL then
        local yaw, pitch = head_angles()
        if yaw and wheel.base_yaw then
            local moved = math.abs(((yaw - (wheel.last_yaw or yaw)) + 540) % 360 - 180)
                + math.abs(pitch - (wheel.last_pitch or pitch))
            wheel.last_yaw, wheel.last_pitch = yaw, pitch
            -- Keys are driving: hold the head off until it clearly moves.
            local kh = wheel.key_hold
            if kh then
                if kh.yaw and (math.abs(((yaw - kh.yaw) + 540) % 360 - 180) > 4 or math.abs(pitch - kh.pitch) > 4) then
                    wheel.key_hold = nil
                else
                    moved = 0
                end
            end
            -- Only take over from the mouse when the head actually moves.
            if moved > 0.05 or (wheel.ptr and wheel.ptr.source == "head") or not wheel.ptr then
                local dx = ((yaw - wheel.base_yaw + 540) % 360) - 180
                local dy = -(pitch - wheel.base_pitch)
                local G = WL.geom
                local k = ((G.r_in + G.r_out) / 2) / settings.wheel_reach
                if moved > 0.05 or (wheel.ptr and wheel.ptr.source == "head") then
                    point_at(dx * k, dy * k, "head", now)
                end
            end
        end
    end
    draw_pointer()
    if settings.wheel_dwell > 0 and wheel.ptr and wheel.ptr.source == "head"
        and (wheel.hl_main or wheel.hl_arc) and now - (wheel.hl_since or now) >= settings.wheel_dwell then
        wheel.hl_since = math.huge   -- once per look
        fire_current()
    end
end

create_wheel = function()
    WW = { ring_glow = {}, ring_fill = {}, ring_line = {}, ring_icon = {}, ring_label = {}, ring_mark = {},
           arc_glow = {}, arc_fill = {}, arc_line = {}, arc_icon = {}, arc_label = {} }
    pic_cache, text_cache = {}, {}
    if not WL then return end
    local s = ws()
    w_wheel = Window.new(0, 0, math.floor(WL.canvas * s), math.floor((WL.canvas + 44) * s), "")
    w_wheel:setSkin(skins.hidden)
    pcall(function() w_wheel:setZOrder(114) end)
    local function st()
        local w = Static.new("")
        w_wheel:insertWidget(w)
        w:setVisible(false)
        return w
    end
    -- Insertion order is drawing order.
    for i = 1, WL.geom.max_ring do WW.ring_glow[i] = st() end
    for j = 1, MAX_ARC do WW.arc_glow[j] = st() end
    for i = 1, WL.geom.max_ring do WW.ring_fill[i] = st() end
    for j = 1, MAX_ARC do WW.arc_fill[j] = st() end
    for i = 1, WL.geom.max_ring do WW.ring_line[i] = st() end
    for j = 1, MAX_ARC do WW.arc_line[j] = st() end
    WW.hub_fill, WW.hub_line = st(), st()
    for i = 1, WL.geom.max_ring do WW.ring_icon[i] = st(); WW.ring_label[i] = st(); WW.ring_mark[i] = st() end
    for j = 1, MAX_ARC do WW.arc_icon[j] = st(); WW.arc_label[j] = st() end
    if skins.emblem then WW.emblem = st() end
    WW.hub_title, WW.hub_sub, WW.hub_hint = st(), st(), st()
    WW.strip_fill, WW.strip_line, WW.strip_tag, WW.strip_text = st(), st(), st(), st()
    WW.dot_glow, WW.dot = st(), st()

    -- A transparent pad over everything takes the mouse.
    local pad = Button.new("")
    local ps = deep_copy(Skin.buttonSkin())
    for _, stt in pairs(ps.skinData.states) do
        for i in pairs(stt) do stt[i].bkg = nil; stt[i].text = text_style("0x00000000", FONT, 8) end
    end
    pad:setSkin(ps)
    pad:setBounds(0, 0, math.floor(WL.canvas * s), math.floor((WL.canvas + 44) * s))
    pad:addMouseMoveCallback(function(self, x, y)
        local ok, err = pcall(function()
            local cx, cy = mouse_to_canvas(x, y)
            wheel.key_hold = nil
            point_at(cx, cy, "mouse")
        end)
        if not ok then logmsg("wheel mouse errored: " .. tostring(err)) end
    end)
    pad:addMouseUpCallback(function(self, x, y)
        local ok, err = pcall(function()
            local cx, cy = mouse_to_canvas(x, y)
            point_at(cx, cy, "mouse")
            if wheel.on_hub then wheel_back() else fire_current() end
        end)
        if not ok then logmsg("wheel click errored: " .. tostring(err)) end
    end)
    w_wheel:insertWidget(pad)
    WW.pad = pad
    w_wheel:setVisible(false)
    wheel.open = false

    -- Remember where the GUI last saw the mouse, for "open at the cursor".
    if not state.mouse_hooked then
        state.mouse_hooked = true
        for _, kind in ipairs({ "move", "down" }) do
            pcall(function()
                dxgui.AddMouseCallback(kind, function(x, y)
                    if type(x) == 'number' and type(y) == 'number' then last_mouse = { x = x, y = y } end
                end)
            end)
        end
    end
end

destroy_wheel = function()
    close_wheel()
    if w_wheel then pcall(function() w_wheel:kill() end) end
    w_wheel, WW = nil, {}
end

-- ── Wheel editor (the panel's WHEEL tab) ──

-- Pin or unpin an F10 command (the star in the MENU tab): it goes on this
-- airframe's wheel, at the top level.
local function find_pin(items, path)
    local k = path_key(path)
    for i, it in ipairs(items) do
        if type(it) == 'table' and it.kind == "f10" and type(it.path) == 'table' and path_key(it.path) == k then
            return items, i
        end
        if type(it) == 'table' and it.kind == "group" then
            local l, j = find_pin(list(it.children), path)
            if l then return l, j end
        end
    end
end

pin_index = function(path)
    local w = wheel_def()
    local l, i = find_pin(w.items, path)
    return i
end

toggle_pin = function(path, label)
    local w = editable_wheel()
    local l, i = find_pin(w.items, path)
    if l then
        table.remove(l, i)
        set_note("Taken off the wheel: " .. label, false)
    else
        table.insert(w.items, 1, { kind = "f10", label = label, path = copy_path(path) })
        set_note("On the wheel (" .. airframe() .. "): " .. label, false)
    end
    save_wheels()
end

local function swap(t, i, j)
    if t[i] and t[j] then t[i], t[j] = t[j], t[i] end
end

local function next_icon(cur)
    local icons = icon_list()
    for i, name in ipairs(icons) do
        if name == cur then return icons[i % #icons + 1] end
    end
    return icons[1]
end

local function item_title(it)
    local e = entry_of(it)
    if it.kind == "info" and INFO[it.what] then return INFO[it.what].name, "live info" end
    if it.kind == "panel" and PANEL_TABS[it.tab] then return PANEL_TABS[it.tab].label, "opens the panel" end
    if it.kind == "f10menu" then return tostring(it.label or it.path[#it.path]), e and "F10 menu, opens an arc" or "F10 menu not in this slot" end
    if it.kind == "group" then return tostring(it.label or "GROUP"), #list(it.children) .. " in this group" end
    return tostring(it.label or "?"), "F10 command"
end

local function custom_groups(items)
    local g = {}
    for i, it in ipairs(items) do
        if type(it) == 'table' and it.kind == "group" then g[#g + 1] = it end
    end
    return g
end

local GROUP_NAMES = { "FAVOURITES", "LOGISTICS", "COMBAT", "SUPPORT", "QUICK", "GROUP" }

renderers.wheel = function()
    local rows = {}
    local width = content_width()
    if not WL then
        add_text(rows, "The wheel's art is missing -- re-run the Vector Strike installer.", skins.bad)
        return rows
    end
    local w, custom = wheel_def()
    rows[#rows + 1] = { text = "WHEEL FOR " .. airframe():upper(), skin = skins.head }
    add_text(rows, custom and "Your own layout. Changes apply the next time the wheel opens."
        or "The default for this kind of aircraft. Change anything and it becomes yours.", skins.label)
    if custom then
        rows[#rows + 1] = { button = true, x = 0, w = px(150), skin = skins.tool, text = "RESET TO DEFAULT",
                            action = function()
                                cfg.wheels[airframe()] = nil
                                save_wheels()
                                render()
                            end }
    end
    rows[#rows + 1] = { text = "", h = px(4) }

    local bw = px(30)
    local function controls(list_, i, extra)
        -- ▲ ▼ ICON (extra) ✕ at the right of the row just added
        local btns = {
            { "▲", function() swap(list_, i, i - 1) end },
            { "▼", function() swap(list_, i, i + 1) end },
            { "ICON", function() list_[i].icon = next_icon(list_[i].icon or (entry_of(list_[i]) or {}).icon) end, px(46) },
        }
        for _, x in ipairs(extra or {}) do btns[#btns + 1] = x end
        btns[#btns + 1] = { "✕", function() table.remove(list_, i) end }
        local total = 0
        for _, b in ipairs(btns) do total = total + (b[3] or bw) + px(3) end
        local x = width - total
        for _, b in ipairs(btns) do
            local fn = b[2]
            rows[#rows + 1] = { button = true, same_line = true, x = x, w = b[3] or bw, skin = skins.tool, text = b[1],
                                action = function()
                                    -- editing the default makes it the player's own
                                    if not custom then
                                        local own = editable_wheel()
                                        list_ = (list_ == w.items) and own.items or list_
                                    end
                                    fn()
                                    save_wheels()
                                    render()
                                end }
            x = x + (b[3] or bw) + px(3)
        end
        return total
    end

    local items = w.items
    local groups = custom_groups(items)
    for i, it in ipairs(items) do
        if type(it) == 'table' then
            local title, kind = item_title(it)
            local e = entry_of(it)
            local icon = it.icon or (e and e.icon) or "generic"
            rows[#rows + 1] = { pic = WHEEL_DIR .. "icons/" .. icon .. ".png", w = px(20), h = px(22) }
            local extra = {}
            if it.kind == "f10" and #groups > 0 then
                extra[1] = { "→ GROUP", function()
                    local g = custom_groups(items)[1]
                    for gi, gg in ipairs(custom_groups(items)) do
                        if gg.next_target then g = gg end
                    end
                    g.children = list(g.children)
                    g.children[#g.children + 1] = table.remove(items, i)
                end, px(70) }
            end
            if it.kind == "group" then
                extra[1] = { "RENAME", function()
                    local cur = tostring(it.label or "")
                    local nxt = GROUP_NAMES[1]
                    for gi, nm in ipairs(GROUP_NAMES) do
                        if nm == cur then nxt = GROUP_NAMES[gi % #GROUP_NAMES + 1] end
                    end
                    it.label = nxt
                end, px(70) }
            end
            local used = controls(items, i, extra)
            -- the title goes between the icon and the buttons
            table.insert(rows, #rows - (#extra + 3), { text = "  " .. title .. "   -- " .. kind, skin = e and skins.text or skins.label,
                                                       x = px(24), w = width - px(24) - used - px(6), same_line = true })
            if it.kind == "group" then
                for ci, ch in ipairs(list(it.children)) do
                    local ct = item_title(ch)
                    local ce = entry_of(ch)
                    rows[#rows + 1] = { pic = WHEEL_DIR .. "icons/" .. (ch.icon or (ce and ce.icon) or "generic") .. ".png",
                                        x = px(24), w = px(20), h = px(22) }
                    local cused = controls(it.children, ci, { { "OUT", function()
                        items[#items + 1] = table.remove(it.children, ci)
                    end, px(46) } })
                    table.insert(rows, #rows - 4, { text = "  " .. ct, skin = skins.text, x = px(48), w = width - px(48) - cused - px(6), same_line = true })
                end
            end
        end
    end
    if #items == 0 then add_text(rows, "The wheel is empty. Add something below.", skins.label) end
    if #items > 10 then add_text(rows, "Only 10 fit on the ring; the rest sit behind MORE.", skins.warn) end

    rows[#rows + 1] = { text = "", h = px(6) }
    rows[#rows + 1] = { text = "ADD TO THE WHEEL", skin = skins.head }
    local quarter = math.floor((width - px(9)) / 4)
    local adders = { { "F10 MENU", "f10" }, { "LIVE INFO", "info" }, { "PANEL", "panel" }, { "NEW GROUP", "group" } }
    for ai, a in ipairs(adders) do
        rows[#rows + 1] = { button = true, same_line = ai > 1, x = (ai - 1) * (quarter + px(3)), w = quarter,
                            skin = state.wheel_add == a[2] and skins.tab_on or skins.tool, text = "+ " .. a[1],
                            action = function()
                                if a[2] == "group" then
                                    local own = editable_wheel()
                                    local n = #custom_groups(own.items) + 1
                                    own.items[#own.items + 1] = { kind = "group", label = GROUP_NAMES[math.min(n, #GROUP_NAMES)], children = {} }
                                    save_wheels()
                                    state.wheel_add = nil
                                else
                                    state.wheel_add = state.wheel_add ~= a[2] and a[2] or nil
                                end
                                render()
                            end }
    end
    local function add(item)
        local own = editable_wheel()
        own.items[#own.items + 1] = item
        save_wheels()
        render()
    end
    if state.wheel_add == "f10" then
        local roots = f10_roots()
        if #roots == 0 then add_text(rows, "Get in a slot to see its F10 menus.", skins.label) end
        for _, r in ipairs(roots) do
            rows[#rows + 1] = { button = true, skin = skins.row, text = "  + " .. r .. "  (opens as an arc)",
                                action = function() add({ kind = "f10menu", label = r, path = { r } }) end }
        end
        add_text(rows, "Single F10 commands: use the ☆ next to them in the MENU tab.", skins.label)
    elseif state.wheel_add == "info" then
        for _, what in ipairs(INFO_ORDER) do
            rows[#rows + 1] = { button = true, skin = skins.row, text = "  + " .. INFO[what].name,
                                action = function() add({ kind = "info", what = what }) end }
        end
    elseif state.wheel_add == "panel" then
        for _, tab in ipairs({ "menu", "cargo", "status", "dash", "ewr", "log", "wiki", "wheel" }) do
            rows[#rows + 1] = { button = true, skin = skins.row, text = "  + " .. PANEL_TABS[tab].label,
                                action = function() add({ kind = "panel", tab = tab }) end }
        end
    end
    return rows
end
end
wheel_module()

-- ── Wiki ─────────────────────────────────────────────────────────────
-- The player wiki (the pages bfwiki shows at wiki.vectorstrike.org), read
-- in the panel. The same data as the web wiki: the pages from
-- /api/wiki/pages/<slug>, this server's numbers from /api/wiki/facts. Two
-- routes are the panel's own (bfdb/src/cockpit_wiki.rs): the index, with
-- each page's `updated_at` so a page is fetched again only when it changed,
-- and the pictures, which dxgui can only show from a local PNG or JPEG.
--
-- Markdown becomes panel rows: headings in the bold skins, paragraphs
-- wrapped to the panel, lists indented, tables and code in the mono font,
-- emphasis dropped. A link to another page is a button under its paragraph;
-- an outside link is written out as its address. The custom blocks the web
-- wiki draws as pictures of the F10 menu, the panel or the wheel are drawn
-- here as the rows and labels they show.
--
-- Pictures: /api/cockpit/wiki/image/<id>/info says what the file for this
-- width will be (PNG or JPEG, and its size), bfcockpit_net.dll's `download`
-- writes it under Mods\Services\BFCockpit\cache\wiki\img, and it is shown at
-- the panel's width with its own shape. Once there, a picture is never
-- fetched again. An SVG diagram comes back rasterised to PNG by bfdb.
--
-- Nothing here waits: every fetch goes through api_call / download and
-- re-renders when it lands, like the other tabs.

local function wiki_module()

-- What can be checked outside DCS (bfcockpit/tools/luatest.lua): pure
-- functions only, no widgets, no network.
local W = {}

local WIKI_DIR = lfs.writedir() .. [[Mods\Services\BFCockpit\cache\wiki\]]
local IMG_DIR = WIKI_DIR .. [[img\]]
local PAGE_DIR = WIKI_DIR .. [[pages\]]
-- Picture widths asked of the server: a few steps, so resizing the panel a
-- little reuses the file already on disk.
local IMG_WIDTHS = { 320, 480, 640, 800, 960, 1280, 1600 }
local INDEX_EVERY = 300   -- seconds between re-reads of the index
local FACTS_EVERY = 300
local SEARCH_DELAY = 0.6  -- seconds after the last keystroke

local wk = {
    nav = { view = "home" },  -- { view = "home" | "section" | "page", section, slug, scroll }
    stack = {},               -- where Back goes
    index = nil,              -- { pages = {...}, sections = {...}, by_slug = {}, dated = bool }
    index_err = nil,
    index_at = -1e9,
    facts = nil,              -- the fact object of /api/wiki/facts
    facts_label = nil,        -- which server's numbers they are
    facts_for = nil,          -- the server they were fetched for
    facts_at = -1e9,
    facts_rev = 0,
    pages = {},               -- slug -> { title, section, updated_at, content }
    page_err = {},            -- slug -> message
    parsed = {},              -- slug -> { key, blocks }
    query = "",
    query_at = 0,
    searched = nil,           -- the query the last full-text answer is for
    hits = nil,
    search_err = nil,
    images = {},              -- "<id>@<width>" -> { state, file, w, h, why }
    img_disk = nil,           -- what is already in IMG_DIR, read once
    inflight = {},
    scroll_top = false,
}
local w_search, w_clear, w_hint

-- ── Pure: text ──

local function trim(s) return (tostring(s or ""):gsub("^%s+", ""):gsub("%s+$", "")) end
W.trim = trim

local ENTITIES = { amp = "&", lt = "<", gt = ">", quot = '"', apos = "'", nbsp = " ",
                   mdash = "—", ndash = "–", hellip = "...", rarr = "→", larr = "←", times = "×", deg = "°" }

-- `{{cfg:path|fallback}}`: path into the fact object, `.` for keys and `[n]`
-- for array indices, as bfwiki/src/lib/cfgTokens.ts reads it.
function W.lookup(facts, path)
    local keys = {}
    for part in (tostring(path) .. "."):gmatch("([^%.]*)%.") do
        local head = part:match("^([^%[]*)")
        if head ~= "" then keys[#keys + 1] = head end
        for idx in part:gmatch("%[([^%]]*)%]") do keys[#keys + 1] = idx end
    end
    local cur = facts
    for _, k in ipairs(keys) do
        if type(cur) ~= 'table' then return nil end
        local n = tonumber(k)
        -- JSON arrays arrive 1-based; [0] is the first element
        if n and #cur > 0 then cur = cur[n + 1] else cur = cur[k] end
        if cur == nil then return nil end
    end
    return cur
end

function W.format_fact(v)
    local t = type(v)
    if t == 'number' then
        if v == math.floor(v) and math.abs(v) < 1e15 then return string.format("%.0f", v) end
        local s = string.format("%.2f", v):gsub("0+$", ""):gsub("%.$", "")
        return s
    elseif t == 'boolean' then
        return v and "yes" or "no"
    elseif t == 'string' then
        return v
    elseif t == 'table' and #v > 0 then
        local out = {}
        for i, x in ipairs(v) do out[i] = W.format_fact(x) or "" end
        return table.concat(out, ", ")
    end
    return nil
end

-- `{{list:path|fallback}}`: a table of a server's deployables, troops or
-- actions, as Markdown (cfgTokens.ts, applyListTokens).
local function num(v)
    if type(v) == 'number' then return W.format_fact(v) end
    if v == nil or type(v) == 'table' or type(v) == 'userdata' then return "" end
    return tostring(v)
end
local function cell(v) return (tostring(v):gsub("|", "\\|"):gsub("\n+", " ")) end
local LIST_SHAPES = {
    deployables = { { "Deployable", "Menu group", "Crates required", "Limit", "Provides" }, function(d)
        local path = type(d.path) == 'table' and d.path or {}
        local name = #path > 0 and tostring(path[#path]) or tostring(d.name or "?")
        local group = {}
        for i = 1, #path - 1 do group[i] = tostring(path[i]) end
        local need = {}
        for _, c in ipairs(type(d.crates) == 'table' and d.crates or {}) do
            if type(c) == 'table' then
                need[#need + 1] = num(c.required) .. "x " .. tostring(c.name or "") .. " (" .. num(c.weight) .. " kg)"
            end
        end
        local tags = {}
        if d.jtac == true then tags[#tags + 1] = "JTAC" end
        if d.ewr == true then tags[#tags + 1] = "EWR" end
        if d.gci == true then tags[#tags + 1] = "GCI" end
        return { "**" .. name .. "**", table.concat(group, " / "), #need > 0 and table.concat(need, ", ") or "—",
                 num(d.limit) ~= "" and num(d.limit) or "—", #tags > 0 and table.concat(tags, ", ") or "—" }
    end },
    troops = { { "Squad", "Cost", "Weight", "Can capture", "Limit" }, function(t)
        return { "**" .. tostring(t.name or "?") .. "**", num(t.cost) ~= "" and num(t.cost) or "0",
                 num(t.weight) .. " kg", t.can_capture == true and "yes" or "no", num(t.limit) ~= "" and num(t.limit) or "—" }
    end },
    actions = { { "Action", "Cost", "Type", "Limit" }, function(a)
        return { "**" .. tostring(a.name or "?") .. "**", num(a.cost) ~= "" and num(a.cost) or "0",
                 type(a.kind) == 'string' and a.kind or "—", num(a.limit) ~= "" and num(a.limit) or "—" }
    end },
}

local function list_table(path, facts)
    local shape = LIST_SHAPES[path:match("^[^%.]+") or ""]
    local v = W.lookup(facts, path)
    if not (shape and type(v) == 'table' and #v > 0) then return nil end
    local lines = { "| " .. table.concat(shape[1], " | ") .. " |" }
    local rule = {}
    for i = 1, #shape[1] do rule[i] = "---" end
    lines[2] = "|" .. table.concat(rule, "|") .. "|"
    for _, row in ipairs(v) do
        if type(row) == 'table' then
            local cells = shape[2](row)
            for i, c in ipairs(cells) do cells[i] = trim(cell(c)) end
            lines[#lines + 1] = "| " .. table.concat(cells, " | ") .. " |"
        end
    end
    return table.concat(lines, "\n")
end

-- Both kinds of token, lists first (a row may hold a cfg token). A token
-- that can't be resolved reads as its fallback, then as its path: never as
-- nothing, which would turn "worth 350 points" into "worth points".
function W.apply_tokens(md, facts)
    md = tostring(md or "")
    if not md:find("{{", 1, true) then return md end
    local function split(inner)
        local path, fallback = inner:match("^([^|]*)|(.*)$")
        if not path then path = inner end
        return trim(path), fallback and trim(fallback) or nil
    end
    md = md:gsub("{{%s*list:([^}]-)}}", function(inner)
        local path, fallback = split(inner)
        local t = list_table(path, facts)
        if t then return t end
        if fallback and fallback ~= "" then return fallback end
        return "_No " .. path:gsub("%.", " ", 1) .. " are configured on this server._"
    end)
    md = md:gsub("{{%s*cfg:([^}]-)}}", function(inner)
        local path, fallback = split(inner)
        local v = W.format_fact(W.lookup(facts, path))
        if v and v ~= "" then return v end
        if fallback then return fallback end
        return path
    end)
    return md
end

-- A link in page `slug` to another page, resolved the way bfwiki's
-- resolveHref does (relative to the page, ".md" dropped), as a slug; nil
-- for an outside link, an anchor, or anything that isn't a page.
function W.resolve(href, slug)
    href = trim(href)
    if href == "" or href:sub(1, 1) == "#" or href:match("^%a[%w%+%.%-]*:") or href:sub(1, 2) == "//" then
        return nil
    end
    href = href:gsub("#.*$", ""):gsub("%?.*$", "")
    if href == "" or href:sub(1, 5) == "/api/" then return nil end
    local parts = {}
    if href:sub(1, 1) ~= "/" then
        for seg in (tostring(slug or "") .. "/"):gmatch("([^/]*)/") do parts[#parts + 1] = seg end
        parts[#parts] = nil  -- the page itself: links resolve against its folder
    end
    for seg in (href .. "/"):gmatch("([^/]*)/") do
        if seg == ".." then
            if #parts > 0 then parts[#parts] = nil end
        elseif seg ~= "." and seg ~= "" then
            parts[#parts + 1] = seg
        end
    end
    local out = table.concat(parts, "/"):gsub("%.[mM][dD]$", ""):gsub("%.markdown$", "")
    if out == "" or not out:match("^[%w%-%._/]+$") then return nil end
    return out
end

-- Inline Markdown reduced to plain text. Returns the text, the links to
-- other pages ({ text, slug }) and the pictures in it ({ alt, src }).
-- Outside links stay in the text as "text (address)".
function W.inline(s, slug, api)
    s = tostring(s or "")
    local keep, links, pics = {}, {}, {}
    local function stash(v)
        keep[#keep + 1] = v
        return "\1" .. #keep .. "\2"
    end
    -- code first: what is inside `...` is shown as it is
    s = s:gsub("(`+)(.-)%1", function(_, code) return stash(trim(code)) end)
    s = s:gsub("\\([%p])", function(c) return stash(c) end)
    s = s:gsub("!%[([^%]]*)%]%(%s*([^%)%s]*)[^%)]*%)", function(alt, src)
        pics[#pics + 1] = { alt = alt, src = src }
        return ""
    end)
    s = s:gsub("%[([^%]]*)%]%(%s*([^%)%s]*)[^%)]*%)", function(text, href)
        local target = W.resolve(href, slug)
        if target then
            links[#links + 1] = { text = trim(text), slug = target }
            return text
        end
        if href:sub(1, 1) == "#" or href == "" then return text end
        if href:sub(1, 5) == "/api/" and api then href = api .. href end
        if trim(text) == href or text == "" then return stash(href) end
        return text .. " (" .. stash(href) .. ")"
    end)
    s = s:gsub("<(https?://[^>%s]+)>", function(u) return stash(u) end)
    s = s:gsub("<[bB][rR]%s*/?>", "\n")
    s = s:gsub("</?%a[^>]*>", "")
    s = s:gsub("%*%*%*(.-)%*%*%*", "%1"):gsub("%*%*(.-)%*%*", "%1"):gsub("__(.-)__", "%1")
    s = s:gsub("~~(.-)~~", "%1")
    s = s:gsub("%*([^%*%s][^%*]-)%*", "%1")
    s = (" " .. s .. " "):gsub("([%s%(%[\"'])_([^_%s][^_]-)_([%s%.,;:!%?%)%]\"'])", "%1%2%3")
    s = s:sub(2, -2)
    s = s:gsub("&(#?%w+);", function(e)
        if ENTITIES[e] then return ENTITIES[e] end
        local n = tonumber(e:match("^#(%d+)$") or "")
        if n and n < 128 then return string.char(n) end
        return "&" .. e .. ";"
    end)
    for _ = 1, 3 do  -- a stash can hold a stash (code inside a link's text)
        s = s:gsub("\1(%d+)\2", function(i) return keep[tonumber(i)] end)
    end
    return s, links, pics
end

-- ── Pure: blocks ──

local CUSTOM = { f10menu = true, dcsmessage = true, cockpitpanel = true, wheel = true,
                 steps = true, statushexes = true, hexlegend = true, mapsymbols = true }

local function is_rule(l) return l:match("^%s*[-*_][-*_%s]*$") and select(2, l:gsub("[-*_]", "")) >= 3 end
local function list_item(l)
    local sp, mark, rest = l:match("^(%s*)([-*+])%s+(.*)$")
    if sp then return #sp:gsub("\t", "    "), nil, rest end
    local sp2, n, rest2 = l:match("^(%s*)(%d+)[.)]%s+(.*)$")
    if sp2 then return #sp2:gsub("\t", "    "), tonumber(n), rest2 end
end
-- |---|:--:| under a table's header row
local function is_table_rule(l)
    return l:match("^[%s|:%-]+$") ~= nil and l:find("-", 1, true) ~= nil and l:find("|", 1, true) ~= nil
end
local function split_row(l)
    l = trim(l):gsub("^|", ""):gsub("|$", "")
    l = l:gsub("\\|", "\1")
    local cells = {}
    for c in (l .. "|"):gmatch("([^|]*)|") do cells[#cells + 1] = trim(c:gsub("\1", "|")) end
    return cells
end
local function starts_block(l, nxt)
    return l:match("^%s*```") or l:match("^%s*~~~") or l:match("^#+%s") or l:match("^%s*>")
        or list_item(l) or is_rule(l) or l:match("^%s*!%[[^%]]*%]%([^%)]*%)%s*$")
        or (nxt and l:find("|", 1, true) and is_table_rule(nxt))
end

-- Markdown to a list of blocks: heading, para, list, code, table, quote,
-- image, rule, and the custom fenced blocks (kind = their language).
function W.parse(md)
    local lines = {}
    md = tostring(md or ""):gsub("\r", ""):gsub("<!%-%-.-%-%->", "")
    for l in (md .. "\n"):gmatch("(.-)\n") do lines[#lines + 1] = l end
    local blocks, i = {}, 1
    while i <= #lines do
        local l = lines[i]
        local fence = l:match("^%s*(```+)") or l:match("^%s*(~~~+)")
        if fence then
            local lang = trim(l:sub(l:find(fence, 1, true) + #fence)):match("^([%w%-_]*)") or ""
            local body = {}
            i = i + 1
            while i <= #lines and not lines[i]:match("^%s*" .. fence:gsub("%p", "%%%0")) do
                body[#body + 1] = lines[i]
                i = i + 1
            end
            i = i + 1
            lang = lang:lower()
            blocks[#blocks + 1] = { kind = CUSTOM[lang] and lang or "code", lang = lang, text = table.concat(body, "\n") }
        elseif trim(l) == "" then
            i = i + 1
        elseif l:match("^#+%s") then
            local h, text = l:match("^(#+)%s+(.-)%s*#*%s*$")
            blocks[#blocks + 1] = { kind = "heading", level = #h, text = text }
            i = i + 1
        elseif is_rule(l) then
            blocks[#blocks + 1] = { kind = "rule" }
            i = i + 1
        elseif l:find("|", 1, true) and lines[i + 1] and is_table_rule(lines[i + 1]) then
            local t = { kind = "table", head = split_row(l), rows = {} }
            i = i + 2
            while i <= #lines and trim(lines[i]) ~= "" and lines[i]:find("|", 1, true) do
                t.rows[#t.rows + 1] = split_row(lines[i])
                i = i + 1
            end
            blocks[#blocks + 1] = t
        elseif l:match("^%s*>") then
            local inner = {}
            while i <= #lines and lines[i]:match("^%s*>") do
                inner[#inner + 1] = lines[i]:gsub("^%s*>%s?", "")
                i = i + 1
            end
            blocks[#blocks + 1] = { kind = "quote", blocks = W.parse(table.concat(inner, "\n")) }
        elseif list_item(l) then
            local items, stack = {}, {}
            while i <= #lines do
                local cur = lines[i]
                local ind, n, rest = list_item(cur)
                -- bullets then numbers (or back) at the top: a new list
                if ind and #items > 0 and ind <= stack[1] and (n ~= nil) ~= (items[1].n ~= nil) then break end
                if ind then
                    while #stack > 0 and ind < stack[#stack] do table.remove(stack) end
                    if #stack == 0 or ind > stack[#stack] then stack[#stack + 1] = ind end
                    local check = rest:match("^%[([ xX])%]%s+")
                    if check then rest = (check == " " and "☐ " or "☑ ") .. rest:gsub("^%[[ xX]%]%s+", "") end
                    items[#items + 1] = { level = #stack - 1, n = n, text = rest }
                    i = i + 1
                elseif trim(cur) == "" then
                    -- a blank line ends the list unless more of it follows
                    local nxt = lines[i + 1]
                    if nxt and (list_item(nxt) or (nxt:match("^%s%s+%S") and #items > 0)) then
                        i = i + 1
                    else
                        break
                    end
                elseif #items > 0 and not starts_block(cur, lines[i + 1]) then
                    items[#items].text = items[#items].text .. " " .. trim(cur)  -- continuation
                    i = i + 1
                else
                    break
                end
            end
            blocks[#blocks + 1] = { kind = "list", items = items }
        elseif l:match("^%s*!%[[^%]]*%]%([^%)]*%)%s*$") then
            local alt, src = l:match("!%[([^%]]*)%]%(%s*([^%)%s]*)")
            blocks[#blocks + 1] = { kind = "image", alt = alt, src = src }
            i = i + 1
        else
            local para = {}
            while i <= #lines and trim(lines[i]) ~= "" and (#para == 0 or not starts_block(lines[i], lines[i + 1])) do
                local cur = lines[i]
                -- two trailing spaces or a backslash: a line break
                local hard = cur:match("  $") or cur:match("\\$")
                para[#para + 1] = trim(cur:gsub("\\$", "")) .. (hard and "\n" or " ")
                i = i + 1
            end
            blocks[#blocks + 1] = { kind = "para", text = trim(table.concat(para)) }
        end
    end
    return blocks
end

-- ── Rows ──
-- ctx: { slug, width, x (indent), open(slug), image(src, alt, x, width) -> rows,
--        skin (override for every text row, e.g. quotes), json(text) -> value }

local function push(rows, r) rows[#rows + 1] = r return r end

-- Wrapped text. With a `prefix` (a list marker) the first line starts with
-- it and the others hang `hang` pixels in, under the text.
local function text_rows(rows, text, x, width, skin, font_px, prefix, hang)
    hang = prefix and (hang or px(14)) or 0
    local lines = wrap(text, width - hang, font_px)
    for k, line in ipairs(lines) do
        if k == 1 and prefix then
            push(rows, { text = prefix .. line, skin = skin, x = x, w = width })
        else
            push(rows, { text = line, skin = skin, x = x + hang, w = width - hang })
        end
    end
    return #lines
end

local function link_buttons(rows, links, ctx, x, width)
    local seen = {}
    for _, lk in ipairs(links) do
        if not seen[lk.slug] then
            seen[lk.slug] = true
            local target = lk.slug
            push(rows, { button = true, skin = skins.row_sub, x = x, w = width,
                         text = "  " .. (lk.text ~= "" and lk.text or target) .. "  >",
                         action = function() ctx.open(target) end })
        end
    end
end

local function pic_rows(rows, pics, ctx, x, width)
    for _, p in ipairs(pics) do
        for _, r in ipairs(ctx.image(p.src, p.alt, x, width)) do push(rows, r) end
    end
end

-- One run of inline text: a lone link is a button, anything else wrapped
-- text with its links as buttons underneath.
local function inline_rows(rows, raw, ctx, x, width, skin, font_px, prefix, hang)
    local text, links, pics = W.inline(raw, ctx.slug, ctx.api)
    local h = prefix and (hang or px(14)) or 0
    if #links == 1 and trim(text) == links[1].text then
        -- nothing but a link: the button is the line
        link_buttons(rows, links, ctx, x + h, width - h)
    else
        if trim(text) ~= "" then text_rows(rows, text, x, width, skin, font_px, prefix, hang) end
        link_buttons(rows, links, ctx, x + h, width - h)
    end
    pic_rows(rows, pics, ctx, x + h, width - h)
end

local function mono_rows(rows, text, x, width)
    local per = math.max(16, math.floor(width / (px(12) * (settings.text_scale or 1) * 0.62)))
    for line in (tostring(text) .. "\n"):gmatch("(.-)\n") do
        line = line:gsub("\t", "    ")
        if line == "" then push(rows, { text = "", skin = skins.mono, mono = true, x = x, w = width }) end
        while #line > 0 do
            push(rows, { text = line:sub(1, per), skin = skins.mono, mono = true, x = x, w = width })
            line = line:sub(per + 1)
        end
    end
    return per
end

local function gap(rows, h) push(rows, { text = "", h = px(h or 6) }) end

local custom_rows  -- forward

function W.rows(blocks, ctx)
    local rows = {}
    local x0 = ctx.x or 0
    local width = ctx.width - x0
    for bi, b in ipairs(blocks) do
        local k = b.kind
        if k == "heading" then
            if bi > 1 then gap(rows, b.level <= 2 and 8 or 4) end
            local skin, size = skins.bold, px(FONT_PX)
            if b.level == 1 then skin, size = skins.h1 or skins.head, px(16)
            elseif b.level == 2 then skin, size = skins.head, px(14) end
            local text, links = W.inline(b.text, ctx.slug, ctx.api)
            text_rows(rows, text, x0, width, ctx.skin or skin, size)
            link_buttons(rows, links, ctx, x0, width)
        elseif k == "para" then
            inline_rows(rows, b.text, ctx, x0, width, ctx.skin or skins.text)
            gap(rows, 4)
        elseif k == "list" then
            for _, it in ipairs(b.items) do
                local ind = x0 + it.level * px(16)
                local mark = it.n and (tostring(it.n) .. ". ") or "•  "
                local hang = it.n and px(10 + 7 * #tostring(it.n)) or px(14)
                inline_rows(rows, it.text, ctx, ind, ctx.width - ind, ctx.skin or skins.text, nil, mark, hang)
            end
            gap(rows, 4)
        elseif k == "code" then
            mono_rows(rows, b.text, x0, width)
            gap(rows, 4)
        elseif k == "table" then
            local head, body = {}, {}
            for c, v in ipairs(b.head) do head[c] = (W.inline(v, ctx.slug, ctx.api)) end
            for r, row in ipairs(b.rows) do
                body[r] = {}
                for c = 1, #head do body[r][c] = (W.inline(row[c] or "", ctx.slug, ctx.api)) end
            end
            local per = math.max(16, math.floor(width / (px(12) * (settings.text_scale or 1) * 0.62)))
            local widths, total = {}, 0
            for c = 1, #head do
                widths[c] = #head[c]
                for _, row in ipairs(body) do widths[c] = math.max(widths[c], #row[c]) end
                total = total + widths[c] + (c > 1 and 2 or 0)
            end
            if total <= per then
                local function line(cells)
                    local out = {}
                    for c = 1, #head do out[c] = cells[c] .. string.rep(" ", widths[c] - #cells[c]) end
                    return (table.concat(out, "  "):gsub("%s+$", ""))
                end
                push(rows, { text = line(head), skin = skins.mono, mono = true, x = x0, w = width })
                push(rows, { text = string.rep("-", total), skin = skins.mono, mono = true, x = x0, w = width })
                for _, row in ipairs(body) do
                    push(rows, { text = line(row), skin = skins.mono, mono = true, x = x0, w = width })
                end
            else
                -- too wide for the panel: one card per row, "Header: value"
                for _, row in ipairs(body) do
                    text_rows(rows, row[1], x0, width, skins.bold)
                    for c = 2, #head do
                        if row[c] ~= "" then
                            text_rows(rows, (head[c] ~= "" and (head[c] .. ": ") or "") .. row[c],
                                x0 + px(12), width - px(12), ctx.skin or skins.text)
                        end
                    end
                    gap(rows, 3)
                end
            end
            gap(rows, 4)
        elseif k == "quote" then
            local sub = {}
            for kk, vv in pairs(ctx) do sub[kk] = vv end
            sub.x, sub.skin = x0 + px(8), skins.answer
            for _, r in ipairs(W.rows(b.blocks, sub)) do push(rows, r) end
        elseif k == "image" then
            pic_rows(rows, { { alt = b.alt, src = b.src } }, ctx, x0, width)
            gap(rows, 4)
        elseif k == "rule" then
            push(rows, { text = string.rep("─", math.max(4, math.floor(width / px(9)))), skin = skins.label, x = x0, w = width, h = px(12) })
        elseif custom_rows[k] then
            local ok, err = pcall(custom_rows[k], rows, b.text, ctx, x0, width)
            if not ok then
                logmsg("wiki: " .. k .. " block in " .. tostring(ctx.slug) .. ": " .. tostring(err))
                mono_rows(rows, b.text, x0, width)
            end
            gap(rows, 6)
        end
    end
    return rows
end

-- ── Pure: the custom blocks ──

local function json_of(ctx, text)
    local ok, v = pcall(ctx.json, text)
    if ok and type(v) == 'table' then return v end
    error("not JSON")
end
local function str(v) return (type(v) == 'string' or type(v) == 'number') and tostring(v) or nil end

custom_rows = {}

-- An F10 menu (or wheel) as an indented tree: a submenu with ">" after it,
-- a command with what F10 answers under it.
local function tree_rows(rows, items, ctx, x, width, depth, wheel)
    for _, it in ipairs(type(items) == 'table' and items or {}) do
        if type(it) == 'table' then
            local ind = x + depth * px(16)
            local label = str(it.label) or str(it.name) or "?"
            local kids = type(it.items) == 'table' and #it.items > 0
            local value = str(it.value) or str(it.info)
            local text
            if wheel then
                text = (depth == 0 and "◯ " or "– ") .. label .. (value and ("   " .. value) or "") .. (kids and "  >" or "")
            else
                text = kids and (label .. "  >") or label
            end
            text_rows(rows, text, ind, x + width - ind, kids and skins.good or skins.text)
            local says = str(it.says)
            if says then
                for _, line in ipairs(wrap(says, x + width - ind - px(28))) do
                    push(rows, { text = "  " .. line, skin = skins.answer, x = ind + px(16), w = x + width - ind - px(16) })
                end
            end
            local note = str(it.note)
            if note then text_rows(rows, note, ind + px(16), x + width - ind - px(16), skins.label) end
            if kids then tree_rows(rows, it.items, ctx, x, width, depth + 1, wheel) end
        end
    end
end

custom_rows.f10menu = function(rows, text, ctx, x, width)
    local m = json_of(ctx, text)
    local root = str(m.root) or "F10 Other"
    push(rows, { text = "F10 RADIO MENU  --  " .. root:gsub("^F10%s*", ""), skin = skins.label, x = x, w = width })
    tree_rows(rows, m.items, ctx, x + px(8), width - px(8), 0, false)
end

custom_rows.wheel = function(rows, text, ctx, x, width)
    local m = json_of(ctx, text)
    push(rows, { text = "THE WHEEL" .. (str(m.title) and ("  --  " .. str(m.title)) or ""), skin = skins.label, x = x, w = width })
    tree_rows(rows, m.items, ctx, x + px(8), width - px(8), 0, true)
end

custom_rows.cockpitpanel = function(rows, text, ctx, x, width)
    local m = json_of(ctx, text)
    push(rows, { text = "THE PANEL" .. (str(m.tab) and ("  --  " .. str(m.tab):upper() .. " TAB") or ""), skin = skins.label, x = x, w = width })
    local ix, iw = x + px(8), width - px(8)
    for _, r in ipairs(type(m.rows) == 'table' and m.rows or {}) do
        if type(r) == 'table' then
            if str(r.heading) then text_rows(rows, str(r.heading), ix, iw, skins.head, px(14)) end
            if str(r.text) then text_rows(rows, str(r.text), ix, iw, skins.text) end
            if str(r.label) and str(r.value) then
                text_rows(rows, str(r.label) .. ":  " .. str(r.value), ix, iw, skins.text)
            end
            if str(r.button) then text_rows(rows, "[ " .. str(r.button) .. " ]", ix, iw, skins.bold) end
            if str(r.says) then
                for _, line in ipairs(wrap(str(r.says), iw - px(28))) do
                    push(rows, { text = "  " .. line, skin = skins.answer, x = ix + px(16), w = iw - px(16) })
                end
            end
            if str(r.note) then text_rows(rows, str(r.note), ix + px(16), iw - px(16), skins.label) end
        end
    end
    if str(m.status) then text_rows(rows, str(m.status), ix, iw, skins.status, px(12)) end
end

custom_rows.dcsmessage = function(rows, text, ctx, x, width)
    push(rows, { text = "ON SCREEN IN DCS", skin = skins.label, x = x, w = width })
    for _, line in ipairs(wrap(text, width - px(20))) do
        push(rows, { text = "  " .. line, skin = skins.answer, x = x + px(8), w = width - px(8) })
    end
end

custom_rows.steps = function(rows, text, ctx, x, width)
    local steps = json_of(ctx, text)
    for n, s in ipairs(steps) do
        if type(s) == 'table' then
            text_rows(rows, n .. ".  " .. (str(s.title) or ""), x, width, skins.bold)
            if str(s.text) then
                local sub = {}
                for kk, vv in pairs(ctx) do sub[kk] = vv end
                sub.x, sub.width = x + px(22), x + width
                for _, r in ipairs(W.rows(W.parse(str(s.text)), sub)) do push(rows, r) end
            end
            if str(s.image) then
                pic_rows(rows, { { alt = str(s.alt) or str(s.title) or "", src = str(s.image) } }, ctx, x + px(22), width - px(22))
            end
            gap(rows, 4)
        end
    end
end

local function bucket(v)
    v = tonumber(v)
    if not v then return nil end
    return v > 66 and "green" or (v >= 33 and "amber" or "red")
end

custom_rows.statushexes = function(rows, text, ctx, x, width)
    local h = json_of(ctx, text)
    local unlimited, focus = {}, nil
    for _, u in ipairs(type(h.unlimited) == 'table' and h.unlimited or {}) do unlimited[tostring(u)] = true end
    if type(h.focus) == 'table' and #h.focus > 0 then
        focus = {}
        for _, f in ipairs(h.focus) do focus[tostring(f)] = true end
    end
    local NAMES = { { "health", "Health" }, { "logi", "Logistics" }, { "supply", "Supply" }, { "fuel", "Fuel" } }
    for _, nm in ipairs(NAMES) do
        local v = h[nm[1]]
        if (type(v) == 'number' or unlimited[nm[1]]) and (not focus or focus[nm[1]]) then
            local val = unlimited[nm[1]] and "unlimited" or (string.format("%d%%", v) .. "  (" .. bucket(v) .. ")")
            push(rows, { text = string.format("  %-10s %s", nm[2], val), skin = skins.mono, mono = true, x = x, w = width })
        end
    end
    if str(h.caption) then text_rows(rows, str(h.caption), x, width, skins.label) end
end

custom_rows.hexlegend = function(rows, text, ctx, x, width)
    for _, r in ipairs({ { "Green", "Above 66% — fine." }, { "Amber", "33–66% — getting thin." },
                         { "Red", "Below 33% — critical." },
                         { "Gold outline", "That resource is unlimited — it never runs dry." } }) do
        text_rows(rows, r[1] .. ":  " .. r[2], x, width, skins.text)
    end
end

custom_rows.mapsymbols = function(rows, text, ctx, x, width)
    for _, r in ipairs(json_of(ctx, text)) do
        if type(r) == 'table' then
            local side = str(r.side)
            text_rows(rows, (str(r.name) or str(r.icon) or "?") .. (side and ("  (" .. side .. ")") or ""), x, width,
                side == "blue" and skins.blue or (side == "red" and skins.red or skins.bold))
            if str(r.text) then text_rows(rows, str(r.text), x + px(14), width - px(14), skins.text) end
        end
    end
end

-- ── Index, pages, facts ──

local function api_root() return (tostring(cfg.api):gsub("/+$", "")) end

local function server_key() return tostring(cfg.instance or server_name() or "") end

local function page_file(slug) return PAGE_DIR .. slug:gsub("[^%w%-%._]", "~") .. ".lua" end

local function mkdirs()
    if wk.dirs_made then return end
    wk.dirs_made = true
    local base = lfs.writedir() .. [[Mods\Services\BFCockpit\]]
    for _, d in ipairs({ base, base .. [[cache\]], WIKI_DIR, IMG_DIR, PAGE_DIR }) do
        pcall(lfs.mkdir, (d:gsub("\\$", "")))
    end
end

local function load_page_file(slug)
    local chunk = loadfile(page_file(slug))
    if not chunk then return nil end
    setfenv(chunk, {})
    local ok, p = pcall(chunk)
    if ok and type(p) == 'table' and type(p.content) == 'string' then return p end
    return nil
end

local function save_page_file(slug, p)
    mkdirs()
    local ok, err = pcall(function()
        local f, e = io.open(page_file(slug), "w")
        if not f then error(tostring(e)) end
        f:write("return " .. serialize({ title = p.title, section = p.section, updated_at = p.updated_at, content = p.content }) .. "\n")
        f:close()
    end)
    if not ok then logmsg("wiki: could not cache " .. slug .. ": " .. tostring(err)) end
end

local function index_entry(slug)
    return wk.index and wk.index.by_slug[slug] or nil
end

local function set_index(pages, sections, dated)
    local idx = { pages = {}, sections = {}, by_slug = {}, dated = dated }
    local seen = {}
    for _, p in ipairs(list(pages)) do
        if type(p) == 'table' and present(p.slug) then
            local e = { slug = tostring(p.slug), title = present(p.title) and tostring(p.title) or tostring(p.slug),
                        section = present(p.section) and tostring(p.section) or "Other",
                        order = tonumber(p.order) or 0, updated_at = present(p.updated_at) and tostring(p.updated_at) or nil }
            idx.pages[#idx.pages + 1] = e
            idx.by_slug[e.slug] = e
            if not seen[e.section] then seen[e.section] = true; idx.sections[#idx.sections + 1] = e.section end
        end
    end
    -- the server's own section order when it gives one
    if type(sections) == 'table' and #sections > 0 then
        local ordered, have = {}, {}
        for _, s in ipairs(sections) do
            if present(s) and seen[tostring(s)] and not have[tostring(s)] then
                ordered[#ordered + 1] = tostring(s); have[tostring(s)] = true
            end
        end
        for _, s in ipairs(idx.sections) do if not have[s] then ordered[#ordered + 1] = s end end
        idx.sections = ordered
    end
    wk.index = idx
end

local function fetch_index()
    if wk.inflight.index then return end
    wk.inflight.index = true
    api_call("GET", "/api/cockpit/wiki/index", nil, nil, false, function(data, err, status)
        if type(data) == 'table' and type(data.pages) == 'table' then
            wk.inflight.index = nil
            wk.index_err = nil
            set_index(data.pages, data.sections, true)
            redraw()
            return
        end
        if status ~= 404 then
            wk.inflight.index = nil
            wk.index_err = err
            redraw()
            return
        end
        -- a bfdb from before the panel's own index: the web wiki's list,
        -- which has no dates, so pages are cached for this session only
        api_call("GET", "/api/wiki/pages", nil, nil, false, function(d2, e2)
            wk.inflight.index = nil
            if type(d2) == 'table' then
                wk.index_err = nil
                set_index(d2, nil, false)
            else
                wk.index_err = e2
            end
            redraw()
        end)
    end)
end

local function fetch_facts()
    if wk.inflight.facts then return end
    wk.inflight.facts = true
    local key = server_key()
    api_call("GET", "/api/wiki/facts", nil, nil, false, function(data)
        wk.inflight.facts = nil
        wk.facts_for = key
        -- no numbers is fine: every token has its fallback
        if type(data) == 'table' and type(data.facts) == 'table' then
            wk.facts = data.facts
            local inst = type(data.instance) == 'table' and data.instance or {}
            wk.facts_label = present(inst.label) and tostring(inst.label) or (present(inst.id) and tostring(inst.id) or nil)
        end
        wk.facts_rev = wk.facts_rev + 1
        redraw()
    end)
end

-- The page's text as it is now, from memory, the disk cache or the server.
-- nil while it is being fetched.
local function page_now(slug)
    local e = index_entry(slug)
    local want = e and e.updated_at or nil
    local p = wk.pages[slug]
    local dated = wk.index and wk.index.dated
    if p and (not dated or not want or p.updated_at == want) then return p end
    if dated and want and not p then
        local disk = load_page_file(slug)
        if disk and disk.updated_at == want then
            wk.pages[slug] = disk
            return disk
        end
    end
    if not wk.inflight["page:" .. slug] and not wk.page_err[slug] then
        wk.inflight["page:" .. slug] = true
        api_call("GET", "/api/wiki/pages/" .. slug, nil, nil, false, function(data, err, status)
            wk.inflight["page:" .. slug] = nil
            if type(data) == 'table' and present(data.content) then
                local got = { title = present(data.title) and tostring(data.title) or slug,
                              section = present(data.section) and tostring(data.section) or "",
                              updated_at = present(data.updated_at) and tostring(data.updated_at) or nil,
                              content = tostring(data.content) }
                wk.pages[slug] = got
                wk.parsed[slug] = nil
                if got.updated_at then save_page_file(slug, got) end
            else
                wk.page_err[slug] = status == 404 and ("There is no page \"" .. slug .. "\" in this wiki.") or err
            end
            redraw()
        end)
    end
    return p  -- a stale copy is better than nothing while the new one comes
end

-- ── Pictures ──

local function img_width(w)
    for _, s in ipairs(IMG_WIDTHS) do if s >= w then return s end end
    return IMG_WIDTHS[#IMG_WIDTHS]
end

local function scan_img_dir()
    wk.img_disk = {}
    local ok = pcall(function()
        for f in lfs.dir(IMG_DIR) do
            local id, bw, w, h = f:match("^([%x%-]+)%-(%d+)%-(%d+)x(%d+)%.%a+$")
            if id then wk.img_disk[id .. "@" .. bw] = { file = IMG_DIR .. f, w = tonumber(w), h = tonumber(h) } end
        end
    end)
    if not ok then wk.img_disk = {} end
end

local pic_skins, pic_skin_count = {}, 0

local function picture_skin(file, w, h)
    local key = file .. "|" .. w .. "|" .. h
    local s = pic_skins[key]
    if s then return s end
    if pic_skin_count > 200 then pic_skins, pic_skin_count = {}, 0 end
    s = deep_copy(Skin.staticSkin())
    for _, st in pairs(s.skinData.states) do
        for i in pairs(st) do
            st[i].picture = { file = file, color = "0xffffffff", horzAlign = { type = "min", offset = 0 },
                              vertAlign = { type = "min", offset = 0 }, size = { horz = w, vert = h }, userTexSampler = 0 }
        end
    end
    pic_skins[key] = s
    pic_skin_count = pic_skin_count + 1
    return s
end

local function start_image(key, id, bw)
    local img = { state = "info" }
    wk.images[key] = img
    api_call("GET", "/api/cockpit/wiki/image/" .. id .. "/info", { w = tostring(bw) }, nil, false, function(info, err)
        if type(info) ~= 'table' or not present(info.url) or not tostring(info.url):match("^/api/") then
            img.state, img.why = "failed", err or "no picture"
            if err then logmsg("wiki picture " .. id .. ": " .. tostring(err)) end
            redraw()
            return
        end
        local w, h = tonumber(info.width), tonumber(info.height)
        local ext = info.format == "jpg" and "jpg" or "png"
        if not (w and h and w > 0 and h > 0) then
            img.state, img.why = "failed", "no size"
            redraw()
            return
        end
        local file = IMG_DIR .. id .. "-" .. bw .. "-" .. w .. "x" .. h .. "." .. ext
        local did, derr = http.download(api_root() .. tostring(info.url), file, 60)
        if not did then
            img.state, img.why = "failed", derr
            logmsg("wiki picture " .. id .. ": " .. tostring(derr))
            redraw()
            return
        end
        img.state = "downloading"
        pending_raw[did] = function(r)
            if r.status >= 200 and r.status < 300 and not r.error then
                img.state, img.file, img.w, img.h = "ready", file, w, h
            else
                img.state, img.why = "failed", r.error
                logmsg("wiki picture " .. id .. ": " .. tostring(r.error))
            end
            redraw()
        end
    end)
end

-- Rows for one picture: the picture itself once it is on disk, otherwise
-- its alt text as a caption (while it comes, or for good when it can't).
local function image_rows(src, alt, x, width)
    local rows = {}
    alt = trim(W.inline(alt or ""))
    local id = tostring(src or ""):match("/api/wiki/images/(%x%x%x%x%x%x%x%x%-[%x%-]+)")
    local why
    if not id then
        why = "picture"
    elseif not (http and http.download) then
        why = "picture -- needs the newer bfcockpit_net.dll"
    else
        local bw = img_width(width)
        local key = id .. "@" .. bw
        if not wk.img_disk then scan_img_dir() end
        local img = wk.images[key]
        if not img and wk.img_disk[key] then
            local d = wk.img_disk[key]
            img = { state = "ready", file = d.file, w = d.w, h = d.h }
            wk.images[key] = img
        end
        if not img then
            mkdirs()
            start_image(key, id, bw)
            img = wk.images[key]
        end
        if img.state == "ready" then
            local dw = math.min(width, img.w)
            local dh = math.floor(dw * img.h / img.w + 0.5)
            local max_h = px(520)
            if dh > max_h then dw, dh = math.floor(dw * max_h / dh + 0.5), max_h end
            rows[1] = { pic = img.file, pic_skin = picture_skin(img.file, dw, dh), x = x, w = dw, h = dh }
            return rows
        end
        why = img.state == "failed" and "picture" or "picture, loading"
    end
    text_rows(rows, "[" .. why .. "]" .. (alt ~= "" and ("  " .. alt) or ""), x, width, skins.label)
    return rows
end
W.image_rows = image_rows

-- ── Views ──

local function scroll_top() wk.scroll_top = true end

local function go(nav)
    local ok, v = pcall(function() return w_pane:getVertScrollValue() end)
    wk.nav.scroll = ok and v or nil
    wk.stack[#wk.stack + 1] = wk.nav
    if #wk.stack > 30 then table.remove(wk.stack, 1) end
    wk.nav = nav
    scroll_top()
    render()
end

local function open_page(slug)
    wk.page_err[slug] = nil
    go({ view = "page", slug = slug })
end

local function clear_search()
    wk.query, wk.hits, wk.searched, wk.search_err = "", nil, nil, nil
    if w_search then pcall(function() w_search:setText("") end) end
end

local function back()
    if wk.query ~= "" then
        clear_search()
    elseif #wk.stack > 0 then
        wk.nav = table.remove(wk.stack)
        wk.restore = wk.nav.scroll
    else
        wk.nav = { view = "home" }
    end
    render()
end

local function crumb()
    if wk.query ~= "" then return "WIKI > Search" end
    local n = wk.nav
    if n.view == "section" then return "WIKI > " .. tostring(n.section) end
    if n.view == "page" then
        local e = index_entry(n.slug)
        local p = wk.pages[n.slug]
        local section = (e and e.section) or (p and p.section) or ""
        local title = (e and e.title) or (p and p.title) or n.slug
        return "WIKI > " .. (section ~= "" and (section .. " > ") or "") .. title
    end
    return "WIKI"
end

local function pages_in(section)
    local out = {}
    for _, p in ipairs(wk.index and wk.index.pages or {}) do
        if p.section == section then out[#out + 1] = p end
    end
    table.sort(out, function(a, b)
        if a.order ~= b.order then return a.order < b.order end
        return a.title < b.title
    end)
    return out
end

local function page_button(rows, p, text)
    local slug = p.slug
    push(rows, { button = true, skin = skins.row, text = "  " .. (text or p.title), action = function() open_page(slug) end })
end

local function view_home()
    local rows = {}
    if not wk.index then
        add_text(rows, wk.index_err or "Reading the wiki...", wk.index_err and skins.bad or skins.label)
        return rows
    end
    if wk.index_err then add_text(rows, wk.index_err, skins.bad) end
    if #wk.index.pages == 0 then
        add_text(rows, "This server's wiki has no pages yet.", skins.label)
        return rows
    end
    add_text(rows, string.format("%d pages. Pick a section, or type in the box above to find a page.", #wk.index.pages), skins.label)
    gap(rows, 2)
    for _, s in ipairs(wk.index.sections) do
        local section = s
        push(rows, { button = true, skin = skins.row_sub, text = string.format("  %s   (%d)  >", s, #pages_in(s)),
                     action = function() go({ view = "section", section = section }) end })
    end
    return rows
end

local function view_section(section)
    local rows = {}
    local list_ = pages_in(section)
    if #list_ == 0 then
        add_text(rows, wk.index and "Nothing in this section any more." or "Reading the wiki...", skins.label)
        return rows
    end
    push(rows, { text = section:upper(), skin = skins.head })
    for _, p in ipairs(list_) do page_button(rows, p) end
    return rows
end

local function page_ctx(slug, width)
    return { slug = slug, width = width, x = 0, open = open_page, image = image_rows, api = api_root(),
             json = function(t) return net.json2lua(t) end }
end

local function view_page(slug)
    local rows = {}
    local p = page_now(slug)
    if not p then
        if wk.page_err[slug] then
            add_text(rows, wk.page_err[slug], skins.bad)
            push(rows, { button = true, skin = skins.tool, x = 0, w = px(120), text = "TRY AGAIN",
                         action = function() wk.page_err[slug] = nil; render() end })
        else
            add_text(rows, "Reading the page...", skins.label)
        end
        return rows
    end
    -- a server change brings other numbers
    if wk.facts_for ~= server_key() and not wk.inflight.facts then fetch_facts() end
    local width = content_width()
    local key = tostring(p.updated_at) .. "|" .. wk.facts_rev
    local parsed = wk.parsed[slug]
    if not parsed or parsed.key ~= key then
        parsed = { key = key, blocks = W.parse(W.apply_tokens(p.content, wk.facts)) }
        wk.parsed[slug] = parsed
    end
    local blocks = parsed.blocks
    -- the page's own "# Title" stands for the title; otherwise add it
    if not (blocks[1] and blocks[1].kind == "heading" and blocks[1].level == 1) then
        text_rows(rows, p.title, 0, width, skins.h1 or skins.head, px(16))
    end
    for _, r in ipairs(W.rows(blocks, page_ctx(slug, width))) do push(rows, r) end
    if p.content:find("{{", 1, true) and wk.facts_label then
        add_text(rows, "Numbers on this page are " .. wk.facts_label .. "'s.", skins.label)
    end
    -- the next page in its section, like turning a page
    local e = index_entry(slug)
    if e then
        local list_ = pages_in(e.section)
        for i, q in ipairs(list_) do
            if q.slug == slug and list_[i + 1] then
                gap(rows, 6)
                local nxt = list_[i + 1]
                push(rows, { button = true, skin = skins.row_sub, text = "  NEXT:  " .. nxt.title .. "  >",
                             action = function() open_page(nxt.slug) end })
            end
        end
    end
    if present(p.updated_at) then
        add_text(rows, "Updated " .. tostring(p.updated_at):gsub("T.*$", ""), skins.label)
    end
    return rows
end

local function view_search()
    local rows = {}
    local q = wk.query:lower()
    local titles, shown = {}, {}
    for _, p in ipairs(wk.index and wk.index.pages or {}) do
        if p.title:lower():find(q, 1, true) then titles[#titles + 1] = p end
    end
    push(rows, { text = #titles > 0 and "PAGE TITLES" or "No page title has that in it.", skin = #titles > 0 and skins.head or skins.label })
    for _, p in ipairs(titles) do
        page_button(rows, p, p.title .. "   -- " .. p.section)
        shown[p.slug] = true
    end
    gap(rows, 6)
    if wk.search_err then
        add_text(rows, wk.search_err, skins.label)
    elseif wk.searched ~= wk.query or not wk.hits then
        add_text(rows, "Searching the text...", skins.label)
    else
        local more = {}
        for _, h in ipairs(wk.hits) do
            if type(h) == 'table' and present(h.slug) and not shown[tostring(h.slug)] then more[#more + 1] = h end
        end
        push(rows, { text = #more > 0 and "IN THE TEXT" or "Nothing else in the text.", skin = #more > 0 and skins.head or skins.label })
        for _, h in ipairs(more) do
            local slug = tostring(h.slug)
            push(rows, { button = true, skin = skins.row, text = "  " .. tostring(h.title or slug) .. "   -- " .. tostring(h.section or ""),
                         action = function() open_page(slug) end })
            if present(h.snippet) then
                for _, line in ipairs(wrap(tostring(h.snippet), content_width() - px(16), px(12))) do
                    push(rows, { text = line, skin = skins.label, x = px(12), w = content_width() - px(12) })
                end
            end
        end
    end
    return rows
end

renderers.wiki = function()
    if wk.query ~= "" then return view_search() end
    local n = wk.nav
    if n.view == "section" then return view_section(n.section) end
    if n.view == "page" then return view_page(n.slug) end
    return view_home()
end

-- ── What the rest of the panel calls ──

wiki_api.crumb = crumb
wiki_api.back = back
wiki_api.can_back = function() return wk.query ~= "" or #wk.stack > 0 or wk.nav.view ~= "home" end
wiki_api.open = open_page

-- Every frame while the tab is showing: keep the index and the numbers
-- fresh, and run the full-text search once typing stops.
wiki_api.tick = function(now)
    if now - wk.index_at > INDEX_EVERY then
        wk.index_at = now
        fetch_index()
    end
    if wk.facts_for ~= server_key() or now - wk.facts_at > FACTS_EVERY then
        if not wk.inflight.facts then
            wk.facts_at = now
            fetch_facts()
        end
    end
    if wk.query ~= "" and wk.searched ~= wk.query and not wk.inflight.search and now - wk.query_at >= SEARCH_DELAY then
        local q = wk.query
        wk.inflight.search = true
        api_call("GET", "/api/cockpit/wiki/search", { q = q }, nil, false, function(data, err, status)
            wk.inflight.search = nil
            wk.searched = q
            if type(data) == 'table' then
                wk.hits, wk.search_err = list(data.hits), nil
            else
                wk.hits = {}
                wk.search_err = status == 404 and "This server can only search page titles." or err
            end
            if q == wk.query then render() end
        end)
    end
end

wiki_api.after_draw = function()
    if wk.scroll_top then
        wk.scroll_top = false
        pcall(function() w_pane:setVertScrollValue(0) end)
    elseif wk.restore then
        local v = wk.restore
        wk.restore = nil
        pcall(function() w_pane:setVertScrollValue(v) end)
    end
end

local function on_query(text)
    text = trim(text)
    if text == wk.query then return end
    wk.query = text
    wk.query_at = os.clock()
    wk.search_err = nil
    scroll_top()
    render()
end

wiki_api.create = function()
    w_search, w_clear, w_hint = nil, nil, nil
    if not EditBox then
        w_hint = label_widget("Search needs DCS's EditBox -- not available")
        return
    end
    local ok, err = pcall(function()
        w_search = EditBox.new("")
        if skins.edit then w_search:setSkin(skins.edit) end
        pcall(function() w_search:setHintText("Find a page...") end)
        w_search:addChangeCallback(function()
            local ok2, e2 = pcall(function() on_query(w_search:getText()) end)
            if not ok2 then logmsg("wiki search errored: " .. tostring(e2)) end
        end)
        window:insertWidget(w_search)
        w_clear = tool_button("X", "Clear the search", function()
            clear_search()
            render()
        end)
    end)
    if not ok then
        logmsg("wiki search box not available: " .. tostring(err))
        w_search = nil
    end
end

wiki_api.widgets = function()
    local out = {}
    for _, w in ipairs({ w_search, w_clear, w_hint }) do if w then out[#out + 1] = w end end
    return out
end

-- Lay out the search row at y; returns the height it took.
wiki_api.layout = function(pad, y, cw, row, gap_)
    if w_hint then w_hint:setBounds(pad, y, cw - pad * 2, row) end
    if w_search then
        w_search:setBounds(pad, y, cw - pad * 2 - row - gap_, row)
        w_clear:setBounds(cw - pad - row, y, row, row)
    end
    return (w_search or w_hint) and (row + px(6)) or 0
end

-- Give the keyboard back to the sim when the tab or the panel goes away.
wiki_api.unfocus = function()
    if w_search then pcall(function() w_search:setFocused(false) end) end
end

-- A new server: its own numbers; the pages and pictures stay cached.
wiki_api.reset = function()
    wk.facts, wk.facts_label, wk.facts_for, wk.facts_at = nil, nil, nil, -1e9
    wk.facts_rev = wk.facts_rev + 1
    wk.index_at = -1e9
    wk.page_err = {}
    for k, img in pairs(wk.images) do
        if img.state == "failed" then wk.images[k] = nil end
    end
end

if rawget(_G, "BFCOCKPIT_TEST") then
    BFCOCKPIT_TEST.wiki = W
    BFCOCKPIT_TEST.wk = wk
end
end
wiki_module()

-- ── Dashboard ────────────────────────────────────────────────────────
-- The campaign dashboard (the web dashboard's front page) as a tab: the
-- round and restart, the headline numbers, each side's ground, the map, the
-- bases that need attention with range and bearing from your jet, who is
-- flying what, the kills and captures, and the weather.
--
-- One request, /api/cockpit/dash (bfdb/src/cockpit_dash.rs), every
-- DASH_EVERY seconds while the tab shows. It needs no key on a public
-- campaign, so it also works in single player (showing the campaign API's
-- main campaign); in multiplayer it waits until this server is confirmed.
--
-- The map is a PNG bfdb draws (dxgui shows pictures only from local files),
-- downloaded into Mods\Services\BFCockpit\cache\dash\ when what it shows
-- changes -- its `rev` -- and the one before it deleted. Your own position
-- is a marker put over it here, from the map's bounds, so it follows you
-- between pictures and one picture serves every player.

local function dash_module()

local DASH_DIR = lfs.writedir() .. [[Mods\Services\BFCockpit\cache\dash\]]
local DASH_EVERY = 15      -- seconds between fetches while the tab shows
local MAP_RETRY = 60       -- seconds before a failed map is asked for again
-- The widths bfdb draws the map at (MAP_WIDTHS in cockpit_dash.rs; the
-- answer carries them too, and wins).
local MAP_WIDTHS = { 320, 400, 480, 560, 640, 800, 960, 1280 }
local MARKER = lfs.writedir() .. [[Mods\Services\BFCockpit\Theme\wheel\icons\target.png]]
local MARKER_COLOR = "0xffe14aff"

local D = {
    data = nil,        -- the last /api/cockpit/dash
    got_at = 0,        -- os.clock() when it came
    err = nil,
    at = -1e9,         -- when it was last asked for
    inflight = false,
    maps = {},         -- "<rev>@<width>" -> { state, file, why, at }
    dirs_made = false,
}

local function mkdirs()
    if D.dirs_made then return end
    D.dirs_made = true
    local base = lfs.writedir() .. [[Mods\Services\BFCockpit\]]
    for _, d in ipairs({ base, base .. [[cache\]], DASH_DIR }) do
        pcall(lfs.mkdir, (d:gsub("\\$", "")))
    end
end

local function server_key() return tostring(cfg.instance or server_name() or "") end

-- The smallest width the server draws that is at least `w`.
local function snap(w, widths)
    widths = (type(widths) == 'table' and #widths > 0) and widths or MAP_WIDTHS
    for _, s in ipairs(widths) do
        if (tonumber(s) or 0) >= w then return tonumber(s) end
    end
    return tonumber(widths[#widths]) or MAP_WIDTHS[#MAP_WIDTHS]
end

-- Great-circle range (m) and true bearing (degrees) from 1 to 2.
local function range_brg(lat1, lon1, lat2, lon2)
    local r = math.pi / 180
    local p1, p2, dl = lat1 * r, lat2 * r, (lon2 - lon1) * r
    local a = math.sin((p2 - p1) / 2) ^ 2 + math.cos(p1) * math.cos(p2) * math.sin(dl / 2) ^ 2
    local d = 2 * 6371000 * math.asin(math.min(1, math.sqrt(a)))
    local y = math.sin(dl) * math.cos(p2)
    local x = math.cos(p1) * math.sin(p2) - math.sin(p1) * math.cos(p2) * math.cos(dl)
    return d, (math.deg(math.atan2(y, x)) + 360) % 360
end

-- Where the player's jet is, when the STATUS data has one.
local function me()
    local s = state.status
    local slot = type(s) == 'table' and type(s.slot) == 'table' and s.slot or nil
    local lat, lon = slot and tonumber(slot.lat), slot and tonumber(slot.lon)
    if lat and lon and not (lat == 0 and lon == 0) then return lat, lon end
end

-- ── Fetching ──

local function can_ask()
    if not in_multiplayer() then return true end
    if server_refused() then return false end
    return server_confirmed()
end

-- ── WEB VIEWS ──
-- The DASH and WIKI tabs are the hosted sites -- the dashboard
-- (cfg.dashboard_url) and the wiki (cfg.wiki_url) -- in DCS's own embedded
-- browser (dxgui's WebViewWidget, CEF), in the pane's place, one browser
-- each. Version 1 of this plugin was a web page and was given up because that
-- browser changes between DCS builds and a page that fails is a grey box with
-- no console, so each tab's native view stays as its fallback: a DCS without
-- the browser, or a page that has not reported itself loaded within
-- WEB_DEADLINE seconds, gets it, with a note saying why, until the next
-- server. There is no button for it. The timing below is v1's, learned the
-- hard way: when the browser exists has flipped between DCS builds, so the
-- load hangs off browserCreated, registered before insertWidget, with a
-- fallback if it never fires.

local WEB_CREATED_WAIT = 2    -- seconds to wait for browserCreated
local WEB_DEADLINE = 10       -- seconds for the page to report itself loaded
local WEB_HIDDEN = 1          -- a hidden browser's size; see dash_api.place

local WebViewWidget = nil
do
    local ok, mod = pcall(require, 'WebViewWidget')
    if ok and type(mod) == 'table' then WebViewWidget = mod end
end

-- A hosted site, on this server's campaign: both read ?instance= and
-- ?server= (the DCS server's own name) like the panel's API calls do, and
-- ?theme=dark (DCS's browser profile reports a light OS theme).
local function site_url(base)
    base = (tostring(base):gsub("/+$", ""))
    local which = cfg.instance and ("instance=" .. urlencode(cfg.instance))
        or (server_name() and ("server=" .. urlencode(server_name())))
    return base .. "/?" .. (which and (which .. "&") or "") .. "theme=dark"
end

-- One tab's browser. `needs_server`: wait until this server is confirmed
-- (the dashboard; the wiki is public and reads anywhere).
local function new_web(tab, label, url, needs_server)
    return {
        tab = tab, label = label, url = url, needs_server = needs_server,
        view = nil,         -- the WebViewWidget, made the first time its tab shows
        ready = false,      -- browserCreated has fired (or its wait ran out)
        created_at = 0,
        loaded_for = nil,   -- the server the page was loaded for
        deadline = nil,     -- os.clock() by which onPageLoaded must have come
        failed = nil,       -- why it was given up on this server
        shown = false,
    }
end

local WEB = new_web("dash", "dashboard",
    function() return site_url(cfg.dashboard_url or "https://dashboard.vectorstrike.org") end, true)
local WIKI_WEB = new_web("wiki", "wiki",
    function() return site_url(cfg.wiki_url or "https://wiki.vectorstrike.org") end, false)
local WEBS = { WEB, WIKI_WEB }

-- This DCS has the browser and the page has not failed on this server.
local function web_on(web)
    return WebViewWidget ~= nil and not web.failed
end

local function web_may_load(web)
    return not web.needs_server or can_ask()
end

local function web_fail(web, why)
    if web.failed then return end
    web.failed = tostring(why)
    web.deadline = nil
    logmsg(web.label .. " web view given up: " .. web.failed)
    set_note("The " .. web.label .. " did not load (" .. web.failed .. ") -- showing the panel's own view", true)
    render()
end

local function web_load(web, reason)
    if not web.view then return end
    local url = web.url()
    local ok, err = pcall(function() web.view:cefLoadUrl(url) end)
    if not ok then return web_fail(web, "cefLoadUrl: " .. tostring(err)) end
    web.loaded_for = server_key()
    web.deadline = os.clock() + WEB_DEADLINE
    logmsg(web.label .. " web view: loading " .. url .. " (" .. reason .. ")")
end

local function web_make(web)
    if web.view or not window then return end
    local ok, err = pcall(function()
        local v = WebViewWidget.new()
        web.view, web.ready, web.created_at = v, false, os.clock()
        pcall(function()
            v:browserCreated(function()
                web.ready = true
                if web_on(web) and web_may_load(web) then web_load(web, "browserCreated") end
            end)
        end)
        pcall(function()
            v:onPageLoaded(function()
                web.deadline = nil
                logmsg(web.label .. " web view: page loaded")
            end)
        end)
        pcall(function()
            v:onMountFailed(function() web_fail(web, "the page failed to load") end)
        end)
        -- never an empty size, even for a moment (WEB_HIDDEN)
        v:setBounds(0, 0, WEB_HIDDEN, WEB_HIDDEN)
        v:setVisible(false)
        window:insertWidget(v)
    end)
    if not ok then
        web.view = nil
        web_fail(web, "could not make the browser: " .. tostring(err))
    end
end

-- Every frame while its tab shows: the page is due (a new server cleared a
-- failure, or this one was just confirmed) but the native view still shows,
-- so redraw to swap them; then load it, or give up on it.
local function web_tick(web, now)
    if visible and state.tab == web.tab and not web.shown and web_on(web) and web_may_load(web) then render() end
    if not web.shown then return end
    if not web.ready and now - web.created_at > WEB_CREATED_WAIT then
        web.ready = true
        logmsg(web.label .. " web view: browserCreated never fired, loading anyway")
    end
    if web.ready and web.loaded_for ~= server_key() and web_may_load(web) then web_load(web, "shown") end
    if web.deadline and now > web.deadline then
        web_fail(web, "no answer from the page in " .. WEB_DEADLINE .. " s")
    end
end

dash_api.create = function()
    -- a new window: its old browsers went with the old one
    for _, web in ipairs(WEBS) do
        web.view, web.ready, web.loaded_for, web.deadline, web.shown = nil, false, nil, nil, false
    end
    if not WebViewWidget then logmsg("this DCS has no WebViewWidget: DASH and WIKI are the panel's own views") end
end

dash_api.widgets = function()
    local out = {}
    for _, web in ipairs(WEBS) do if web.view then out[#out + 1] = web.view end end
    return out
end

-- The WIKI tab is about to show its site (layout() leaves out the native
-- wiki's crumb and search box then).
wiki_api.web_wanted = function()
    return visible and state.tab == "wiki" and web_on(WIKI_WEB)
end
wiki_api.web_shown = function() return WIKI_WEB.shown end

-- Each browser in the pane's place on its tab; the pane otherwise.
--
-- DCS keeps drawing a WebViewWidget's last page after setVisible(false), on
-- top of whatever the panel shows next (seen in 2.9.31: the dashboard stayed
-- over MENU), so a browser that should not show is also shrunk to 1x1.
-- Not 0x0: CEF stops on an empty view size and takes DCS with it (a
-- BREAKPOINT in libcef.dll on CrBrowserMain, 2.9.31).
dash_api.place = function(x, y, w, h)
    local any = false
    for _, web in ipairs(WEBS) do
        local on = visible and state.tab == web.tab and web_on(web) and web_may_load(web)
        if on and not web.view then web_make(web) end
        if web.view then
            pcall(function()
                if on then
                    web.view:setBounds(x, y, w, h)
                else
                    web.view:setBounds(x, y, WEB_HIDDEN, WEB_HIDDEN)
                end
                web.view:setVisible(on)
            end)
        end
        web.shown = on and web.view ~= nil
        any = any or web.shown
    end
    pcall(function() w_pane:setVisible(not any) end)
end

-- The WIKI tab's frame: the site's, else the native wiki's.
do
    local native_tick = wiki_api.tick
    wiki_api.tick = function(now)
        web_tick(WIKI_WEB, now)
        if WIKI_WEB.shown then return end
        if native_tick then native_tick(now) end
    end
end

local function fetch()
    D.inflight = true
    local asked_for = server_key()
    api_call("GET", "/api/cockpit/dash", nil, nil, true, function(data, err, status)
        D.inflight = false
        if asked_for ~= server_key() then return end
        on_auth_error(status)
        if type(data) == 'table' then
            D.data, D.err, D.got_at = data, nil, os.clock()
        else
            D.err = status == 404 and "This server's campaign API has no dashboard for the panel yet." or err
        end
        if state.tab == "dash" then redraw() end
    end)
end

dash_api.tick = function(now)
    web_tick(WEB, now)
    -- the web page fetches for itself
    if WEB.shown or D.inflight or now - D.at < DASH_EVERY or not can_ask() then return end
    D.at = now
    fetch()
end

dash_api.reset = function()
    D.data, D.err, D.at, D.inflight = nil, nil, -1e9, false
    -- a new server tries the pages again
    for _, web in ipairs(WEBS) do web.loaded_for, web.deadline, web.failed = nil, nil, nil end
    for k, m in pairs(D.maps) do
        if m.state ~= "ready" then D.maps[k] = nil end
    end
end

-- ── The map ──

local pic_skins, pic_count = {}, 0

local function pic_skin(file, w, h, color)
    local key = file .. "|" .. w .. "|" .. h .. "|" .. (color or "")
    local s = pic_skins[key]
    if s then return s end
    if pic_count > 64 then pic_skins, pic_count = {}, 0 end
    s = deep_copy(Skin.staticSkin())
    for _, st in pairs(s.skinData.states) do
        for i in pairs(st) do
            st[i].picture = { file = file, color = color or "0xffffffff", horzAlign = { type = "min", offset = 0 },
                              vertAlign = { type = "min", offset = 0 }, size = { horz = w, vert = h }, userTexSampler = 0 }
        end
    end
    pic_skins[key] = s
    pic_count = pic_count + 1
    return s
end

-- Every map file but `keep`: a new rev replaces the old picture.
local function prune(keep)
    pcall(function()
        for f in lfs.dir(DASH_DIR) do
            if f:match("^map%-.*%.png$") and DASH_DIR .. f ~= keep then os.remove(DASH_DIR .. f) end
        end
    end)
end

-- The map's file for this width once it is on disk; otherwise nil and what
-- to say instead. Starts the download the first time it is asked.
local function map_for(m, bw, bh)
    local key = tostring(m.rev) .. "@" .. bw
    local e = D.maps[key]
    if e and e.state == "failed" and os.clock() - e.at > MAP_RETRY then
        D.maps[key], e = nil, nil
    end
    if not e then
        local file = DASH_DIR .. "map-" .. tostring(m.rev):gsub("[^%w]", "") .. "-" .. bw .. "x" .. bh .. ".png"
        if lfs.attributes(file, "mode") == "file" then
            e = { state = "ready", file = file }
        elseif not (http and http.download) then
            return nil, "the map needs the newer bfcockpit_net.dll -- re-run the Vector Strike installer"
        else
            mkdirs()
            e = { state = "downloading", file = file, at = os.clock() }
            -- no key: the rev opens the map (cockpit_dash.rs, api_map)
            local url = api_url("/api/cockpit/dash/map", { w = tostring(bw), rev = tostring(m.rev) })
            local id, derr = http.download(url, file, 60)
            if not id then
                e.state, e.why = "failed", derr
            else
                pending_raw[id] = function(r)
                    if r.status >= 200 and r.status < 300 and not r.error then
                        e.state = "ready"
                        prune(file)
                    else
                        e.state, e.why, e.at = "failed", r.error or ("HTTP " .. tostring(r.status)), os.clock()
                        logmsg("dashboard map: " .. tostring(e.why))
                    end
                    if state.tab == "dash" then redraw() end
                end
            end
        end
        D.maps[key] = e
    end
    if e.state == "ready" then return e.file end
    return nil, e.state == "failed" and ("no map: " .. tostring(e.why)) or "drawing the map..."
end

-- ── Rows ──

local box_cache = {}

-- A coloured box with its text centred, for the territory bar.
local function box(bkg, fg)
    local key = bkg .. fg .. px(FONT_PX) .. (settings.text_scale or 1)
    local s = box_cache[key]
    if not s then
        s = deep_copy(Skin.staticSkin())
        s.skinData.params.textWrapping = false
        for _, st in pairs(s.skinData.states) do
            for i in pairs(st) do
                st[i].text = text_style(fg, FONT_BOLD, px(FONT_PX), "middle")
                st[i].bkg = { center_center = bkg }
            end
        end
        box_cache[key] = s
    end
    return s
end

local function side_skin(side)
    side = tostring(side or ""):lower()
    return side == "blue" and skins.blue or (side == "red" and skins.red or skins.text)
end

local function n(v) return tonumber(v) or 0 end

local function hm(secs)
    secs = math.max(0, math.floor(n(secs)))
    return string.format("%d:%02d", math.floor(secs / 3600), math.floor(secs % 3600 / 60))
end

local function text(rows, s, skin, x, width)
    for _, line in ipairs(wrap(s, width - (x or 0))) do
        rows[#rows + 1] = { text = line, skin = skin or skins.text, x = x }
    end
end

local function head(rows, s)
    rows[#rows + 1] = { text = "", h = px(6) }
    rows[#rows + 1] = { text = s, skin = skins.head }
end

-- Label over value, `cells` across: { label, value, skin }.
local function grid(rows, cells, width)
    local gap = px(4)
    local w = math.floor((width - gap * (#cells - 1)) / #cells)
    for i, c in ipairs(cells) do
        rows[#rows + 1] = { text = c[1], skin = skins.label, x = (i - 1) * (w + gap), w = w, h = px(16), same_line = i > 1 }
    end
    for i, c in ipairs(cells) do
        rows[#rows + 1] = { text = tostring(c[2]), skin = c[3] or skins.h1, x = (i - 1) * (w + gap), w = w, h = px(22), same_line = i > 1 }
    end
end

-- Each side's share of the objectives, as one bar.
local function territory(rows, k, width)
    local parts = {
        { n(k.blue_obj), "0x2d5d96ff", "BLUE " },
        { n(k.neutral_obj), "0x3a4030ff", "" },
        { n(k.red_obj), "0x96352dff", "RED " },
    }
    local total = parts[1][1] + parts[2][1] + parts[3][1]
    if total == 0 then return end
    local x, first = 0, true
    for i, p in ipairs(parts) do
        local w = i == #parts and (width - x) or math.floor(width * p[1] / total + 0.5)
        if p[1] > 0 and w > 0 then
            local label = (w > px(64) and p[3] or "") .. p[1]
            rows[#rows + 1] = { text = label, skin = box(p[2], "0xf2f2e8ff"), x = x, w = w, h = px(20), same_line = not first }
            first = false
        end
        x = x + w
    end
end

local function map_rows(rows, m, width)
    local aspect = tonumber(m.aspect)
    if not (aspect and aspect > 0) then return end
    local bw = snap(width, m.widths)
    local bh = math.floor(bw * aspect + 0.5)
    local file, why = map_for(m, bw, bh)
    if not file then
        text(rows, "[" .. why .. "]", skins.label, 0, width)
        return
    end
    local dw = math.min(width, bw)
    local dh = math.floor(dw * aspect + 0.5)
    local max_h = px(560)
    if dh > max_h then dw, dh = math.floor(dw * max_h / dh + 0.5), max_h end
    rows[#rows + 1] = { pic = file, pic_skin = pic_skin(file, dw, dh), x = 0, w = dw, h = dh }
    local lat, lon = me()
    local north, south, west, east = tonumber(m.north), tonumber(m.south), tonumber(m.west), tonumber(m.east)
    if lat and north and south and west and east and lat < north and lat > south and lon > west and lon < east then
        local ms = px(22)
        local mx = (lon - west) / (east - west) * dw
        local my = (north - lat) / (north - south) * dh
        rows[#rows + 1] = { pic = MARKER, pic_skin = pic_skin(MARKER, ms, ms, MARKER_COLOR), same_line = true,
                            x = math.floor(mx - ms / 2 + 0.5), w = ms, h = ms, dy = math.floor(my - ms / 2 + 0.5) }
    end
    text(rows, "Squares: airbases. Triangles: FOBs. Diamonds: logistics hubs. Dots: FARPs and the rest. "
        .. "Orange ring: under attack. Yellow ring: ready to capture."
        .. (lat and "  Yellow crosshair: you." or ""), skins.label, 0, width)
end

local function front_rows(rows, d, width)
    local items = list(d.front)
    head(rows, "FRONT LINE" .. (#items > 0 and ("  (" .. #items .. ")") or ""))
    if #items == 0 then
        text(rows, "Nothing needs attention: no base under attack, short of stock or newly taken.", skins.label, 0, width)
        return
    end
    local lat, lon = me()
    local rw = px(118)
    for _, f in ipairs(items) do
        if type(f) == 'table' then
            local where = ""
            if lat and present(f.lat) and present(f.lon) then
                local dist, brg = range_brg(lat, lon, tonumber(f.lat), tonumber(f.lon))
                where = string.format("%d nm  %03d°", math.floor(dist / 1852 + 0.5), math.floor(brg + 0.5) % 360)
            end
            local name = tostring(f.name or "?") .. (present(f.kind) and ("  " .. tostring(f.kind)) or "")
            rows[#rows + 1] = { text = name, skin = side_skin(f.owner), w = width - rw - px(4) }
            if where ~= "" then
                rows[#rows + 1] = { text = where, skin = skins.text, x = width - rw, w = rw, same_line = true }
            end
            local tone = f.tone == "crit" and skins.bad or (f.tone == "warn" and skins.warn or skins.label)
            local reasons = {}
            for _, r in ipairs(list(f.reasons)) do reasons[#reasons + 1] = tostring(r) end
            text(rows, table.concat(reasons, "  ·  "), tone, px(14), width)
        end
    end
end

local function air_rows(rows, d, width)
    local air = type(d.air) == 'table' and d.air or {}
    head(rows, "AIR PICTURE")
    for _, side in ipairs({ "blue", "red" }) do
        local a = type(air[side]) == 'table' and air[side] or {}
        local types, flying = {}, 0
        for _, t in ipairs(list(a.types)) do
            if type(t) == 'table' and present(t.type) then
                types[#types + 1] = tostring(t.type) .. (n(t.n) > 1 and (" ×" .. n(t.n)) or "")
                flying = flying + n(t.n)
            end
        end
        rows[#rows + 1] = { text = string.format("%s  %d online, %d flying", side:upper(), n(a.online), flying),
                            skin = side_skin(side) }
        if #types > 0 then text(rows, table.concat(types, ",  "), skins.text, px(14), width) end
    end
end

-- "ago" in a narrow column, then the line in the side's colour.
local function feed_rows(rows, ago, line, side, width)
    for i, l in ipairs(wrap(line, width - px(44))) do
        if i == 1 then
            rows[#rows + 1] = { text = tostring(ago or ""), skin = skins.label, w = px(40) }
            rows[#rows + 1] = { text = l, skin = side_skin(side), x = px(44), same_line = true }
        else
            rows[#rows + 1] = { text = l, skin = skins.text, x = px(44) }
        end
    end
end

local function kill_rows(rows, d, width)
    local kills = list(d.kills)
    if #kills == 0 then return end
    head(rows, "KILLS")
    for _, k in ipairs(kills) do
        if type(k) == 'table' then
            local who = present(k.killer) and tostring(k.killer) or (present(k.airframe) and tostring(k.airframe) or "?")
            local flown = (present(k.killer) and present(k.airframe)) and (" (" .. tostring(k.airframe) .. ")") or ""
            local with = present(k.weapon) and ("  --  " .. tostring(k.weapon)) or ""
            feed_rows(rows, k.ago, who .. flown .. " killed " .. tostring(k.victim or "?") .. with, k.killer_side, width)
        end
    end
end

local function capture_rows(rows, d, width)
    local caps = list(d.captures)
    if #caps == 0 then return end
    head(rows, "CAPTURES")
    for _, c in ipairs(caps) do
        if type(c) == 'table' then
            local by = (present(c.by) and tostring(c.by) ~= "") and ("  by " .. tostring(c.by)) or ""
            feed_rows(rows, c.ago, tostring(c.objective or "?") .. " taken by " .. tostring(c.side or "?"):upper() .. by,
                c.side, width)
        end
    end
end

local function weather_rows(rows, d, width)
    local w = d.weather
    if type(w) ~= 'table' then return end
    local parts = {}
    if present(w.wind_from_deg) and present(w.wind_speed_kts) then
        parts[#parts + 1] = string.format("Wind %03d° %d kt", math.floor(n(w.wind_from_deg) + 0.5) % 360,
            math.floor(n(w.wind_speed_kts) + 0.5))
    end
    if present(w.temp_c) then parts[#parts + 1] = string.format("%d°C", math.floor(n(w.temp_c) + 0.5)) end
    if present(w.qnh_hpa) then
        parts[#parts + 1] = string.format("QNH %d (%.2f)", math.floor(n(w.qnh_hpa) + 0.5), n(w.qnh_hpa) * 0.0295300)
    end
    if present(w.cloud_base_m) and n(w.cloud_density) > 0 then
        parts[#parts + 1] = string.format("Cloud base %d ft", math.floor(n(w.cloud_base_m) * 3.28084 / 100 + 0.5) * 100)
    end
    if present(w.visibility_m) and n(w.visibility_m) > 0 then
        parts[#parts + 1] = string.format("Vis %d km", math.floor(n(w.visibility_m) / 1000 + 0.5))
    end
    if #parts == 0 then return end
    head(rows, "WEATHER")
    text(rows, table.concat(parts, "  ·  "), skins.text, 0, width)
end

renderers.dash = function()
    if WEB.shown then return {} end
    if in_multiplayer() and not server_confirmed() then
        return message_rows("Asking the campaign API about this server...")
    end
    local d = D.data
    if type(d) ~= 'table' then
        return message_rows(D.err or "Reading the campaign...", D.err and skins.bad or nil)
    end
    local width = content_width()
    local rows = {}
    if D.err then text(rows, D.err, skins.bad, 0, width) end

    local r = type(d.round) == 'table' and d.round or nil
    rows[#rows + 1] = { text = r and string.format("ROUND %s  ·  %s", tostring(r.number or "?"), tostring(r.scenario or ""))
                                  or "NO ROUND RUNNING", skin = skins.head }
    local sub = {}
    if r and present(r.age) then sub[#sub + 1] = tostring(r.age) .. " in" end
    if present(d.restart_in) then sub[#sub + 1] = "restart in " .. hm(n(d.restart_in) - (os.clock() - D.got_at)) end
    if present(d.updated) then sub[#sub + 1] = "updated " .. tostring(d.updated) end
    text(rows, table.concat(sub, "  ·  "), skins.label, 0, width)
    if d.live == false then
        text(rows, "The campaign server is not answering: this is its last saved state.", skins.warn, 0, width)
    end
    if not in_multiplayer() then
        text(rows, "Single player: this is the campaign at " .. tostring(cfg.api) .. ".", skins.label, 0, width)
    end
    rows[#rows + 1] = { text = "", h = px(4) }

    local k = type(d.kpi) == 'table' and d.kpi or {}
    grid(rows, {
        { "ONLINE", n(k.online) },
        { "FLYING", n(k.flying) },
        { "AT RISK", n(k.at_risk), n(k.at_risk) > 0 and skins.red or skins.h1 },
        { "KILLS 1H", n(k.kills_1h) },
    }, width)
    rows[#rows + 1] = { text = "", h = px(4) }
    territory(rows, k, width)
    if type(d.map) == 'table' then
        rows[#rows + 1] = { text = "", h = px(6) }
        map_rows(rows, d.map, width)
    end
    front_rows(rows, d, width)
    air_rows(rows, d, width)
    kill_rows(rows, d, width)
    capture_rows(rows, d, width)
    weather_rows(rows, d, width)
    return rows
end

if rawget(_G, "BFCOCKPIT_TEST") then
    BFCOCKPIT_TEST.dash = { D = D, WEB = WEB, range_brg = range_brg, snap = snap, DASH_DIR = DASH_DIR, MARKER = MARKER,
                            WIKI_WEB = WIKI_WEB, web_on = function() return web_on(WEB) end }
end
end
dash_module()

-- ── Refuelling lights ────────────────────────────────────────────────
-- A small see-through repeater of a tanker's director lights, shown while
-- you are behind a tanker (Options -> Special -> Air refuelling).
--
-- The server runs with object export off, so this script can read its own jet
-- but not the tanker. The engine works out where you are relative to the
-- tanker five times a second (bfprotocols/src/aar.rs) and bfdb serves your cue
-- at /api/cockpit/aar. Behind a KC-135 the two columns are the tanker's own
-- lights, read from its model; behind a drogue tanker they steer you to where
-- your jet type has made contact before (or to a built-in estimate), with the
-- pod's light below.
--
-- Between updates the cue is moved on with your own velocity in the tanker's
-- frame (LoGetVectorVelocity, an own-ship export servers allow), so it
-- follows your inputs at frame rate rather than five times a second.
--
-- Columns, top to bottom: UP/DOWN is D (red, green), centre, (green, red) U;
-- FORE/AFT is F (red, green), centre, (green, red) A -- a lit D means fly
-- down, a lit F means fly forward, as on the real tanker's belly.

local aar_api = {}
local function aar_module()
local A = {
    cue = nil,         -- the last cue from bfdb
    got_at = 0,        -- os.clock() when it arrived
    age0 = 0,          -- how old bfdb said it was then, seconds
    inflight = false,
    next_poll = 0,
    win = nil, w = {}, shown = false, built_for = nil,
}
local POLL_ACTIVE, POLL_IDLE, POLL_UNSUPPORTED = 0.2, 2.0, 120
-- Requests take about this long one way; the cue is that much older again.
local LATENCY = 0.1
-- Never move a cue on by more than this: past it, it is stale, not late.
local MAX_AGE = 1.0

local COL = {
    red = "0xff3b30ff", green = "0x3ce25eff", amber = "0xffb020ff",
    off = "0x1f241bd0", frame = "0x0d1009a0", text = "0xcdd4beff", dim = "0x8a9678ff",
    ink = "0x0d1009ff",
}

local function dot(a, b) return a[1] * b[1] + a[2] * b[2] + a[3] * b[3] end

-- Same bands as bfprotocols::aar::level: a positive error asks for a
-- negative correction.
local function level(err, tol)
    local a = math.abs(err) / math.max(tol, 0.01)
    local m = (a < 0.4 and 0) or (a < 1.2 and 1) or 2
    if err > 0 then return -m end
    return m
end

local function v3(t)
    if type(t) ~= 'table' then return nil end
    local x, y, z = tonumber(t[1] or t.x), tonumber(t[2] or t.y), tonumber(t[3] or t.z)
    if not (x and y and z) then return nil end
    return { x, y, z }
end

-- The cue moved on by `age` seconds of relative motion: returns the error
-- (fwd, up, right; nil without one) and the lights to show { ud, fa, lat }.
local function project(cue, vself, age)
    local err = v3(cue.err)
    local tvel, tx, ty, tz = v3(cue.tvel), v3(cue.tx), v3(cue.ty), v3(cue.tz)
    if err and vself and tvel and tx and ty and tz then
        age = math.max(0, math.min(MAX_AGE, age or 0))
        local dv = { vself[1] - tvel[1], vself[2] - tvel[2], vself[3] - tvel[3] }
        err = { err[1] + dot(dv, tx) * age, err[2] + dot(dv, ty) * age, err[3] + dot(dv, tz) * age }
    end
    local tol = v3(cue.tol) or { 3, 2, 2 }
    local ud, fa, lat = tonumber(cue.ud), tonumber(cue.fa), tonumber(cue.lat)
    if cue.source ~= "tanker" and err then
        ud, fa = level(err[2], tol[2]), level(err[1], tol[1])
    end
    if err then lat = level(err[3], tol[3]) end
    return err, { ud = ud, fa = fa, lat = lat }
end
aar_api.project = project
aar_api.level = level

-- Which of the five lamps in a column is lit (1 = top), and its colour.
-- UD: -2 (fly down, red) at the top; FA: +2 (fly forward, red) at the top.
local function lamp(column, v)
    if v == nil then return nil end
    v = math.max(-2, math.min(2, math.floor(v + 0.5)))
    local row = column == "ud" and (v + 3) or (3 - v)
    local color = (math.abs(v) == 2) and "red" or "green"
    return row, color
end
aar_api.lamp = lamp

local GLYPH = {
    ud = { "▼", "▼", "‖", "▲", "▲" },
    fa = { "■", "■", "‖", "■", "■" },
}

-- ── Drawing ──
local skin_cache = {}
local function box_skin(bkg, fg, size, bold)
    local key = bkg .. fg .. size .. tostring(bold)
    local s = skin_cache[key]
    if not s then
        s = deep_copy(Skin.staticSkin())
        s.skinData.params.textWrapping = false
        for _, st in pairs(s.skinData.states) do
            for i in pairs(st) do
                st[i].text = text_style(fg, bold and FONT_BOLD or FONT, size, "middle")
                st[i].bkg = bkg ~= "" and { center_center = bkg } or nil
            end
        end
        skin_cache[key] = s
    end
    return s
end

-- Layout, in units of the "Lights size" setting at 100%.
local W, H = 150, 214
local COLX = { ud = 26, fa = 88 }
local LAMP_W, LAMP_H, LAMP_GAP, LAMP_TOP = 36, 20, 4, 44

local function u(n) return math.floor(n * settings.aar_size * (settings.vr and 1.3 or 1) + 0.5) end

local function shape()
    return string.format("%.2f|%s|%s", settings.aar_size, settings.aar_pos, tostring(settings.vr))
end

local function destroy()
    if A.win then pcall(function() A.win:kill() end) end
    A.win, A.w, A.shown, A.built_for = nil, {}, false, nil
end

local function place()
    local ok, sw, sh = pcall(function() return dxgui.GetScreenSize() end)
    sw, sh = ok and tonumber(sw) or 1920, ok and tonumber(sh) or 1080
    local w, h = u(W), u(H)
    local x, y
    local pos = settings.aar_pos
    if pos == "left" then x, y = math.floor(sw * 0.38) - w, math.floor(sh * 0.45)
    elseif pos == "top" then x, y = math.floor((sw - w) / 2), math.floor(sh * 0.10)
    elseif pos == "bottom" then x, y = math.floor((sw - w) / 2), math.floor(sh * 0.68)
    else x, y = math.floor(sw * 0.62), math.floor(sh * 0.45) end
    return x, y, w, h
end

local function build()
    destroy()
    local x, y, w, h = place()
    local win = Window.new(x, y, w, h, "")
    win:setSkin(skins.hidden)
    pcall(function() win:setZOrder(110) end)
    pcall(function() win:setHasCursor(false) end)
    -- clicks go through to the cockpit underneath
    pcall(function() win:setTransparentForUserInput(true) end)
    local function st()
        local s = Static.new("")
        win:insertWidget(s)
        s:setVisible(false)
        return s
    end
    A.w.frame = st()
    A.w.title, A.w.tag = st(), st()
    A.w.label = { ud = { st(), st() }, fa = { st(), st() } }
    A.w.lamps = { ud = {}, fa = {} }
    for i = 1, 5 do A.w.lamps.ud[i] = st(); A.w.lamps.fa[i] = st() end
    A.w.left, A.w.right = st(), st()
    A.w.pod = st()
    A.w.info = st()
    A.win = win
    A.built_for = shape()
    win:setVisible(false)
end

local function put(wdg, text, bkg, fg, size, bold, x, y, w, h)
    local key = table.concat({ text or "", bkg, fg, size, tostring(bold), x, y, w, h }, "|")
    if wdg.__k == key then return end
    wdg.__k = key
    wdg:setSkin(box_skin(bkg, fg, u(size), bold))
    wdg:setText(text or "")
    wdg:setBounds(u(x), u(y), u(w), u(h))
    wdg:setVisible(true)
end

local function hide_w(wdg)
    if wdg.__k ~= nil then
        wdg.__k = nil
        wdg:setVisible(false)
    end
end

local SOURCE_TAG = { tanker = "TANKER", learned = "LEARNED", estimate = "EST" }
local POD_TEXT = { red = "BACK OFF", amber = "CLEARED", green = "FUEL" }

-- The correction to fly, as the lights say it: "DN 1.2  L 0.6  FWD 2.0 m".
local function fmt_err(err)
    local function axis(v, pos, neg)
        if math.abs(v) < 0.3 then return nil end
        return string.format("%s %.1f", v > 0 and neg or pos, math.abs(v))
    end
    local parts = {}
    for _, p in ipairs({ axis(err[2], "UP", "DN") or false, axis(err[3], "R", "L") or false,
                         axis(err[1], "FWD", "AFT") or false }) do
        if p then parts[#parts + 1] = p end
    end
    if #parts == 0 then return "ON POSITION" end
    return table.concat(parts, "  ") .. " m"
end
aar_api.fmt_err = fmt_err

local function draw(cue, err, lights)
    if not A.win then build() end
    local w = A.w
    put(w.frame, "", COL.frame, COL.text, 10, false, 0, 0, W, H)
    put(w.title, tostring(cue.tanker or "TANKER"):upper(), "", COL.text, 11, true, 4, 2, W - 50, 18)
    put(w.tag, SOURCE_TAG[cue.source] or "", "", COL.dim, 9, true, W - 48, 2, 44, 18)
    for _, col in ipairs({ "ud", "fa" }) do
        local letters = col == "ud" and { "D", "U" } or { "F", "A" }
        put(w.label[col][1], letters[1], "", COL.dim, 11, true, COLX[col], 22, LAMP_W, 18)
        put(w.label[col][2], letters[2], "", COL.dim, 11, true, COLX[col], LAMP_TOP + 5 * (LAMP_H + LAMP_GAP), LAMP_W, 18)
        local row, color = lamp(col, lights[col])
        for i = 1, 5 do
            local lit = row == i
            local bkg = lit and COL[color] or COL.off
            local fg = lit and COL.ink or COL.dim
            put(w.lamps[col][i], GLYPH[col][i], bkg, fg, 12, true,
                COLX[col], LAMP_TOP + (i - 1) * (LAMP_H + LAMP_GAP), LAMP_W, LAMP_H)
        end
    end
    -- left / right, beside the centre lamps
    local lat = lights.lat
    local cy = LAMP_TOP + 2 * (LAMP_H + LAMP_GAP)
    local function side(wdg, glyph, on, x)
        local c = on and (math.abs(lat) == 2 and COL.red or COL.green) or COL.off
        put(wdg, glyph, c, on and COL.ink or COL.dim, 11, true, x, cy, 18, LAMP_H)
    end
    side(w.left, "◄", lat ~= nil and lat < 0, 4)
    side(w.right, "►", lat ~= nil and lat > 0, W - 22)
    -- the drogue pod's light; a boom shows CONTACT while connected
    local pod = cue.pod
    if cue.method == "boom" and cue.connected then pod = "green" end
    local pod_y = LAMP_TOP + 5 * (LAMP_H + LAMP_GAP) + 20
    if type(pod) == 'string' and COL[pod] then
        local text = (cue.method == "boom" and pod == "green") and "CONTACT" or POD_TEXT[pod]
        put(w.pod, text, COL[pod], COL.ink, 11, true, 8, pod_y, W - 16, 18)
    else
        hide_w(w.pod)
    end
    local info
    if err then
        info = fmt_err(err)
    elseif cue.source == "none" then
        info = string.format("%d m  %+.0f kt", math.floor((tonumber(cue.range_m) or 0) + 0.5),
            tonumber(cue.closure_kts) or 0)
    end
    if info then
        put(w.info, info, "", COL.text, 10, false, 2, pod_y + 20, W - 4, 16)
    else
        hide_w(w.info)
    end
    if not A.shown then
        A.win:setVisible(true)
        A.shown = true
    end
end

local function hide_lights()
    if A.win and A.shown then
        pcall(function() A.win:setVisible(false) end)
    end
    A.shown = false
end

-- ── Polling ──
local function own_velocity()
    if type(Export) ~= 'table' or type(Export.LoGetVectorVelocity) ~= 'function' then return nil end
    local ok, v = pcall(Export.LoGetVectorVelocity)
    if ok then return v3(v) end
    return nil
end

local function flying()
    if type(Export) ~= 'table' or type(Export.LoGetSelfData) ~= 'function' then return false end
    local ok, me = pcall(Export.LoGetSelfData)
    return ok and type(me) == 'table'
end

local function poll()
    A.inflight = true
    api_call("GET", "/api/cockpit/aar", nil, nil, true, function(data, err, status)
        A.inflight = false
        local t = os.clock()
        if status == 401 then on_auth_error(401) end
        if type(data) == 'table' and type(data.cue) == 'table' then
            A.cue, A.got_at = data.cue, t
            A.age0 = (tonumber(data.age_ms) or 0) / 1000
            A.next_poll = t + POLL_ACTIVE
        else
            A.cue = nil
            -- an older bfdb has no such route: ask again much later
            A.next_poll = t + (status == 404 and POLL_UNSUPPORTED or POLL_IDLE)
            if status ~= 200 and status ~= 404 and cfg.debug then
                logmsg("aar: " .. tostring(err))
            end
        end
    end)
end

aar_api.tick = function(now)
    if not (settings.aar_lights and in_multiplayer() and flying()) then
        A.cue = nil
        hide_lights()
        return
    end
    if A.win and A.built_for ~= shape() then destroy() end
    -- The panel's key; in a jet it is sent without opening the panel
    -- (register_key asks the API first, and sends at most every 15 s).
    if not key_ready_at then register_key() return end
    if now < key_ready_at then return end
    if not A.inflight and now >= A.next_poll then poll() end
    local cue = A.cue
    if not cue or now - A.got_at > 2 then
        hide_lights()
        return
    end
    local err, lights = project(cue, own_velocity(), (now - A.got_at) + A.age0 + LATENCY)
    local ok, e = pcall(draw, cue, err, lights)
    if not ok then
        logmsg("aar: drawing the lights failed: " .. tostring(e))
        destroy()
    end
end

aar_api.reset = function()
    A.cue, A.inflight, A.next_poll = nil, false, 0
    hide_lights()
end

aar_api.destroy = destroy

if rawget(_G, "BFCOCKPIT_TEST") then BFCOCKPIT_TEST.aar = { A = A, api = aar_api } end
end
aar_module()

-- ── DCS callbacks ────────────────────────────────────────────────────

local create_failed = false

local function reset_session()
    if aar_api.reset then pcall(aar_api.reset) end
    state.menu, state.status, state.ewr, state.cargo = nil, nil, nil, nil
    state.jtac, state.want_here = nil, nil
    state.here, state.errors, state.note, state.cargo_cat = {}, {}, nil, nil
    state.feed, state.feed_next, state.feed_off, state.unread, state.answer = {}, 0, false, 0, nil
    state.checked_version = false
    if wiki_api.reset then pcall(wiki_api.reset) end
    if dash_api.reset then pcall(dash_api.reset) end
end

-- Throw the window away so the next frame builds a new one -- for a changed
-- panel size, whose skins and fonts are fixed when the window is made.
local function rebuild(reason)
    if not window then return end
    logmsg("rebuilding the panel: " .. reason)
    local was_visible = visible
    pcall(hide)
    unbind_keys()
    if destroy_wheel then destroy_wheel() end
    if aar_api.destroy then pcall(aar_api.destroy) end
    pcall(function() window:kill() end)
    window, visible = nil, false
    state.reopen = was_visible
end

-- The hotkey only lives while our window is setVisible(true), and DCS does
-- not leave a Hooks window alone across the move from the main menu into a
-- mission: seen live 2026-10-20 -- made and toggled fine at the main menu,
-- then in a mission neither the hotkey nor the comms key brought it back.
-- So the window is checked every couple of seconds and at each mission start:
-- hidden by DCS -> made visible again (still wearing whatever skin we chose,
-- so a "hidden" panel stays invisible); gone altogether -> rebuilt from
-- scratch on the next frame. Each case is logged once per occurrence, so
-- dcs.log says which one DCS did.
local next_revive = 0

local function revive(reason)
    if not window then return end
    local ok, shown = pcall(function() return window:getVisible() end)
    if not ok then
        logmsg("window was destroyed (" .. reason .. "): " .. tostring(shown) .. " -- rebuilding it")
        window, visible, bound = nil, false, {}
        return
    end
    if shown == false then
        logmsg("window was hidden by DCS (" .. reason .. ") -- making it visible again")
        local ok2, err = pcall(function() window:setVisible(true) end)
        if not ok2 then
            logmsg("could not re-show it: " .. tostring(err) .. " -- rebuilding it")
            window, visible, bound = nil, false, {}
        end
    end
end

-- The Special options page can be changed at any time, including in a
-- mission; pick changes up without a restart. options.lua holds every
-- module's options and can be large, so it is only re-read when DCS has
-- actually written it.
local SETTINGS_EVERY = 5
local next_settings = 0
local options_mtime = nil

local function recheck_settings()
    local ok, mtime = pcall(lfs.attributes, lfs.writedir() .. "Config\\options.lua", "modification")
    mtime = ok and mtime or nil
    if mtime ~= nil and mtime == options_mtime then return end
    options_mtime = mtime
    local s = compute_settings()
    local scale_changed = math.abs(s.scale - settings.scale) > 0.001
        or math.abs(s.text_scale - settings.text_scale) > 0.001
    local wheel_size_changed = math.abs(s.wheel_size - settings.wheel_size) > 0.001
        or math.abs(s.text_scale - settings.text_scale) > 0.001
    -- A size saved before 3.3 doesn't say which Panel size it was saved at.
    if cfg.window and not cfg.window.scale then cfg.window.scale = settings.scale end
    settings = s
    maybe_auto_update()  -- in case it was just turned on
    if wheel_size_changed and not scale_changed and window and destroy_wheel and create_wheel then
        destroy_wheel()
        create_wheel()
    end
    if scale_changed then
        rebuild(string.format("size now %.2f", s.scale))
    elseif window then
        bind_keys()
    end
end

-- ── Deck: hangar start and tow to the flight deck ────────────────────
-- On a cold start on a Nimitz-class carrier you start in the hangar. From
-- the DECK tab you ask for a tow: the tow crew hooks up, the nearest
-- starboard elevator comes down, you are towed across the hangar and onto it,
-- it raises you to the flight deck, and you are towed clear to a parking
-- spot, chocks and chains on, ready for start-up.
--
-- bfcockpit_net's `deck` table does the moving (net/src/deck.rs): only your
-- own DCS can move your aircraft. Everything is worked out in the ship's own
-- frame -- x metres forward of its origin, y up, z to starboard, headings in
-- degrees from the bow, positive to starboard -- and turned back into the
-- world each frame from where the ship is that frame, so a carrier under way
-- carries the tow along. Height is always left to DCS: the aircraft keeps
-- resting on the hangar deck, the elevator or the flight deck.
--
-- The elevator is moved on your own DCS. Other players see your aircraft rise
-- but not the platform under it until the server learns to move it too.
--
-- The hangar stands are DCS's own, the ones its AI deck crew parks aircraft
-- on (hangar_parking_slots in CoreMods/tech/USS_Nimitz/scripts/GroundCrew.lua).
-- The elevator positions are the ones the BetteraircraftCarrier mod measured
-- on DCS's Nimitz-class model (ED Forums, by Liyu).

local deck_api = (function()
    local NIMITZ = {
        name = "Nimitz class",
        -- DCS's hangar stands: ship x, z and heading (degrees, + to starboard),
        -- parked across the hangar
        hangar = {
            { 47, -8, -90 }, { 59, -8, -90 }, { 54, 7, 90 }, { 15, 8, 90 }, { 8.5, -4.5, -90 },
            { 0, 4, 90 }, { -37.5, 8, 90 }, { -41.5, -8.5, -90 }, { -48.5, 4.5, 90 }, { -54.5, -8.5, -90 },
            { -61.5, 4.5, 90 }, { -68.5, -3.8, -90 }, { -74.0, 7.5, 90 }, { -79.5, -8.5, -90 },
            { -114, 7.5, 90 }, { -120, -4.5, -90 },
        },
        hangar_floor = 8.45, -- the hangar deck above the ship's origin (DCS's figure)
        flight_deck = 20.15, -- the flight deck above the ship's origin (DCS's figure)
        aisle_z = 0,         -- down the middle of the hangar, between the stands
        -- elevators by DCS's number (from 0): ship x, z of the platform's centre
        elevators = { [0] = { 28.03, 28.99 }, [1] = { -19.30, 28.99 }, [2] = { -98.33, 28.99 }, [3] = { -104.42, -28.99 } },
        deck_z = 16,         -- the parking spot: inboard of the elevator
    }

    -- Which deck plan fits this ship, by its length (the Nimitz class and
    -- Stennis are 317-333 m in DCS).
    local function class_of(c)
        local len = tonumber(c.length) or 0
        if len >= 310 and len <= 345 then return NIMITZ end
        return nil
    end

    -- m/s towed nose first, pushed tail first, near the end; deg/s pivoting
    local TOW_SPEED, PUSH_SPEED, TOW_SLOW, TURN_RATE = 1.5, 0.8, 0.4, 10
    local HOOKUP_SECS, CHOCK_SECS = 4, 3
    -- the tug: m/s and deg/s
    local TUG_SPEED, TUG_TURN = 2.5, 45
    -- the tug's distance ahead of the aircraft's origin, its tow bar at the
    -- nose wheel (the BetteraircraftCarrier mod's figures, from the ME)
    local TUG_FWD = { ["F-14"] = 11.61 }
    local TUG_FWD_DEFAULT = 7.99

    local S = {
        phase = "off", plane = nil, since = 0, last = nil,
        msg = nil, bad = false, info = nil,
        spot = nil, elev = nil, route = nil, leg = 1,
        lift = nil, -- elevator watch: y0, ymin/ymax, moved_at, sent_at
        lift_follow = nil,
        redraw_at = 0,
    }

    local function say(text, bad)
        S.msg, S.bad = text, bad and true or false
        logmsg("deck: " .. tostring(text))
        if visible and state.tab == "deck" then pcall(redraw) end
    end

    local function enter(phase, text, bad)
        S.phase, S.since = phase, S.now or 0
        -- the DECK tab shows on a carrier, or when the crew can't work (to
        -- say why)
        local tab = phase ~= "off" and phase ~= "spawned"
        if tab ~= state.deck_tab then
            state.deck_tab = tab and true or false
            if visible then pcall(redraw) end
        end
        if text then say(text, bad) end
    end

    -- ship-frame maths on 12-number poses (x, y, z axes, then the point)
    local function to_ship(C, p)
        local dx, dy, dz = p[1] - C[10], p[2] - C[11], p[3] - C[12]
        return dx * C[1] + dy * C[2] + dz * C[3], dx * C[4] + dy * C[5] + dz * C[6], dx * C[7] + dy * C[8] + dz * C[9]
    end
    local function from_ship(C, x, y, z)
        return C[10] + C[1] * x + C[4] * y + C[7] * z,
            C[11] + C[2] * x + C[5] * y + C[8] * z,
            C[12] + C[3] * x + C[6] * y + C[9] * z
    end
    local function rel_heading(C, A)
        local hx = A[1] * C[1] + A[2] * C[2] + A[3] * C[3]
        local hz = A[1] * C[7] + A[2] * C[8] + A[3] * C[9]
        return math.deg(math.atan2(hz, hx))
    end
    -- A's axes turned by `dpsi` degrees about the ship's up axis (positive
    -- to starboard), so its pitch and roll against the deck are kept.
    local function turned(C, A, dpsi)
        local th = -math.rad(dpsi)
        local c, s = math.cos(th), math.sin(th)
        local u = { C[4], C[5], C[6] }
        local out = {}
        for k = 0, 2 do
            local v = { A[3 * k + 1], A[3 * k + 2], A[3 * k + 3] }
            local cx = { u[2] * v[3] - u[3] * v[2], u[3] * v[1] - u[1] * v[3], u[1] * v[2] - u[2] * v[1] }
            local d = u[1] * v[1] + u[2] * v[2] + u[3] * v[3]
            for i = 1, 3 do out[3 * k + i] = v[i] * c + cx[i] * s + u[i] * d * (1 - c) end
        end
        return out
    end
    local function pose_at(C, A, x, y, z, psi)
        local m = turned(C, A, psi - rel_heading(C, A))
        m[10], m[11], m[12] = from_ship(C, x, y, z)
        return m
    end
    local function wrap180(a) return ((a + 540) % 360) - 180 end

    local function deckmod() return http and http.deck end

    local function export(name)
        local f = type(Export) == 'table' and Export[name]
        if type(f) ~= 'function' then return nil end
        local ok, v = pcall(f)
        if ok then return v end
    end

    -- Where we are, to check the mover has the right aircraft. The Export
    -- API's own-ship data if the server allows it; otherwise the camera,
    -- which in the cockpit is within a few metres of the aircraft.
    local function own_point(camera_too)
        local me = export("LoGetSelfData")
        -- `Position` is a plain point in some DCS versions and {x, y, z, p}
        -- in others; `PositionAsMatrix` is always the matrix.
        local pos = type(me) == 'table' and me.Position
        local mat = type(me) == 'table' and me.PositionAsMatrix
        local p = type(pos) == 'table' and (type(pos.p) == 'table' and pos.p or pos)
        if type(p) == 'table' and tonumber(p.x) and tonumber(p.y) and tonumber(p.z) then
            return p, 2, "own-ship position"
        end
        p = type(mat) == 'table' and mat.p
        if type(p) == 'table' and tonumber(p.x) then return p, 2, "own-ship matrix" end
        -- Some servers' own-ship data has the latitude and longitude but no
        -- Position: DCS turns them into its own metres.
        local lla = type(me) == 'table' and me.LatLongAlt
        local conv = type(Export) == 'table' and Export.LoGeoCoordinatesToLoCoordinates
        if type(lla) == 'table' and lla.Lat and lla.Long and lla.Alt and type(conv) == 'function' then
            local ok, q = pcall(conv, lla.Long, lla.Lat)
            if ok and type(q) == 'table' and q.x and q.z then
                return { x = q.x, y = lla.Alt, z = q.z }, 5, "own-ship latitude/longitude"
            end
        end
        if not camera_too then return nil, nil, "own-ship data (camera after 8 s)" end
        local cam = export("LoGetCameraPosition")
        p = type(cam) == 'table' and cam.p
        if type(p) == 'table' and p.x then return p, 15, "camera" end
        return nil, nil, "no own-ship data or camera"
    end

    -- Which aircraft we are in: changes on every spawn.
    local function plane_id()
        local id
        if DCS.getPlayerUnit then
            local ok, u = pcall(DCS.getPlayerUnit)
            if ok and u and u ~= "" and u ~= 0 then id = "unit " .. tostring(u) end
        end
        if not id then
            local pid = export("LoGetPlayerPlaneId")
            if pid and pid ~= 0 then id = "plane " .. tostring(pid) end
        end
        if not id then
            local me = export("LoGetSelfData")
            if type(me) == 'table' and me.UnitName then id = "name " .. tostring(me.UnitName) end
        end
        return id
    end

    -- What the deck crew sees, logged when it changes, to debug it in DCS.
    local function diag(why)
        local own = export("LoIsOwnshipExportAllowed")
        local me = export("LoGetSelfData")
        local cam = export("LoGetCameraPosition")
        local line = string.format("deck: %s (phase %s, plane %s, own-ship export %s, self data %s, camera %s)",
            why, tostring(S.phase), tostring(S.plane), tostring(own), type(me), type(cam))
        if line ~= S.last_diag then
            S.last_diag = line
            logmsg(line)
        end
    end

    local function engines_off()
        local e = export("LoGetEngineInfo")
        if type(e) ~= 'table' or type(e.RPM) ~= 'table' then return nil end
        local l, r = tonumber(e.RPM.left) or 0, tonumber(e.RPM.right) or 0
        return l < 10 and r < 10
    end

    -- the carrier and our pose, both read this frame
    local function frame()
        local d = deckmod()
        local c, cerr = d.carrier()
        if not c then return nil, nil, cerr end
        local a, aerr = d.pose()
        if not a then return nil, nil, aerr end
        return c, a
    end

    local function fail(why)
        if S.elev and S.lift then pcall(deckmod().set_elevator, S.elev, 2) end
        if S.on_fail then S.on_fail() end
        enter("failed", "Tow stopped: " .. tostring(why), true)
    end

    local function hangar_start(c, A)
        local cls = S.cls
        local sx, y, sz = to_ship(c.pose, { A[10], A[11], A[12] })
        -- DCS keeps us on the spot we spawned on: if that is an elevator,
        -- it carries us when the elevator moves, wherever we are
        S.spawn = { sx, sz }
        logmsg(string.format("deck: spawned at ship x %.1f z %.1f, %.1f m up", sx, sz, y))
        -- a free stand, nearest the starboard elevators first (they're the
        -- ones with the shortest tow)
        local free, taken = {}, {}
        for _, st in ipairs(cls.hangar) do
            local wx, wy, wz = from_ship(c.pose, st[1], cls.hangar_floor + 1, st[2])
            local n, nerr = deckmod().others_near(wx, wy, wz, 9)
            if n == nil then
                logmsg("deck: can't check the hangar stands: " .. tostring(nerr))
                n = 0
            end
            if n == 0 then free[#free + 1] = st else taken[#taken + 1] = string.format("%.0f/%.0f", st[1], st[2]) end
        end
        if #taken > 0 then logmsg("deck: hangar stands taken: " .. table.concat(taken, " ")) end
        if #free == 0 then
            enter("deck", "Every hangar stand is taken: you stay on the flight deck.")
            return
        end
        local spot = free[math.random(#free)]
        -- keep the wheels' height above the deck: drop by the hangar's depth,
        -- plus a hand's breadth so it settles onto the floor
        local hy = y - (cls.flight_deck - cls.hangar_floor) + 0.3
        local m = pose_at(c.pose, A, spot[1], hy, spot[2], spot[3])
        local ok, err = deckmod().relocate(m)
        if not ok then
            enter("deck", "Couldn't put you in the hangar: " .. tostring(err), true)
            return
        end
        S.spot = spot
        logmsg(string.format("deck: into hangar stand %.1f/%.1f heading %d", spot[1], spot[2], spot[3]))
        S.floor_dy = hy - cls.hangar_floor
        enter("hangar", "On a hangar stand. Release the parking brake, then ask for a tow.")
        S.ask_tug()
    end

    local function begin(now)
        local d = deckmod()
        local p, tol, src = own_point(S.now and S.now - S.since >= 8)
        if not p then
            diag("waiting: " .. src) -- the Export API isn't up yet: try next frame
            S.waiting = src
            return
        end
        S.waiting = nil
        if not S.said_self then
            S.said_self = true
            local me, keys = export("LoGetSelfData"), {}
            if type(me) == 'table' then for k in pairs(me) do keys[#keys + 1] = tostring(k) end end
            table.sort(keys)
            logmsg("deck: own-ship data has: " .. (#keys > 0 and table.concat(keys, " ") or "nothing"))
        end
        local r = d.probe(p.x, p.y, p.z, tol)
        logmsg(string.format("deck: probe reference (%s) %.1f %.1f %.1f, found %s", src, p.x, p.y, p.z,
            type(r.seen) == 'table' and string.format("%.1f %.1f %.1f", r.seen[1], r.seen[2], r.seen[3]) or "nothing"))
        logmsg(string.format("deck: probe (from %s) ok=%s why=%s d=%s box_ok=%s box_why=%s box_n=%s overridden=%s slots=%s/%s",
            src, tostring(r.ok), tostring(r.why), tostring(r.d), tostring(r.box_ok), tostring(r.box_why),
            tostring(r.box_n), tostring(r.overridden), tostring(r.force_slot), tostring(r.pos_slot)))
        if not r.ok then
            -- once a spawn: everything the DLL knows about where we are, and
            -- what the Export API says
            if not S.dumped and d.dump then
                S.dumped = true
                local me = export("LoGetSelfData")
                local function v3(t)
                    if type(t) ~= 'table' then return tostring(t) end
                    return string.format("%s %s %s", tostring(t.x), tostring(t.y), tostring(t.z))
                end
                if type(me) == 'table' then
                    local pos, mat = me.Position, me.PositionAsMatrix
                    logmsg("deck: own-ship Position " .. v3(type(pos) == 'table' and pos.p or pos)
                        .. ", PositionAsMatrix p " .. v3(type(mat) == 'table' and mat.p)
                        .. " x " .. v3(type(mat) == 'table' and mat.x) .. " y " .. v3(type(mat) == 'table' and mat.y)
                        .. ", LatLongAlt " .. v3(me.LatLongAlt and { x = me.LatLongAlt.Lat, y = me.LatLongAlt.Alt,
                            z = me.LatLongAlt.Long }))
                end
                local ok, lines = pcall(d.dump, p.x, p.y, p.z)
                if ok and type(lines) == 'table' then
                    for _, l in ipairs(lines) do logmsg("deck: dump " .. tostring(l)) end
                else
                    logmsg("deck: dump failed: " .. tostring(lines))
                end
            end
            enter("unavailable", "The deck crew can't move this aircraft: " .. tostring(r.why), true)
            return
        end
        if not r.box_ok then
            enter("unavailable", "The deck crew can't find the carrier: " .. tostring(r.box_why), true)
            return
        end
        local c, A, err = frame()
        if not c then
            logmsg("deck: no carrier here: " .. tostring(err))
            enter("off") -- not on a carrier: nothing to do
            S.info = tostring(err)
            return
        end
        S.info = string.format("ship %.0f m long, deck %.1f m, type %s, %.0f m away", tonumber(c.length) or 0,
            tonumber(c.deck) or 0, tostring(c.typ), tonumber(c.dist) or 0)
        logmsg("deck: carrier " .. S.info)
        S.cls = class_of(c)
        if not S.cls then
            enter("unsupported", "This carrier isn't supported yet (" .. S.info .. ")", true)
            return
        end
        local _, y = to_ship(c.pose, { A[10], A[11], A[12] })
        if y < S.cls.flight_deck - 5 then
            S.floor_dy = y - S.cls.hangar_floor
            enter("hangar", "In the hangar. Release the parking brake, then ask for a tow.")
            S.ask_tug()
            return
        end
        if cfg.hangar_start == false then
            enter("deck", "On the flight deck (hangar start is off).")
            return
        end
        local off = engines_off()
        logmsg("deck: on the flight deck, engines off: " .. tostring(off))
        if off == false then
            enter("deck", "Hot start: you stay on the flight deck.")
        else
            hangar_start(c, A)
        end
    end

    -- ── Server: elevators everyone sees, and the tug ──
    -- On a Vector Strike server the engine works the elevator too (so other
    -- players see it move) and spawns the tow tractor (bflib's deck.rs). The
    -- request is a chat line the engine swallows, like the panel's key.
    local function server(cmd)
        if not cfg.deck_crew or not (in_multiplayer() and server_confirmed()) then return false end
        local ok, err = pcall(net.send_chat, "-cockpitdeck " .. cmd, false)
        if not ok then logmsg("deck: asking the server for " .. cmd .. ": " .. tostring(err)) end
        return ok
    end

    local function tug_fwd()
        local ok, t = pcall(function() return DCS.getPlayerUnitType and DCS.getPlayerUnitType() end)
        t = ok and type(t) == 'string' and t or ""
        for pre, f in pairs(TUG_FWD) do
            if t:sub(1, #pre) == pre then return f end
        end
        return TUG_FWD_DEFAULT
    end

    function S.ask_tug()
        if S.tug then return end
        if server("tug on") then
            S.tug = { asked = S.now or 0, tries = 0, found = false, fwd = tug_fwd() }
            logmsg("deck: asked the server for a tug")
        end
    end

    local function release_tug()
        if not S.tug then return end
        S.tug = nil
        pcall(deckmod().drop_tug)
        server("tug off")
    end

    -- ── Wheel chocks ──
    -- The F8 menu's way: its ground crew items send
    -- wMsgLeaderGroundToggleWheelChocks (true = place) through the player's
    -- communicator, kept in the menu's `data` table. Works only where the
    -- menu shares the panel's Lua state.
    local function radio_chocks(on)
        local M = rawget(_G, "Message")
        local msg = type(M) == 'table' and M.wMsgLeaderGroundToggleWheelChocks
        if not msg then return nil, "no Message table" end
        local f = rawget(_G, "getCommunicatorId")
        if type(f) ~= 'function' then return nil, "the F8 menu isn't loaded here" end
        if type(debug) ~= 'table' or type(debug.getupvalue) ~= 'function' then return nil, "no debug library" end
        local data
        for i = 1, 60 do
            local n, v = debug.getupvalue(f, i)
            if n == nil then break end
            if n == "data" and type(v) == 'table' then data = v break end
        end
        local comm = data and data.pComm
        if not comm then return nil, "no radio communicator" end
        local sent, err = pcall(function() comm:sendRawMessage(msg, { on and true or false }) end)
        if not sent then return nil, tostring(err) end
        return true
    end

    -- On a carrier the chocks and chains are the ship's, by parking spot
    -- (woShip::SetWheelchocksFlag): the DLL sets every spot's flag. The F8
    -- menu's message too, where it can be sent. nil and why when neither.
    local function chocks(on)
        local d = deckmod()
        local n, nerr = nil, "the DLL has no ship_chocks"
        if d.ship_chocks then n, nerr = d.ship_chocks(on) end
        if n then
            logmsg(string.format("deck: set the carrier's chocks flag %s on its %d parking spots",
                on and "on" or "off", n))
        else
            logmsg("deck: the carrier's chocks flag: " .. tostring(nerr))
        end
        local ok, err = radio_chocks(on)
        if ok then logmsg("deck: asked the ground crew by radio too") end
        if ok or n then return true end
        return nil, tostring(nerr) .. "; " .. tostring(err)
    end

    -- ── The tug ──
    -- The server's tug lies under the sea until it is found; then the panel
    -- drives it (T.x, T.z, T.psi: ship frame, on T.level's deck) or keeps it
    -- at our nose wheel while hooked up (T.attached).
    local function hitch(C, A, fwd)
        local x, _, z = to_ship(C, { A[10], A[11], A[12] })
        local psi = rel_heading(C, A)
        local h = math.rad(psi)
        return x + math.cos(h) * fwd, z + math.sin(h) * fwd, wrap180(psi + 180)
    end

    local function tug_ready()
        local T = S.tug
        return T and T.found and not T.lost and T
    end

    -- One frame of driving along T.path ({x, z, rev = backing up}), then
    -- turning on the spot to T.final. true when there.
    local function drive(T, dt)
        local p = T.path and T.path[1]
        if not p then
            if T.final then
                local d = wrap180(T.final - T.psi)
                T.psi = wrap180(T.psi + math.max(-TUG_TURN * dt, math.min(TUG_TURN * dt, d)))
                if math.abs(d) < 1 then T.psi, T.final = T.final, nil end
            end
            return T.final == nil
        end
        local dx, dz = p[1] - T.x, p[2] - T.z
        local dist = math.sqrt(dx * dx + dz * dz)
        if dist < 0.15 then
            table.remove(T.path, 1)
            return false
        end
        local travel = math.deg(math.atan2(dz, dx))
        local d = wrap180((p.rev and wrap180(travel + 180) or travel) - T.psi)
        T.psi = wrap180(T.psi + math.max(-TUG_TURN * dt, math.min(TUG_TURN * dt, d)))
        if math.abs(d) < 30 then
            local s = math.min(dist, TUG_SPEED * dt)
            T.x, T.z = T.x + dx / dist * s, T.z + dz / dist * s
        end
        return false
    end

    -- Find the tug, then put it where it is this frame.
    local function tug_tick(c, A, mt, dt)
        local T = S.tug
        if not T or T.lost then return end
        local C = c.pose
        if not T.found then
            if mt - T.asked < 1.5 or mt < (T.next or 0) then return end
            T.next, T.tries = mt + 1, T.tries + 1
            local x, _, z = to_ship(C, { A[10], A[11], A[12] })
            local wx, _, wz = from_ship(C, x, 0, z)
            local d, err = deckmod().find_tug(wx, wz, C[11] - 3, 30)
            if d then
                T.found = true
                logmsg(string.format("deck: found the tug %.1f m across from us", d))
            elseif T.tries >= 15 then
                T.lost = true
                logmsg("deck: no tug turned up: " .. tostring(err))
            end
            return
        end
        if T.attached then
            T.x, T.z, T.psi = hitch(C, A, T.fwd)
        elseif T.x then
            drive(T, dt)
        else
            return -- still under the sea: nothing asked for it yet
        end
        local y = T.level == "deck" and S.cls.flight_deck or S.cls.hangar_floor
        local ok, err = deckmod().place_tug(pose_at(C, A, T.x, y, T.z, T.psi))
        if not ok then
            T.lost = true
            logmsg("deck: lost the tug: " .. tostring(err))
        end
    end

    -- ── Towing ──
    -- A tug only ever moves an aircraft along its own nose-to-tail line,
    -- towing it nose first or pushing it tail first, or pivots it on the
    -- spot. Legs: { "line", x, z } (which way round is worked out when the
    -- leg starts) and { "pivot", heading }, in the ship's frame.
    local function line_leg(x, z) return { "line", x, z } end
    local function pivot_leg(h) return { "pivot", h } end

    -- One frame of a leg, from where the tow has put us (S.cmd: ship x, y,
    -- z, heading), not where DCS says we are: brakes and chocks pull an
    -- aircraft back a little every frame, and starting each frame from
    -- there would undo the tow.
    local function tow_step(c, A, leg, dt)
        local C = c.pose
        local Q = S.cmd
        local x, y, z, psi = Q.x, Q.y, Q.z, Q.psi
        local function put(nx, nz, npsi)
            local ok, err = deckmod().place(pose_at(C, A, nx, y, nz, npsi))
            if not ok then return nil, err end
            Q.x, Q.z, Q.psi = nx, nz, wrap180(npsi)
            return true
        end
        if leg[1] == "pivot" then
            local dpsi = wrap180(leg[2] - psi)
            local turn = math.max(-TURN_RATE * dt, math.min(TURN_RATE * dt, dpsi))
            local ok, err = put(x, z, psi + turn)
            if not ok then return nil, err end
            return math.abs(dpsi) < 0.5
        end
        local dx, dz = leg[2] - x, leg[3] - z
        local dist = math.sqrt(dx * dx + dz * dz)
        if dist < 0.1 then return true end
        local along = math.deg(math.atan2(dz, dx))
        -- tail first if the target is behind us
        if leg.rev == nil then leg.rev = math.abs(wrap180(along - psi)) > 90 end
        local want = leg.rev and wrap180(along + 180) or along
        local v = dist < 3 and TOW_SLOW or (leg.rev and PUSH_SPEED or TOW_SPEED)
        local s = math.min(dist, v * dt)
        -- keep the aircraft lined up with the leg (small corrections only)
        local dpsi = wrap180(want - psi)
        local turn = math.max(-2 * dt, math.min(2 * dt, dpsi))
        local ok, err = put(x + dx / dist * s, z + dz / dist * s, psi + turn)
        if not ok then return nil, err end
        return dist - s < 0.1
    end

    -- Follow S.route from S.leg; true once past `last_leg`. Warns once when
    -- the aircraft hardly moves: something (chocks, the parking brake) is
    -- holding it against the tug.
    local function follow(k, last_leg)
        local t = S.route[S.leg]
        if not t or S.leg > last_leg then return true end
        local x, _, z = to_ship(k.c.pose, { k.A[10], k.A[11], k.A[12] })
        local psi = rel_heading(k.c.pose, k.A)
        if not S.cmd then
            local _, y = to_ship(k.c.pose, { k.A[10], k.A[11], k.A[12] })
            S.cmd = { x = x, y = y, z = z, psi = psi }
        end
        -- held so hard the aircraft can't keep up with the tow
        local lag = math.sqrt((x - S.cmd.x) ^ 2 + (z - S.cmd.z) ^ 2)
        if lag > 2 then
            fail(string.format("the aircraft is %.1f m behind the tow: something is holding it", lag))
            return false
        end
        local W = S.watch
        if not W or W.leg ~= S.leg then
            S.watch = { leg = S.leg, t = k.mt, x = x, z = z, psi = psi }
        elseif k.mt - W.t >= 3 then
            local moved = math.sqrt((x - W.x) ^ 2 + (z - W.z) ^ 2) + math.abs(wrap180(psi - W.psi)) / 10
            if moved < 0.3 and not S.warned_held then
                S.warned_held = true
                say("The aircraft is being held: release the parking brake (and check the chocks are off).", true)
            end
            S.watch = { leg = S.leg, t = k.mt, x = x, z = z, psi = psi }
        end
        local done, err = tow_step(k.c, k.A, t, k.dt)
        if done == nil then fail(err) return false end
        if done then S.leg = S.leg + 1 end
        return S.leg > last_leg
    end

    -- Is our elevator all the way down (`down`) or up, and has it held
    -- still for 1.5 s? Also its height.
    local function lift_at(down, mt)
        local _, y = deckmod().elevator(S.elev)
        if not y then return false end
        local L = S.lift
        if not L.y or math.abs(y - L.y) > 0.02 then L.y, L.moved_at = y, mt end
        local there = down and y < S.cls.hangar_floor + 1 or (not down and y > S.cls.flight_deck - 0.5)
        return there and mt - L.moved_at > 1.5, y
    end

    -- Command our elevator here (`every` seconds at most) and, every 5 s,
    -- ask the server to do the same for everyone.
    local function command_lift(cmd, now, every)
        if now - (S.lift.sent_at or -100) >= every then
            S.lift.sent_at = now
            local ok, err = deckmod().set_elevator(S.elev, cmd)
            if not ok then fail("elevator: " .. tostring(err)) return end
        end
        if now - (S.lift.server_at or -100) >= 5 or S.lift.server_cmd ~= cmd then
            S.lift.server_at, S.lift.server_cmd = now, cmd
            server((cmd == 1 and "lower " or "raise ") .. S.elev)
        end
    end

    local api = {}

    local function end_tow(phase, text, bad)
        release_tug()
        S.hold_down, S.need_chocks = nil, nil
        enter(phase, text, bad)
    end

    -- a failed tow gives the tug back and leaves the elevator to DCS's crew
    function S.on_fail()
        if S.elev then server("raise " .. S.elev) end
        S.hold_down, S.need_chocks = nil, nil
        release_tug()
    end

    -- ── The steps, in the deck crew's order ──
    -- The tug drives from (sx, sz) on `level` to our nose wheel. Skipped
    -- when there is no tug.
    local function tug_in(label, level, start)
        return {
            label = label,
            enter = function() S.tug_wait = nil end,
            run = function(k)
                local T = S.tug
                if not T or T.lost then return true end
                if not T.found then
                    if k.t > 25 then
                        T.lost = true
                        logmsg("deck: no tug in time: the deck crew pushes you by hand")
                        return true
                    end
                    return false
                end
                if not S.tug_wait then
                    S.tug_wait = true
                    local sx, sz = start(k)
                    local hx, hz, hpsi = hitch(k.c.pose, k.A, T.fwd)
                    T.level, T.attached = level, false
                    T.x, T.z = sx, sz
                    T.psi = math.deg(math.atan2(hz - sz, hx - sx))
                    T.path, T.final = { { hx, hz } }, hpsi
                end
                return drive(T, 0) -- tug_tick moves it; this only asks if it's there
            end,
        }
    end

    -- The tug backs off our nose 4 m, then drives to `away`.
    local function tug_out(label, away)
        return {
            label = label,
            enter = function(k)
                local T = tug_ready()
                if not T or not k.c then return end
                T.attached = false
                local h = math.rad(rel_heading(k.c.pose, k.A))
                local ax, az = away(k)
                T.path = { { T.x + math.cos(h) * 4, T.z + math.sin(h) * 4, rev = true }, { ax, az } }
                T.final = nil
            end,
            run = function()
                local T = tug_ready()
                return not T or drive(T, 0)
            end,
        }
    end

    local function hook_up(label)
        return {
            label = label,
            run = function(k)
                if k.t < HOOKUP_SECS then return false end
                local T = tug_ready()
                if T then T.attached = true end
                return true
            end,
        }
    end

    -- Chocks and chains off (on = false) or on. The panel asks the ground
    -- crew itself; if it can't, the player is asked to, from the F8 menu.
    local function chock_step(label, on)
        return {
            label = label,
            enter = function()
                local ok, err = chocks(on)
                S.chocks_auto, S.chocks_ack = ok and true or false, false
                if ok then
                    S.need_chocks = nil
                    logmsg("deck: asked the ground crew to " .. (on and "place" or "remove") .. " the chocks")
                else
                    logmsg("deck: can't work the chocks from the panel: " .. tostring(err))
                    S.need_chocks = on and "place" or "remove"
                    say(on and "Chocks on, please: F8 > Ground Crew > Wheel chocks > Place, then press \"Chocks are on\"."
                        or "Chocks off, please: F8 > Ground Crew > Wheel chocks > Remove, then press \"Chocks are off\".")
                end
            end,
            run = function(k)
                if S.chocks_auto then return k.t >= CHOCK_SECS end
                return S.chocks_ack
            end,
            leave = function() S.need_chocks = nil end,
        }
    end

    local function build_steps(cls, e, side, along_sign)
        local function legs(last) return function(k) return follow(k, last) end end
        return {
            tug_in("Tug drives up to your nose", "hangar", function(k)
                local x = to_ship(k.c.pose, { k.A[10], k.A[11], k.A[12] })
                return x + 25 * along_sign, cls.aisle_z
            end),
            hook_up("Tow bar hooked to your nose wheel"),
            chock_step("Chocks and chains off", false),
            { label = "Towed to elevator " .. (S.elev + 1), enter = function() S.trace = 30 end, run = legs(4) },
            {
                label = "Elevator " .. (S.elev + 1) .. " comes down",
                enter = function(k) S.hold_down = true command_lift(1, k.mt, 0) end,
                run = function(k)
                    if k.t > 60 then return nil, string.format("elevator %d didn't come down", S.elev + 1) end
                    return (lift_at(true, k.mt))
                end,
            },
            { label = "Pushed onto the elevator", run = legs(6) },
            chock_step("Chocks on, tow bar off", true),
            tug_out("Tug drives back into the hangar", function()
                return e[1] - 25 * along_sign, cls.aisle_z
            end),
            {
                label = "Elevator raises you to the flight deck",
                enter = function(k)
                    S.hold_down = nil
                    local _, y = to_ship(k.c.pose, { k.A[10], k.A[11], k.A[12] })
                    local _, ly = deckmod().elevator(S.elev)
                    S.lift = { ay0 = y, y0 = ly }
                    command_lift(2, k.mt, 0)
                end,
                run = function(k)
                    local up, ly = lift_at(false, k.mt)
                    local L = S.lift
                    local x, y, z = to_ship(k.c.pose, { k.A[10], k.A[11], k.A[12] })
                    -- If the platform rises without us (DCS doesn't carry an
                    -- aircraft it has been moving), ride it by hand.
                    if ly and L.y0 and math.abs(ly - L.y0) > 1 and math.abs(y - L.ay0) < 0.5 then
                        S.lift_follow = true
                    end
                    if S.lift_follow and ly and L.y0 then
                        local want = L.ay0 + (ly - L.y0)
                        if math.abs(want - y) > 0.01 then
                            local ok, perr = deckmod().place(pose_at(k.c.pose, k.A, x, want, z, rel_heading(k.c.pose, k.A)))
                            if not ok then return nil, perr end
                        end
                    end
                    if up then S.lift_follow = nil return true end
                    if k.t > 45 then return nil, string.format("elevator %d didn't come up", S.elev + 1) end
                    return false
                end,
            },
            tug_in("Deck tug drives up to your nose", "deck", function()
                return e[1] + 30, side * (cls.deck_z - 4)
            end),
            hook_up("Tow bar hooked up again"),
            chock_step("Chocks and chains off", false),
            { label = "Towed clear to a parking spot", run = legs(8) },
            chock_step("Chocks and chains on, tow bar off", true),
            tug_out("Tug drives away", function()
                return e[1] + 25, side * (cls.deck_z - 12)
            end),
        }
    end

    local function start_step(i, mt)
        S.step, S.step_t0, S.cmd = i, mt, nil
        local st = S.steps[i]
        if not st then
            end_tow("done", "Chocks and chains on, the tug's gone. Ready for start-up.")
            return
        end
        logmsg(string.format("deck: step %d/%d: %s", i, #S.steps, st.label))
        if st.enter then
            local c, A = frame()
            st.enter({ c = c, A = A, mt = mt, t = 0, dt = 0 })
        end
        if S.phase == "towing" and not S.need_chocks then say(st.label .. "...") end
    end

    local function run_step(c, A, mt, dt)
        local st = S.steps[S.step]
        if not st then return end
        local done, err = st.run({ c = c, A = A, mt = mt, dt = dt, t = mt - S.step_t0 })
        if done == nil and err then fail(err) return end
        if done and S.phase == "towing" then
            if st.leave then st.leave() end
            start_step(S.step + 1, mt)
        end
    end

    function api.start_tow()
        if S.phase ~= "hangar" then return end
        local cls = S.cls
        local c, A, err = frame()
        if not c then fail(err) return end
        local x = to_ship(c.pose, { A[10], A[11], A[12] })
        -- the nearest elevator, fore and aft, but never the one we spawned
        -- on: DCS would carry us down with it, through the hangar floor
        local best
        for i = 0, 3 do
            local e = cls.elevators[i]
            local under = e and S.spawn and math.abs(e[1] - S.spawn[1]) < 15 and math.abs(e[2] - S.spawn[2]) < 12
            if under then
                logmsg(string.format("deck: not using elevator %d: we spawned on it", i + 1))
            elseif e and (not best or math.abs(e[1] - x) < math.abs(cls.elevators[best][1] - x)) then
                best = i
            end
        end
        if not best then fail("no elevator to use") return end
        S.elev = best
        local e = cls.elevators[S.elev]
        local along = e[1] >= x and 0 or 180
        local side = e[2] >= 0 and 1 or -1
        S.route = {
            line_leg(x, cls.aisle_z),               -- 1 pushed back out of the stand
            pivot_leg(along),                       -- 2 turned to face down the hangar
            line_leg(e[1], cls.aisle_z),            -- 3 towed along it to the elevator's bay
            pivot_leg(-side * 90),                  -- 4 nose away from the elevator
            line_leg(e[1], e[2]),                   -- 5 pushed tail first onto the platform
            pivot_leg(0),                           -- 6 turned fore and aft on it
            pivot_leg(-side * 90),                  -- 7 up top: nose inboard
            line_leg(e[1], side * cls.deck_z),      -- 8 towed off the elevator to the spot
        }
        S.leg, S.lift, S.watch, S.warned_held = 1, {}, nil, nil
        S.steps = build_steps(cls, e, side, along == 0 and 1 or -1)
        S.ask_tug()
        enter("towing")
        start_step(1, S.now or 0)
    end

    function api.stop_tow()
        if S.phase ~= "towing" then return end
        end_tow("stopped", "Tow stopped where you are. The deck crew will take the elevator back up.")
    end

    -- the player says they've worked the chocks from the F8 menu
    function api.chocks_done()
        if S.need_chocks then S.chocks_ack = true end
    end

    local TOWING = { towing = true }

    -- Look again, as on a fresh spawn: after the hangar start is turned on,
    -- or when the crew couldn't work.
    function api.retry()
        if TOWING[S.phase] or S.phase == "hangar" then return end
        release_tug()
        S.msg, S.bad, S.said_self, S.dumped = nil, false, nil, nil
        enter("spawned")
        if visible and state.tab == "deck" then pcall(redraw) end
    end

    function api.toggle_hangar_start()
        cfg.hangar_start = cfg.hangar_start == false
        save_config()
        if visible and state.tab == "deck" then pcall(redraw) end
    end

    function api.tick(now)
        local d = deckmod()
        if not d then
            if not S.said_nodll then
                S.said_nodll = true
                logmsg("deck: off: bfcockpit_net has no deck table (needs 1.2)")
            end
            return
        end
        local mt = (DCS.getModelTime and DCS.getModelTime()) or now
        local dt = math.min(0.1, math.max(0, mt - (S.last or mt)))
        S.last, S.now = mt, mt
        local id = plane_id()
        if id ~= S.plane then
            -- a new aircraft (or none): the old one's tug and elevator go
            if S.elev and TOWING[S.phase] then server("raise " .. S.elev) end
            release_tug()
            S.plane, S.msg, S.bad, S.route, S.spot, S.elev, S.lift = id, nil, false, nil, nil, nil, nil
            S.waiting, S.info, S.floor_dy, S.spawn, S.trace = nil, nil, nil, nil, nil
            S.steps, S.step, S.hold_down, S.need_chocks = nil, nil, nil, nil
            enter(id and "spawned" or "off")
            diag(id and "new aircraft" or "out of an aircraft")
            return
        end
        local ph = S.phase
        if ph == "spawned" then
            if mt - S.since >= 2 then begin(now) end
            -- still waiting after a while: show the tab, saying why
            if S.phase == "spawned" and mt - S.since > 6 and not state.deck_tab then
                state.deck_tab = true
                if visible then pcall(redraw) end
            end
            return
        end
        if ph ~= "hangar" and not TOWING[ph] then return end
        local c, A, err = frame()
        if not c then
            if TOWING[ph] then
                local P = d.pose()
                logmsg(string.format("deck: lost the carrier (%s); last on it at ship %s; now at %s", tostring(err),
                    S.last_on or "?", P and string.format("%.1f %.1f %.1f", P[10], P[11], P[12]) or "?"))
                fail(err)
            end
            return
        end
        do
            local x, y, z = to_ship(c.pose, { A[10], A[11], A[12] })
            S.last_on = string.format("%.2f %.2f %.2f heading %.1f", x, y, z, rel_heading(c.pose, A))
            if (S.trace or 0) > 0 then
                S.trace = S.trace - 1
                local _, ly = d.elevator(S.elev or 0)
                logmsg(string.format("deck: trace step %s at ship %s, elevator %s y %s",
                    tostring(S.step), S.last_on, tostring((S.elev or 0) + 1), tostring(ly)))
            end
        end
        tug_tick(c, A, mt, dt)
        if TOWING[ph] then
            -- DCS's own deck crew would send a lowered elevator back up
            if S.hold_down then command_lift(1, mt, 0.5) end
            if S.phase == "towing" then run_step(c, A, mt, dt) end
        end
        if visible and state.tab == "deck" and mt >= (S.redraw_at or 0) then
            S.redraw_at = mt + 0.5
            pcall(redraw)
        end
    end

    function api.rows()
        local rows = {}
        rows[#rows + 1] = { text = "Carrier deck", skin = skins.head }
        if not deckmod() then
            add_text(rows, "This needs bfcockpit_net.dll 1.2 or newer -- re-run the Vector Strike installer.", skins.bad)
            return rows
        end
        if S.phase == "off" or S.phase == "spawned" then
            add_text(rows, S.phase == "spawned" and ("Checking where you are..."
                .. (S.waiting and (" (waiting: " .. S.waiting .. ")") or ""))
                or "Not on a carrier. Start cold on a Nimitz-class carrier to begin in the hangar.", skins.label)
        elseif S.steps and (S.phase == "towing" or S.phase == "done") then
            local at = S.phase == "done" and #S.steps + 1 or (S.step or 1)
            for i, st in ipairs(S.steps) do
                local mark = i < at and "[x] " or (i == at and "[>] " or "[  ] ")
                rows[#rows + 1] = { text = mark .. st.label, skin = i == at and skins.good or skins.label }
            end
            rows[#rows + 1] = { text = "", h = px(6) }
        end
        if S.msg then add_text(rows, S.msg, S.bad and skins.bad or skins.text) end
        if S.tug and TOWING[S.phase] then
            add_text(rows, S.tug.lost and "Tug: none (the server didn't send one)"
                or (S.tug.found and (S.tug.attached and "Tug: hooked up" or "Tug: driving")
                or "Tug: on its way"), skins.label)
        end
        rows[#rows + 1] = { text = "", h = px(6) }
        if S.phase == "hangar" then
            rows[#rows + 1] = { button = true, text = "Tow me to the flight deck", skin = skins.go, action = api.start_tow }
        elseif TOWING[S.phase] then
            if S.need_chocks then
                rows[#rows + 1] = { button = true, skin = skins.go, action = api.chocks_done,
                    text = S.need_chocks == "place" and "Chocks are on" or "Chocks are off" }
            end
            rows[#rows + 1] = { button = true, text = "Stop the tow", action = api.stop_tow }
        end
        if S.phase == "unavailable" or S.phase == "failed" or S.phase == "deck" or S.phase == "unsupported"
            or S.phase == "stopped" then
            rows[#rows + 1] = { button = true, text = "Check again", skin = skins.go, action = api.retry }
        end
        rows[#rows + 1] = { button = true, action = api.toggle_hangar_start,
            text = "Start in the hangar on a cold start: " .. (cfg.hangar_start == false and "OFF" or "ON") }
        if S.info then
            rows[#rows + 1] = { text = "", h = px(6) }
            add_text(rows, S.info, skins.status)
        end
        add_text(rows, cfg.deck_crew and in_multiplayer() and server_confirmed()
            and "The server works the elevator for everyone and sends the tug."
            or "The elevator moves on your screen only, and there's no tug: the server doesn't run the deck crew.",
            skins.status)
        return rows
    end

    return api
end)()

renderers.deck = function() return deck_api.rows() end

DCS.setUserCallbacks({
    onSimulationFrame = function()
        -- The GUI is only guaranteed to be up once a mission is running, so
        -- the window is made on the first frame rather than at load.
        if not window and not create_failed then
            local ok, err = pcall(create)
            if not ok then
                create_failed = true
                logmsg("FATAL: could not create the panel: " .. tostring(err))
                window = nil
            elseif state.reopen then
                state.reopen = nil
                pcall(show)
            end
        end

        local now = os.clock()
        if window and now >= next_revive then
            next_revive = now + 2
            revive("periodic check")
        end
        if now >= next_settings then
            next_settings = now + SETTINGS_EVERY
            local ok, err = pcall(recheck_settings)
            if not ok then logmsg("reading settings failed: " .. tostring(err)) end
        end

        pump_network()

        if state.note and now >= state.note.expires then set_note(nil) end

        local ok_w, err_w = pcall(wheel_update, now)
        if not ok_w then logmsg("wheel update errored: " .. tostring(err_w)) end

        local ok_a, err_a = pcall(aar_api.tick, now)
        if not ok_a then logmsg("refuelling lights errored: " .. tostring(err_a)) end

        local ok_dk, err_dk = pcall(deck_api.tick, now)
        if not ok_dk then logmsg("deck errored: " .. tostring(err_dk)) end

        -- The wiki fetches for itself: it needs neither the key nor a
        -- confirmed server.
        if visible and state.tab == "wiki" and wiki_api.tick then
            local ok_k, err_k = pcall(wiki_api.tick, now)
            if not ok_k then logmsg("wiki update errored: " .. tostring(err_k)) end
        end
        -- So does the dashboard (dash_api.tick asks for a known server).
        if visible and state.tab == "dash" and dash_api.tick then
            local ok_d, err_d = pcall(dash_api.tick, now)
            if not ok_d then logmsg("dashboard update errored: " .. tostring(err_d)) end
        end

        if (visible or wheel.open) and key_ready_at and now >= key_ready_at and not server_check.range then
            if now >= state.next_fetch then
                local t = visible and tab_def(state.tab) or nil
                state.next_fetch = now + (t and t.every or 5)
                local names = {}
                for _, name in ipairs(t and t.fetch or {}) do names[name] = true end
                -- The wheel is built from the F10 menu, and its pins and
                -- presets depend on the aircraft.
                if wheel.open then names.menu, names.status, names.cargo = true, true, true end
                for name in pairs(names) do fetch(name) end
            end
            if now >= state.next_feed then
                state.next_feed = now + FEED_EVERY
                fetch_feed()
            end
        end
    end,

    onSimulationStart = function()
        pcall(revive, "mission start")
    end,

    onMissionLoadEnd = function()
        pcall(revive, "mission loaded")
    end,

    onSimulationStop = function()
        pcall(close_wheel)
        pcall(hide)
        pcall(reset_session)
    end,

    onShowRadioMenu = function()
        if not settings.open_on_comms then return end
        local ok, err = pcall(show)
        if not ok then logmsg("onShowRadioMenu errored: " .. tostring(err)) end
    end,

    -- A different server is a different campaign, player id and key.
    onNetMissionChanged = function()
        pcall(reset_session)
        if visible then refresh_now() end
    end,

    onNetDisconnect = function()
        forget_key()
        pcall(close_wheel)
        pcall(hide)
        pcall(reset_session)
    end,
})

-- Materialise the settings file on first run so there is something to edit.
save_config()

-- For bfcockpit/tools/luatest.lua, which runs this file outside DCS with
-- stand-ins for dxgui and the DLL. Never set inside DCS.
if rawget(_G, "BFCOCKPIT_TEST") then
    BFCOCKPIT_TEST.panel = {
        state = state, cfg = cfg, settings = settings, skins = skins, wiki_api = wiki_api, dash_api = dash_api,
        show = function() show() end, hide = function() hide() end,
        select_tab = function(id) select_tab(id) end, render = function() render() end,
        widgets = function() return { tabs = w_tabs, back = w_back, crumb = w_crumb, pane = w_pane, window = window } end,
        rows = function() return pool, pool_actions end,
        label_em = label_em, wrap = wrap, px = px,
        set_opacity = function(v) set_opacity(v) end,
        gui_scale = function(v) GUI_SCALE = v end,
        menu_level = menu_level, crumb_of = crumb_of, opened_by = opened_by,
    }
end

logmsg("hooks registered (api " .. tostring(cfg.api) .. ")")
