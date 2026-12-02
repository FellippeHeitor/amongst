# Amongst

A small online multiplayer game written in QB64. Players walk crewmate-style characters around a shared map, chat, and shoot each other. Development was active in Oct–Nov 2020.

## Files

- `amongst.bas`: the game. An 800×600 window; all graphics are drawn in code (`generateImages`). It has a start screen with a world map, name entry and color picker, plus movement, shooting, a particle system, and a chat window you can scroll and drag.
- `amongst_server.bas`: a console server on TCP port **51512** (`maxUsers = 10`). It relays positions, chat, shots, names, colors and sizes between clients, and drops clients that stop pinging for 20 seconds (`timeout`).
- `amongst_web.bas`: browser version for QBJS (qbjs.org). It has free play plus online play through GXS, boxgaming's hosted WebSocket relay (`Import GXS From "https://gxapi.boxgaming.co/v0/gxs.bas"`), so it doesn't use `amongst_server.bas` and can't play with native clients. GXS only answers pages served from qbjs.org, boxgaming.github.io or `localhost:8080`. Message ids are `MSG_*` constants from 1001 up. Players are identified by GXS client id, and the host turns away clients with a different `gameVersion` or when the game is full.
- `uilib/ui.bi` + `uilib/ui.bm`: the game's UI pulled out as a standalone library (buttons with hover lift, swatches, image buttons with a badge, text input, CRT dialog, progress dialog, timed errors and warnings, scrollable chat log). Everything is `ui`-prefixed. Include `ui.bi` at the top and `ui.bm` at the very end, and call `uiInit` after `SCREEN`. `amongst.bas` doesn't use it; it still has its own copy of the UI code. It's native QB64 only: QBJS has no `$INCLUDE`. `uilib/ui_demo.bas` shows every widget on one screen.
- `amongst_updater.bas`: replaces the server executable with a downloaded `server_win.exe` / `server_mac` / `server_lnx` and restarts it. The server launches it when a client sends `>updateserver`.

## Build and run

QB64pe is at `~/git/QB64pe`. Compile from that directory:

```sh
./qb64pe -x ~/git/amongst/amongst.bas -o ~/git/amongst/amongst
./qb64pe -x ~/git/amongst/amongst_server.bas -o ~/git/amongst/amongst_server
./qb64pe -x ~/git/amongst/uilib/ui_demo.bas -o ~/git/amongst/uilib/ui_demo
```

In QB64, a comment that starts with `'$` is read as a metacommand, so the include lines are written `'$INCLUDE:'ui.bi'`. Don't start ordinary comments in the library with `'$`.

To test locally, start `./amongst_server` first, then one `./amongst` per player and pick **Free play** on the start screen. Free play connects to `localhost`. The server prints joins, names and quits with timestamps, which is the easiest way to confirm the clients connected.

## Network protocol

- Each message is `MKI$(id) + data + endSignal`, where `endSignal = CHR$(253)+CHR$(254)+CHR$(255)`.
- The `id_*` constants (18 message types) are **duplicated** at the top of `amongst.bas` and `amongst_server.bas`. Keep them in sync.
- `gameVersion` (currently 3) must match between client and server. Increase it whenever a change breaks compatibility with older clients.
- `sendData`, `getData` and `parse%%` are also duplicated in both files.

## Chat commands (client side)

`>big`, `>reset` (player size), `>quit`, `>updateserver` (asks the server to check for updates).

## Known stale parts

- The public servers in `readServerList` (`amongst.bas`) are hardcoded `DATA` lines from 2020 and are probably offline.
- Auto-update downloads from `www.qb64.org/amongst/`. qb64.org is no longer the QB64 home, so updating will fail.
