'ui.bi - UI kit extracted from Amongst (2020)
'
'Include this file at the top of your program (after OPTION _EXPLICIT)
'and ui.bm at the very end, with the include metacommand:
'    '$INCLUDE:'ui.bi'   ...   '$INCLUDE:'ui.bm'
'Call uiInit once after SCREEN.
'
'Everything the library declares starts with "ui" to stay out of the
'way of the host program's names.

TYPE uiItem
    name AS STRING 'free-form id; "group.detail" works with uiGroup$
    value AS LONG 'payload for the host (e.g. which swatch this is)
    x AS INTEGER
    y AS INTEGER
    w AS INTEGER
    h AS INTEGER
    text AS STRING 'caption, centered
    color AS _UNSIGNED LONG 'surface
    fgColor AS _UNSIGNED LONG 'caption
    handle AS LONG 'optional image drawn at the top-left corner
    state AS _BYTE 'true = interactive (hover lift, shadow, clickable)
    badge AS _BYTE 'true = red notification dot at the top-left corner
END TYPE

TYPE uiLogEntry
    state AS _BYTE
    author AS STRING
    text AS STRING
    color AS _UNSIGNED LONG 'author name color
    mine AS _BYTE 'true = right-aligned
END TYPE

TYPE uiNote
    state AS _BYTE
    text AS STRING
    color AS _UNSIGNED LONG
    start AS SINGLE
    duration AS SINGLE
END TYPE

'widgets
REDIM SHARED ui(0) AS uiItem
DIM SHARED uiFocus AS INTEGER 'item under the mouse (0 = none)
DIM SHARED uiMouseDownOn AS INTEGER 'item the current/last press started on
DIM SHARED uiClicked AS _BYTE 'true for one frame after a click on uiMouseDownOn

'mouse state, refreshed by uiCheck
DIM SHARED uiMouseX AS INTEGER, uiMouseY AS INTEGER
DIM SHARED uiMB1 AS _BYTE, uiMB2 AS _BYTE
DIM SHARED uiMouseDown AS _BYTE, uiMouseDownX AS INTEGER, uiMouseDownY AS INTEGER
DIM SHARED uiWheel AS INTEGER 'wheel steps accumulated this frame

'dialogs
DIM SHARED uiDialogImage AS LONG, uiScanLinesImage AS LONG
DIM SHARED uiError AS uiNote

'timed warnings
DIM SHARED uiWarning(1 TO 30) AS uiNote

'scrolling log (chat)
REDIM SHARED uiLog(1 TO 100) AS uiLogEntry
DIM SHARED uiLogScroll AS INTEGER, uiLogImage AS LONG
