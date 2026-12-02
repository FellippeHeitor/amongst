'ui_demo.bas - everything the Amongst UI kit can do, on one screen
OPTION _EXPLICIT
'$INCLUDE:'ui.bi'

CONST winW = 800, winH = 600
CONST swatchSize = 35
CONST logX = 20, logY = 316, logW = 760, logH = 220

DIM SHARED swatch(1 TO 12) AS _UNSIGNED LONG, swatchName(1 TO 12) AS STRING
DIM messageIcon AS LONG
DIM i AS LONG, x AS INTEGER, y AS INTEGER, r AS INTEGER, g AS INTEGER, b AS INTEGER
DIM picked AS INTEGER, playerName$, chatMsg$, editing AS INTEGER
DIM logVisible AS _BYTE, modal AS INTEGER, modalStart AS SINGLE
DIM clicks AS LONG, leaver AS INTEGER, k$, t$
DIM iIcon AS LONG, iName AS LONG, iChat AS LONG, iTarget AS LONG
DIM float AS SINGLE, prevMB1 AS _BYTE

CONST editNone = 0, editName = 1, editChat = 2
CONST modalNone = 0, modalDialog = 1, modalProgress = 2

SCREEN _NEWIMAGE(winW, winH, 32)
DO UNTIL _SCREENEXISTS: _LIMIT 10: LOOP
_TITLE "Amongst UI kit demo"
_PRINTMODE _KEEPBACKGROUND
_CONTROLCHR OFF
RANDOMIZE TIMER
uiInit

swatchData:
DATA 195,17,16,Red,14,51,196,Blue,18,125,46,Green,236,84,187,Pink
DATA 239,125,17,Orange,248,245,91,Yellow,62,71,77,Black,216,225,241,White
DATA 107,48,187,Purple,112,73,28,Brown,93,250,220,Cyan,79,240,58,Lime
RESTORE swatchData
FOR i = 1 TO 12
    READ r, g, b, swatchName(i)
    swatch(i) = _RGB32(r, g, b)
NEXT

'the chat icon from the game, drawn in code
messageIcon = _NEWIMAGE(32, 32, 32)
_DEST messageIcon
LINE (0, 0)-(31, 31), _RGB32(0), BF
LINE (4, 4)-(27, 27), _RGB32(200), BF
FOR i = 8 TO 23 STEP 5
    LINE (5, i)-(25, i), _RGB32(0)
NEXT
_DEST 0

'---------------------------------------------------------------- layout
_FONT 16
uiReset

'title bar: a thin separator with a label sitting on top of it
i = uiAdd("titleseparator", 0, _FONTHEIGHT, winW, 2)
i = uiAddLabel("title", "AMONGST UI KIT", -1, 0)

'buttons
i = uiAddLabel("caption.buttons", "Buttons", 30, 40): ui(i).color = _RGBA32(0, 0, 0, 0): ui(i).fgColor = _RGB32(160)
y = 72
FOR i = 1 TO 7
    READ t$
    x = uiAddButton("btn." + LCASE$(t$), t$, 30, y)
    ui(x).w = 170
    ui(x).h = 28
    y = y + 34
NEXT
DATA Dialog,Progress,Error toast,Warning,Incoming msg,Toggle below,Target
iTarget = uiFind("btn.target")

'color picker: a dark frame with 12 swatches; the selected one shows "*"
i = uiAddLabel("caption.colors", "Color picker", 236, 40): ui(i).color = _RGBA32(0, 0, 0, 0): ui(i).fgColor = _RGB32(160)
i = uiAdd("colorframe", 236 - 4, 76 - 4, swatchSize * 3 + 8, swatchSize * 4 + 8)
ui(i).color = _RGB32(50)
FOR i = 1 TO 12
    x = uiAdd("color." + LCASE$(swatchName(i)), 236 + swatchSize * ((i - 1) MOD 3), 76 + swatchSize * ((i - 1) \ 3), swatchSize - 2, swatchSize - 2)
    ui(x).color = swatch(i)
    ui(x).fgColor = _RGB32(255)
    ui(x).value = i
    ui(x).state = -1
NEXT

'text field (an item whose caption is the text being typed)
i = uiAddLabel("caption.name", "Name (click to type)", 420, 40): ui(i).color = _RGBA32(0, 0, 0, 0): ui(i).fgColor = _RGB32(160)
iName = uiAdd("namefield", 420, 180, 250, 32)
ui(iName).state = -1

'image button with a notification badge
iIcon = uiAdd("messageicon", winW - 50, 10, _WIDTH(messageIcon), _HEIGHT(messageIcon))
ui(iIcon).handle = messageIcon
ui(iIcon).color = _RGB32(255)
ui(iIcon).state = -1

iChat = uiAdd("chatfield", logX, logY + logH + 8, logW, 28)
ui(iChat).color = _RGB32(40)
ui(iChat).fgColor = _RGB32(255)
ui(iChat).state = -1

picked = 1
playerName$ = "Player 1"
logVisible = -1
uiLogAdd "Bot", "Welcome! Wheel or drag to scroll this log.", swatch(11), 0
uiLogAdd "Bot", "Press Enter (or click the bar below) to chat.", swatch(11), 0

'---------------------------------------------------------------- main loop
DO
    CLS , _RGB32(30, 34, 40)

    uiCheck
    IF modal THEN uiFocus = 0: uiClicked = 0 'a dialog is up: no hover, no clicks
    'close an already-open dialog on release (before click handling, so the
    'click that opens it can't also close it, and closing can't click below)
    IF modal = modalDialog AND prevMB1 AND NOT uiMB1 THEN modal = modalNone

    IF uiClicked THEN
        clicks = clicks + 1
        SELECT CASE uiGroup(uiMouseDownOn)
            CASE "color"
                picked = ui(uiMouseDownOn).value
            CASE "namefield"
                editing = editName
            CASE "chatfield"
                editing = editChat
                logVisible = -1
            CASE "messageicon"
                logVisible = NOT logVisible
            CASE "btn"
                SELECT CASE ui(uiMouseDownOn).name
                    CASE "btn.dialog"
                        modal = modalDialog
                    CASE "btn.progress"
                        modal = modalProgress
                        modalStart = TIMER
                    CASE "btn.error toast"
                        uiSetError "Failed to connect to server.\nYou're in free play mode.", 3
                    CASE "btn.warning"
                        leaver = leaver + 1
                        uiAddWarning "Player" + STR$(leaver) + " left the game.", _RGB32(238, 50, 22)
                    CASE "btn.incoming msg"
                        i = INT(RND * 12) + 1
                        uiLogAdd swatchName(i), "Message #" + LTRIM$(STR$(clicks)) + " from " + swatchName(i) + ".", swatch(i), 0
                        IF NOT logVisible THEN ui(iIcon).badge = -1
                    CASE "btn.toggle below"
                        ui(iTarget).state = NOT ui(iTarget).state
                    CASE "btn.target"
                        uiAddWarning "Target clicked", _RGB32(79, 240, 58)
                END SELECT
        END SELECT
    ELSEIF uiMB1 AND NOT prevMB1 AND uiMouseDownOn = 0 AND modal = modalNone THEN
        'a press on empty space ends typing
        IF NOT (editing = editChat AND logVisible AND uiMouseX > logX AND uiMouseX < logX + logW AND uiMouseY > logY AND uiMouseY < logY + logH) THEN editing = editNone
    END IF
    prevMB1 = uiMB1

    'keyboard
    k$ = INKEY$
    IF modal = modalDialog AND LEN(k$) THEN
        modal = modalNone
    ELSEIF modal = modalNone THEN
        SELECT CASE editing
            CASE editName
                IF k$ = CHR$(13) THEN editing = editNone ELSE uiEditText playerName$, k$, 20
            CASE editChat
                IF k$ = CHR$(13) THEN
                    IF LEN(chatMsg$) THEN
                        uiLogAdd playerName$, chatMsg$, swatch(picked), -1
                        IF RND < .5 THEN uiLogAdd "Bot", "You said: " + chatMsg$, swatch(11), 0
                        chatMsg$ = ""
                    END IF
                ELSEIF k$ = CHR$(27) THEN
                    chatMsg$ = ""
                    editing = editNone
                ELSE
                    uiEditText chatMsg$, k$, 200
                END IF
            CASE ELSE
                IF k$ = CHR$(13) THEN editing = editChat: logVisible = -1
        END SELECT
    END IF

    '---- update captions from state before drawing
    FOR i = 1 TO UBOUND(ui)
        IF uiGroup(i) = "color" THEN
            IF ui(i).value = picked THEN ui(i).text = "*" ELSE ui(i).text = ""
        END IF
    NEXT
    IF ui(iTarget).state THEN
        ui(iTarget).text = "Target": ui(iTarget).color = _RGB32(200)
    ELSE
        ui(iTarget).text = "Disabled": ui(iTarget).color = _RGB32(90)
    END IF
    t$ = playerName$: IF editing = editName THEN t$ = t$ + uiCursorBlink$
    ui(iName).text = t$
    IF editing = editName THEN ui(iName).color = _RGB32(255) ELSE ui(iName).color = _RGB32(200)
    IF editing = editChat THEN
        ui(iChat).text = "> " + chatMsg$ + uiCursorBlink$
    ELSE
        ui(iChat).text = "Press Enter or click here to chat"
    END IF
    IF logVisible THEN ui(iIcon).badge = 0

    '---- draw
    uiDisplay

    'the picked color on a bobbing crewmate, like the game's start screen
    float = float + .05
    x = 545 + COS(float) * 1.5
    y = 120 + SIN(float) * 1.5
    uiCircleFill x, y + 6, 25, _RGB32(0, 50)
    uiCircleFill x, y, 25, _RGB32(0)
    uiCircleFill x, y, 20, swatch(picked)
    _FONT 8
    uiPrintOutline x - _PRINTWIDTH(playerName$) / 2, y - 35, playerName$, _RGB32(255), _RGB32(0)
    uiShowWarnings 420, 228
    _FONT 16

    IF logVisible THEN uiLogDraw logX, logY, logW, logH

    uiPrintOutline 10, winH - 20, "Clicks:" + STR$(clicks) + "   hover:" + STR$(uiFocus) + "   wheel: scroll the log", _RGB32(255), _RGB32(0)

    SELECT CASE modal
        CASE modalDialog
            uiDialog "This is uiDialog.\nUp to four lines, split with CHR$(10).\n\nClick or press any key to close."
        CASE modalProgress
            uiProgress "Downloading update...", uiElapsed(modalStart), 3
            IF uiElapsed(modalStart) > 3.3 THEN
                modal = modalNone
                uiAddWarning "Download complete.", _RGB32(79, 240, 58)
            END IF
    END SELECT
    uiShowError

    IF _EXIT THEN SYSTEM
    _DISPLAY
    _LIMIT 60
LOOP

'$INCLUDE:'ui.bm'
