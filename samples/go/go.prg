/** @file go.prg
 * Go (weiqi, baduk) against the computer, in text mode: 9x9, 13x13 and 19x19
 * boards, Chinese rules (area scoring), komi 7.5, ko, positional superko.
 *
 * The engine (gocore.c) is a Monte Carlo tree search with RAVE: it plays
 * thousands of quick games to the end from the position and chooses the
 * move that wins most often. It thinks in steps of a tenth of a second
 * (HTEventLoop():schedule), so the window stays alive and shows its estimate.
 * Threads: the search runs on every processor (up to 8; hbgo's C threads,
 * the program itself needs no -mt): a tree a thread, their counts summed.
 * Pondering: while you think, the computer searches your position; your
 * move then takes it into that part of the tree (-noponder: it waits).
 *
 * Board:  as large as the screen lets it - up to 8 columns and 4 rows an
 *         intersection, the stones round shapes of half blocks (▀ ▄ ▌ ▐ █),
 *         the last move ○, the cursor cyan, a hint green. 19x19 asks for a
 *         45-row grid (gtwvt: a smaller font), the smaller boards for the
 *         program's own; a screen too small for 4 x 2 keeps a cell an
 *         intersection with ● stones.
 *
 * Start:  go [-white] [-9|-13|-19] [-easy|-hard] [-nonet] [-noponder]
 *            [-threads=n] [game.sgf]
 * Mouse:  click on an intersection plays there
 * Keys:   arrows move the cursor, Enter / Space play, P pass, U undo
 *         (your move and the computer's), H hint, R resign,
 *         F2 new game, F3 save SGF, F4 load SGF, Esc quit
 * Learning: after every finished game the computer counts its opening
 *         moves (and yours) as won or lost in go.book next to go.exe, and
 *         plays the next openings with that knowledge.
 *         Every game played (finished or left) is saved as SGF in the
 *         folder games next to go.exe, to learn from later (hbgo tools).
 * Network: on 9x9 a policy network (hbgo/nets/policy9.nn, through hbnn)
 *         tells the search which moves are worth a look: with it the
 *         engine wins about 4 of 5 games against itself without it.
 *         -nonet plays without it.
 * Game end: after two passes the dead stones are marked by the engine; a
 *         click on a group marks / unmarks it, Enter counts.
 *
 * The engine is the hbgo library (github.com/digikv/hbgo), the network
 * hbnn (github.com/digikv/hbnn), both cloned next to Harbour-CUI and built
 * there (hbmk2 hbgo.hbp, hbmk2 hbnn.hbp).
 *
 * Build:  hbmk2 go.hbp            (text mode)
 *         hbmk2 go.hbp ..\..\..\Harbour-GUI\hbimgui.hbc -gtnul -ogo_gui
 */

#include "hbtui.ch"
#include "inkey.ch"

#define LETTERS     "ABCDEFGHJKLMNOPQRST"    /* Go coordinates: no I (the board edge) */

STATIC s_hGame, s_nSize := 9, s_nHuman := 1, s_nLevel := 2, s_nKomi := 7.5
STATIC s_oMain, s_oBoard, s_oInfo, s_oStatus
STATIC s_lThinking := .F., s_nThinkEnd, s_aThink, s_lHint := .F.
STATIC s_aHint                                   /* { x, y } shown on the board */
STATIC s_lScoring := .F., s_cDead, s_aOwner
STATIC s_lOver := .F., s_cResult := ""
STATIC s_cFile := ""
STATIC s_lSaved := .T.                           /* the game is in games\ (or not worth it) */
STATIC s_lNet := .F.                             /* the policy network is loaded */
STATIC s_lPonder := .T., s_lPondering := .F., s_nPonderEnd
STATIC s_aScreen                                 /* the program's own grid { rows, cols } */

PROCEDURE Main( ... )

    LOCAL app, oMenuBar, oMenu, oAct, nRows, nCols, cArg, cSgf := "", lNet := .T.
    LOCAL nThreads := Min( hb_defaultValue( GO_SETUP( "cpus" ), 1 ), 8 )   /* NIL: an older hbgo */

    /* go [-white] [-9|-13|-19] [-easy|-hard] [game.sgf] */
    FOR EACH cArg IN hb_AParams()
        DO CASE
        CASE Lower( cArg ) == "-white"
            s_nHuman := 2
        CASE cArg == "-9" .OR. cArg == "-13" .OR. cArg == "-19"
            s_nSize := Val( SubStr( cArg, 2 ) )
        CASE Lower( cArg ) == "-easy"
            s_nLevel := 1
        CASE Lower( cArg ) == "-hard"
            s_nLevel := 3
        CASE Lower( cArg ) == "-nonet"
            lNet := .F.
        CASE Lower( cArg ) == "-noponder"
            s_lPonder := .F.
        CASE Lower( Left( cArg, 9 ) ) == "-threads="
            nThreads := Max( 1, Val( SubStr( cArg, 10 ) ) )
        OTHERWISE
            cSgf := cArg
        ENDCASE
    NEXT

    app := HTApplication():new()
    s_aScreen := { app:rows(), app:cols() }
    ht_cuiSetupDisplay( app:rows(), app:cols() )
    nRows := ht_ScreenMaxRow() + 1
    nCols := ht_ScreenMaxCol() + 1
    GO_SEED( hb_MilliSeconds() )
    GO_SETUP( "threads", nThreads )

    s_oMain := HTMainWindow():new()
    s_oMain:setWindowTitle( "Go" )

    oMenuBar := HTMenuBar():new( s_oMain )
    oMenu := oMenuBar:addMenu( "&Game" )
    oAct := oMenu:addAction( "&New game      F2" )
    oAct:onTriggered := {|| NewGameDialog() }
    oAct := oMenu:addAction( "&Pass           P" )
    oAct:onTriggered := {|| HumanMove( 0, 0 ) }
    oAct := oMenu:addAction( "&Undo           U" )
    oAct:onTriggered := {|| Undo() }
    oAct := oMenu:addAction( "&Hint           H" )
    oAct:onTriggered := {|| Hint() }
    oAct := oMenu:addAction( "&Resign         R" )
    oAct:onTriggered := {|| Resign() }
    oMenu:addSeparator()
    oAct := oMenu:addAction( "&Save SGF      F3" )
    oAct:onTriggered := {|| SaveSgf() }
    oAct := oMenu:addAction( "&Load SGF      F4" )
    oAct:onTriggered := {|| LoadSgf() }
    oMenu:addSeparator()
    oAct := oMenu:addAction( "&Quit         Esc" )
    oAct:onTriggered := {|| Quit() }
    oMenu := oMenuBar:addMenu( "&Help" )
    oAct := oMenu:addAction( "&Rules and keys" )
    oAct:onTriggered := {|| HelpRules() }

    s_oBoard := HTGoBoard():new( s_oMain )
    s_oBoard:move( 1, 1 )

    s_oInfo := HTGoInfo():new( s_oMain )

    s_oStatus := HTStatusBar():new( s_oMain )
    s_oStatus:move( 0, nRows - 3 )
    s_oStatus:resize( nCols, 1 )
    s_oStatus:addSection( "" )
    s_oStatus:addSection( "Click / Enter play  P pass  U undo  H hint  R resign  F2 new  F3/F4 SGF  Esc quit" )

    s_oMain:onKey( K_F2, {|| NewGameDialog() } )
    s_oMain:onKey( K_F3, {|| SaveSgf() } )
    s_oMain:onKey( K_F4, {|| LoadSgf() } )
    s_oMain:onKey( K_ESC, {|| Quit() } )

    /* what the computer learned from earlier games */
    GO_BOOKLOAD( BookFile() )
    IF lNet
        LoadNet()
    ENDIF
    NewGame()
    IF ! Empty( cSgf )
        LoadSgf( cSgf )
    ENDIF
    s_oMain:show()
    s_oBoard:setFocus()
    app:exec()

RETURN

/*----------------------------------------------------------- the game */

STATIC PROCEDURE NewGame()

    RecordGame()
    s_hGame := GO_NEW( s_nSize, s_nKomi )
    s_lSaved := .F.
    s_lThinking := .F.
    s_lScoring := .F.
    s_lOver := .F.
    s_cResult := ""
    s_aHint := NIL
    s_aThink := NIL
    Layout()
    s_oBoard:FcurX := Int( ( s_nSize + 1 ) / 2 )
    s_oBoard:FcurY := Int( ( s_nSize + 1 ) / 2 )
    Refresh()
    ComputerTurn()
    StartPonder()

RETURN

STATIC PROCEDURE NewGameDialog()

    LOCAL n

    IF ( n := HTMessageBox():choose( "New game", "Board size", { "&9 x 9", "1&3 x 13", "&19 x 19" }, HT_MSG_QUESTION, ;
                                     AScan( { 9, 13, 19 }, s_nSize ) ) ) < 1
        RETURN
    ENDIF
    s_nSize := { 9, 13, 19 }[ n ]
    IF ( n := HTMessageBox():choose( "New game", "You play", { "&Black (first)", "&White" }, HT_MSG_QUESTION, s_nHuman ) ) < 1
        RETURN
    ENDIF
    s_nHuman := n
    IF ( n := HTMessageBox():choose( "New game", "Computer: time a move", ;
                                     { "&Easy 1 s", "&Normal 3 s", "&Hard 10 s" }, HT_MSG_QUESTION, s_nLevel ) ) < 1
        RETURN
    ENDIF
    s_nLevel := n
    NewGame()

RETURN

/* 19x19 needs 45 rows for 4 columns and 2 rows an intersection: a finer grid
   for it (gtwvt takes a smaller font, gtxwc a larger window), the program's
   own grid for the smaller boards (their board grows with the larger font) */
STATIC FUNCTION FitScreen()

    LOCAL nRows := s_aScreen[ 1 ], nCols := s_aScreen[ 2 ], cOld := hb_ntos( ht_ScreenMaxRow() ) + "x" + hb_ntos( ht_ScreenMaxCol() )

    IF s_nSize >= 19 .AND. nRows < 45
        nCols := Int( nCols * 45 / nRows )
        nRows := 45
    ENDIF
    HTApplication():setDisplaySize( nRows, nCols )
    ht_cuiSetupDisplay( nRows, nCols )

RETURN ! cOld == hb_ntos( ht_ScreenMaxRow() ) + "x" + hb_ntos( ht_ScreenMaxCol() )

/* the screen, the board and the panel beside it for s_nSize; all painted again
   when the grid or the board changed (a smaller board leaves the old one) */
STATIC PROCEDURE Layout()

    LOCAL lScreen := FitScreen(), nW := s_oBoard:width, nH := s_oBoard:height

    IF lScreen
        s_oMain:screenResized()
        /* the status bar on the last row again (screenResized() moves it only on a shown window) */
        s_oStatus:setGeometry( 0, ht_ScreenMaxRow() - 2, ht_ScreenMaxCol() + 1, 1 )
    ENDIF
    s_oBoard:fitSize()
    s_oInfo:move( s_oBoard:x + s_oBoard:width + 3, 2 )
    s_oInfo:resize( Max( 30, ht_ScreenMaxCol() - s_oInfo:x - 1 ), 20 )
    IF s_oMain:isVisible .AND. ( lScreen .OR. nW != s_oBoard:width .OR. nH != s_oBoard:height )
        HTApplication():repaintAll()
    ENDIF

RETURN

STATIC FUNCTION ThinkMillis()
RETURN { 1000, 3000, 10000 }[ s_nLevel ]

STATIC FUNCTION ToMove()
RETURN GO_INFO( s_hGame )[ 3 ]

STATIC PROCEDURE HumanMove( x, y )

    IF s_lThinking .OR. s_lOver .OR. s_lScoring .OR. ToMove() != s_nHuman
        RETURN
    ENDIF
    IF ! GO_PLAY( s_hGame, x, y )
        HTToast():show( "Not a legal move (occupied, suicide or ko)", 1500, HT_CLR_TOAST_WARNING )
        RETURN
    ENDIF
    s_aHint := NIL
    s_lSaved := .F.
    AfterMove()

RETURN

/* the game goes on: two passes end it, else the computer may be next */
STATIC PROCEDURE AfterMove()

    Refresh()
    IF GO_INFO( s_hGame )[ 9 ] >= 2
        StartScoring()
    ELSE
        ComputerTurn()
        StartPonder()
    ENDIF

RETURN

STATIC PROCEDURE ComputerTurn()

    IF s_lOver .OR. s_lScoring .OR. ToMove() == s_nHuman
        RETURN
    ENDIF
    s_lThinking := .T.
    s_lHint := .F.
    s_nThinkEnd := hb_MilliSeconds() + ThinkMillis()
    s_aThink := NIL
    Refresh()
    HTEventLoop():schedule( {|| ThinkStep() }, 30 )

RETURN

/* a tenth of a second of search, then the window again */
STATIC PROCEDURE ThinkStep()

    LOCAL a, nOppPass

    IF ! s_lThinking
        RETURN
    ENDIF
    /* .F.: the tree goes on - it followed the moves played, so what was
       found while pondering counts */
    s_aThink := GO_THINK( s_hGame, 120, .F. )
    IF hb_MilliSeconds() < s_nThinkEnd
        Refresh()
        HTEventLoop():schedule( {|| ThinkStep() }, 1 )
        RETURN
    ENDIF
    s_lThinking := .F.
    a := s_aThink
    IF s_lHint
        s_aHint := { a[ 2 ], a[ 3 ] }
        s_lHint := .F.
        Refresh()
        StartPonder()
        RETURN
    ENDIF
    /* hopeless: resign (not in the first moves) */
    IF a[ 4 ] < 0.06 .AND. GO_INFO( s_hGame )[ 4 ] > s_nSize * 2
        s_lOver := .T.
        s_cResult := IIF( s_nHuman == 1, "B", "W" ) + "+Resign"
        LearnGame()
        Refresh()
        HTMessageBox():information( "Go", "The computer resigns. You win!" )
        RETURN
    ENDIF
    /* the opponent passed and the computer is ahead: pass too */
    nOppPass := GO_INFO( s_hGame )[ 9 ]
    IF nOppPass >= 1 .AND. ScoreFor( ToMove() ) > 0
        GO_PLAY( s_hGame, 0, 0 )
    ELSEIF ! GO_PLAY( s_hGame, a[ 2 ], a[ 3 ] )
        GO_PLAY( s_hGame, 0, 0 )
    ENDIF
    AfterMove()

RETURN

/* pondering: while it is your turn the search goes on in your position, in
   short steps (keys and the mouse stay quick), for a minute at most */
STATIC PROCEDURE StartPonder()

    IF s_lPonder .AND. ! s_lPondering .AND. ! s_lThinking .AND. ! s_lOver .AND. ! s_lScoring .AND. ;
       ToMove() == s_nHuman
        s_lPondering := .T.
        s_nPonderEnd := hb_MilliSeconds() + 60000
        HTEventLoop():schedule( {|| PonderStep() }, 200 )
    ENDIF

RETURN

STATIC PROCEDURE PonderStep()

    IF ! s_lPondering
        RETURN
    ENDIF
    IF s_lThinking .OR. s_lOver .OR. s_lScoring .OR. ToMove() != s_nHuman .OR. hb_MilliSeconds() > s_nPonderEnd
        s_lPondering := .F.
        RETURN
    ENDIF
    GO_THINK( s_hGame, 60, .F. )
    HTEventLoop():schedule( {|| PonderStep() }, 1 )

RETURN

/* the estimated area score from nColor's side, dead stones removed */
STATIC FUNCTION ScoreFor( nColor )

    LOCAL n := GO_SCORE( s_hGame, GO_DEADSTONES( s_hGame, 400 ) )

RETURN IIF( nColor == 1, n, -n )


STATIC PROCEDURE Undo()

    IF s_lThinking .OR. GO_INFO( s_hGame )[ 4 ] == 0
        RETURN
    ENDIF
    s_lScoring := .F.
    s_lOver := .F.
    s_aHint := NIL
    GO_UNDO( s_hGame )
    /* back to the human's turn */
    IF ToMove() != s_nHuman .AND. GO_INFO( s_hGame )[ 4 ] > 0
        GO_UNDO( s_hGame )
    ENDIF
    Refresh()
    ComputerTurn()
    StartPonder()

RETURN

STATIC PROCEDURE Hint()

    IF s_lThinking .OR. s_lOver .OR. s_lScoring .OR. ToMove() != s_nHuman
        RETURN
    ENDIF
    s_lThinking := .T.
    s_lHint := .T.
    s_nThinkEnd := hb_MilliSeconds() + 2000
    s_aThink := NIL
    Refresh()
    HTEventLoop():schedule( {|| ThinkStep() }, 30 )

RETURN

STATIC PROCEDURE Resign()

    IF s_lOver .OR. s_lThinking
        RETURN
    ENDIF
    IF HTMessageBox():question( "Go", "Resign this game?" )
        s_lOver := .T.
        s_lScoring := .F.
        s_cResult := IIF( s_nHuman == 1, "W", "B" ) + "+Resign"
        LearnGame()
        Refresh()
    ENDIF

RETURN

/*----------------------------------------------------------- scoring */

STATIC PROCEDURE StartScoring()

    s_lScoring := .T.
    s_aOwner := GO_OWNER( s_hGame, 1000 )
    s_cDead := GO_DEADSTONES( s_hGame, 1000 )
    Refresh()
    HTToast():show( "Game over. Click a group to mark it dead / alive, Enter to count", 4000, HT_CLR_TOAST_INFO )

RETURN

/* a click on a stone: its whole group (same color, connected) dead / alive */
STATIC PROCEDURE ToggleDead( x, y )

    LOCAL cBoard := GO_BOARD( s_hGame ), n := s_nSize, cColor, aStack, i, p, q, d, cMark, lSeen := {=>}

    p := ( y - 1 ) * n + x
    cColor := SubStr( cBoard, p, 1 )
    IF cColor == "."
        RETURN
    ENDIF
    cMark := IIF( SubStr( s_cDead, p, 1 ) == "x", ".", "x" )
    aStack := { p }
    lSeen[ p ] := .T.
    DO WHILE Len( aStack ) > 0
        p := ATail( aStack )
        ASize( aStack, Len( aStack ) - 1 )
        s_cDead := Stuff( s_cDead, p, 1, cMark )
        FOR EACH d IN { -n, n, -1, 1 }
            q := p + d
            IF q < 1 .OR. q > n * n .OR. ( Abs( d ) == 1 .AND. Int( ( q - 1 ) / n ) != Int( ( p - 1 ) / n ) )
                LOOP
            ENDIF
            /* the group through empty points too: stones of one color in
               one area die together */
            IF ! hb_HHasKey( lSeen, q ) .AND. ( SubStr( cBoard, q, 1 ) == cColor .OR. ;
               ( SubStr( cBoard, q, 1 ) == "." .AND. NearColor( cBoard, q, cColor ) ) )
                lSeen[ q ] := .T.
                AAdd( aStack, q )
            ENDIF
        NEXT
    ENDDO
    /* only stones are marked */
    FOR i := 1 TO n * n
        IF SubStr( cBoard, i, 1 ) == "."
            s_cDead := Stuff( s_cDead, i, 1, "." )
        ENDIF
    NEXT
    Refresh()

RETURN

/* an empty point next to a stone of cColor and to none of the other color */
STATIC FUNCTION NearColor( cBoard, p, cColor )

    LOCAL n := s_nSize, d, q, c, lOwn := .F.

    FOR EACH d IN { -n, n, -1, 1 }
        q := p + d
        IF q < 1 .OR. q > n * n .OR. ( Abs( d ) == 1 .AND. Int( ( q - 1 ) / n ) != Int( ( p - 1 ) / n ) )
            LOOP
        ENDIF
        c := SubStr( cBoard, q, 1 )
        IF c == cColor
            lOwn := .T.
        ELSEIF c != "."
            RETURN .F.
        ENDIF
    NEXT

RETURN lOwn

STATIC PROCEDURE FinishScoring()

    LOCAL n := GO_SCORE( s_hGame, s_cDead ), cWho

    s_lScoring := .F.
    s_lOver := .T.
    s_cResult := GO_RESULT( s_hGame, s_cDead )
    LearnGame()
    Refresh()
    cWho := IIF( ( n > 0 ) == ( s_nHuman == 1 ), "You win", "The computer wins" )
    HTMessageBox():information( "Go", cWho + ": " + s_cResult + hb_eol() + ;
                                "(area: stones + territory, komi " + hb_ntos( s_nKomi ) + ")" )

RETURN

/* the computer learns from the finished game: the opening moves of the
   winner count as good, those of the loser as bad (hbgo book) */
STATIC PROCEDURE LearnGame()

    IF GO_INFO( s_hGame )[ 4 ] >= 4 .AND. Len( s_cResult ) > 2
        GO_BOOKADD( s_hGame, IIF( Left( s_cResult, 1 ) == "B", 1, 2 ) )
        GO_BOOKSAVE( BookFile() )
    ENDIF
    RecordGame()

RETURN

/* every game with a few moves goes to games\ next to go.exe (an SGF file
   named by the date and time), finished with its result or left */
STATIC PROCEDURE RecordGame()

    LOCAL hProps

    IF s_lSaved .OR. s_hGame == NIL .OR. GO_INFO( s_hGame )[ 4 ] < 4
        RETURN
    ENDIF
    hProps := { "RU" => "Chinese", "PC" => "Harbour-CUI go", ;
                "PB" => IIF( s_nHuman == 1, "Human", "hbgo " + LevelName() ), ;
                "PW" => IIF( s_nHuman == 2, "Human", "hbgo " + LevelName() ) }
    IF ! Empty( s_cResult )
        hProps[ "RE" ] := s_cResult
    ENDIF
    s_lSaved := ! Empty( GO_GAMESAVE( s_hGame, hb_DirBase() + "games", hProps ) )

RETURN

STATIC FUNCTION LevelName()
RETURN { "easy", "normal", "hard" }[ s_nLevel ] + IIF( s_lNet .AND. s_nSize == 9, " net", "" )

/* the policy network: next to go.exe, or in hbgo cloned next to Harbour-CUI */
STATIC PROCEDURE LoadNet()

    LOCAL cFile, hNet

    FOR EACH cFile IN { hb_DirBase() + "policy9.nn", ;
                        hb_DirBase() + ".." + hb_ps() + ".." + hb_ps() + ".." + hb_ps() + "hbgo" + hb_ps() + "nets" + hb_ps() + "policy9.nn" }
        IF hb_FileExists( cFile ) .AND. ( hNet := NN_LOAD( cFile ) ) != NIL
            s_lNet := GO_SETPOLICY( NN_PREDICTOR( hNet ) )
            EXIT
        ENDIF
    NEXT

RETURN

STATIC FUNCTION BookFile()
RETURN hb_DirBase() + "go.book"

/*----------------------------------------------------------- SGF */

STATIC PROCEDURE SaveSgf()

    LOCAL cFile := IIF( Empty( s_cFile ), "game" + DToS( Date() ) + ".sgf", s_cFile )
    LOCAL hProps := { "RU" => "Chinese", "DT" => hb_DToC( Date(), "yyyy-mm-dd" ), ;
                      "PB" => IIF( s_nHuman == 1, "Human", "Computer" ), ;
                      "PW" => IIF( s_nHuman == 2, "Human", "Computer" ) }

    IF ! Empty( s_cResult )
        hProps[ "RE" ] := s_cResult
    ENDIF
    IF GO_SGFSAVE( s_hGame, cFile, hProps )
        s_cFile := cFile
        HTToast():show( "Saved " + cFile, 2000, HT_CLR_TOAST_SUCCESS )
    ELSE
        HTMessageBox():error( "Go", "Cannot write " + cFile )
    ENDIF

RETURN

STATIC PROCEDURE LoadSgf( cFile )

    LOCAL a, h, aInfo

    IF Empty( cFile )
        cFile := IIF( Empty( s_cFile ), "game.sgf", s_cFile )
        a := { { "File:", PadR( cFile, 120 ), "@S40" } }
        IF ! AskText( "Load SGF", a )
            RETURN
        ENDIF
        cFile := AllTrim( a[ 1 ][ 2 ] )
    ENDIF
    IF ( h := GO_SGFLOAD( cFile ) ) == NIL
        HTMessageBox():error( "Go", "Cannot read the game: " + cFile )
        RETURN
    ENDIF
    aInfo := GO_INFO( h )
    RecordGame()
    s_hGame := h
    s_lSaved := .T.         /* saved again only when you play on */
    s_nSize := aInfo[ 1 ]
    s_nKomi := aInfo[ 2 ]
    s_cFile := cFile
    s_lThinking := s_lScoring := s_lOver := .F.
    s_cResult := ""
    s_aHint := NIL
    Layout()
    /* you play the side to move */
    s_nHuman := ToMove()
    Refresh()
    StartPonder()

RETURN

/* a small dialog with text fields: { { cLabel, cValue, cPicture }, ... } */
STATIC FUNCTION AskText( cTitle, aAsk )

    LOCAL dlg, oGet, i

    dlg := HTDialog():new( NIL, cTitle )
    dlg:resize( 60, Len( aAsk ) * 2 + 5 )
    FOR i := 1 TO Len( aAsk )
        oGet := HTGet():new( dlg )
        oGet:setup( GetBlock( aAsk[ i ] ), aAsk[ i ][ 1 ], aAsk[ i ][ 3 ], NIL, NIL, "", NIL, .F., .F., 54 )
        oGet:labelWidth := 8
        oGet:move( 2, i * 2 - 1 )
    NEXT
    dlg:addButtonBar( "OK", "Cancel" )

RETURN dlg:exec() == HT_DIALOG_ACCEPTED

STATIC FUNCTION GetBlock( aRow )
RETURN {| x | IIF( x == NIL, aRow[ 2 ], aRow[ 2 ] := x ) }

STATIC PROCEDURE HelpRules()

    HTMessageBox():information( "Go", ;
        "Black and White place stones in turn on the intersections." + hb_eol() + ;
        "A group without free neighbours (liberties) is captured." + hb_eol() + ;
        "Ko: a single stone may not be taken back at once." + hb_eol() + ;
        "The game ends after two passes. Your area (stones and" + hb_eol() + ;
        "surrounded points) counts; White gets komi " + hb_ntos( s_nKomi ) + "." + hb_eol() + hb_eol() + ;
        "Click or Enter: play   P: pass   U: undo   H: hint" + hb_eol() + ;
        "R: resign   F2: new game   F3 / F4: save / load SGF" )

RETURN

STATIC PROCEDURE Quit()

    s_lThinking := .F.
    RecordGame()
    HTApplication():quit()

RETURN

STATIC PROCEDURE Refresh()

    s_oMain:repaintChild( s_oBoard )
    s_oMain:repaintChild( s_oInfo )
    s_oStatus:setSection( 1, IIF( s_lThinking, IIF( s_lHint, "Hint ...", "Thinking ..." ), ;
                              IIF( s_lScoring, "Counting", IIF( s_lOver, s_cResult, "Your move" ) ) ) )

RETURN

STATIC FUNCTION MoveName( x, y )
RETURN GO_POINTNAME( s_nSize, x, y )

/*----------------------------------------------------------- the board */

CLASS HTGoBoard FROM HTWidget

PUBLIC:

    DATA FcurX INIT 5
    DATA FcurY INIT 5
    DATA Fk INIT 1                  /* scale: an intersection every 2k columns and k rows */
    DATA Fmx INIT 0                 /* wood left / right of the outer lines (columns) */
    DATA Fmy INIT 0                 /* wood above / below them (rows) */

    CONSTRUCTOR new( parent )

    METHOD paintEvent( event )
    METHOD paintSmall()
    METHOD paintLarge()
    METHOD keyEvent( keyEvent )
    METHOD mouseEvent( eventMouse )
    METHOD fitSize()
    METHOD pointAt( nRow, nCol, nX, nY )
    METHOD lineCol( x ) INLINE 3 + ::Fmx + ( x - 1 ) * 2 * ::Fk
    METHOD lineRow( y ) INLINE 1 + ::Fmy + ( y - 1 ) * ::Fk

ENDCLASS

METHOD new( parent ) CLASS HTGoBoard

    ::super:new( parent )
    ::setFocusPolicy( HT_FOCUS_STRONG )
    ::FisVisible := .T.

RETURN self

/* as large as the screen lets it (the panel beside it keeps 30 columns):
   2k columns and k rows an intersection, coordinates around */
METHOD PROCEDURE fitSize() CLASS HTGoBoard

    LOCAL n := s_nSize, k, nMaxH := ht_ScreenMaxRow() - 3, nMaxW := ht_ScreenMaxCol() - 34

    FOR k := 4 TO 1 STEP -1
        ::Fk := k
        ::Fmx := IIF( k == 1, 0, k )
        ::Fmy := IIF( k == 1, 0, Max( 1, Int( k / 2 ) ) )
        IF k == 1
            ::Fwidth := n * 2 + 5
            ::Fheight := n + 2
        ELSE
            ::Fwidth := ::lineCol( n ) + ::Fmx + 5
            ::Fheight := ::lineRow( n ) + ::Fmy + 2
        ENDIF
        IF ::Fwidth <= nMaxW .AND. ::Fheight <= nMaxH
            EXIT
        ENDIF
    NEXT
    ::FcurX := Min( ::FcurX, s_nSize )
    ::FcurY := Min( ::FcurY, s_nSize )

RETURN

STATIC FUNCTION IsStar( x, y )

    LOCAL n := s_nSize, e := IIF( n < 13, 3, 4 ), a := { e, n + 1 - e }

    IF n % 2 == 1 .AND. x == ( n + 1 ) / 2 .AND. y == ( n + 1 ) / 2
        RETURN .T.
    ENDIF
    IF n >= 19
        AAdd( a, ( n + 1 ) / 2 )
    ENDIF

RETURN AScan( a, x ) > 0 .AND. AScan( a, y ) > 0

METHOD PROCEDURE paintEvent( event ) CLASS HTGoBoard

    HB_SYMBOL_UNUSED( event )
    IF ::Fk == 1
        ::paintSmall()
    ELSE
        ::paintLarge()
    ENDIF

RETURN

/* the smallest board (19x19 on a small screen): a cell an intersection, the stones as ● */
METHOD PROCEDURE paintSmall() CLASS HTGoBoard

    LOCAL n := s_nSize, cBoard := GO_BOARD( s_hGame ), aInfo := GO_INFO( s_hGame )
    LOCAL x, y, c, cLine, cColor, cWood := "N/GR", cBg, nOwn, cDead
    LOCAL cH := ht_glyph( 0x2500, "-" ), cStone := ht_glyph( 0x25CF, "O" ), cDot := ht_glyph( 0x00B7, "." )
    LOCAL lLast, cFill

    /* the coordinates */
    cLine := "   "
    FOR x := 1 TO n
        cLine += SubStr( LETTERS, x, 1 ) + " "
    NEXT
    DispOutAt( 0, 0, PadR( cLine, ::Fwidth ), "W/N" )
    DispOutAt( n + 1, 0, PadR( cLine, ::Fwidth ), "W/N" )

    FOR y := 1 TO n
        DispOutAt( y, 0, PadL( hb_ntos( n + 1 - y ), 2 ) + " ", "W/N" )
        DispOutAt( y, 3 + n * 2, " " + hb_ntos( n + 1 - y ) + "  ", "W/N" )
        FOR x := 1 TO n
            c := SubStr( cBoard, ( y - 1 ) * n + x, 1 )
            lLast := aInfo[ 7 ] == x .AND. aInfo[ 8 ] == y
            cBg := IIF( lLast, "/R", "/GR" )
            IF ::hasFocus() .AND. x == ::FcurX .AND. y == ::FcurY .AND. ! s_lOver
                cBg := "/B"
            ELSEIF s_aHint != NIL .AND. s_aHint[ 1 ] == x .AND. s_aHint[ 2 ] == y
                cBg := "/G"
            ENDIF
            IF c == "X" .OR. c == "O"
                cDead := IIF( s_lScoring .OR. s_lOver, SubStr( hb_defaultValue( s_cDead, "" ), ( y - 1 ) * n + x, 1 ), "" )
                IF cDead == "x"
                    /* a dead stone: drawn faint */
                    cColor := IIF( c == "X", "N+", "W" ) + cBg
                ELSE
                    cColor := IIF( c == "X", "N", "W+" ) + cBg
                ENDIF
                DispOutAt( y, 3 + ( x - 1 ) * 2, cStone, cColor )
            ELSE
                IF ( s_lScoring .OR. s_lOver ) .AND. s_aOwner != NIL .AND. ! Empty( s_cDead )
                    nOwn := s_aOwner[ ( y - 1 ) * n + x ]
                ELSE
                    nOwn := 0
                ENDIF
                IF Abs( nOwn ) > 0.5
                    /* territory */
                    DispOutAt( y, 3 + ( x - 1 ) * 2, cDot, IIF( nOwn > 0, "N", "W+" ) + cBg )
                ELSE
                    DispOutAt( y, 3 + ( x - 1 ) * 2, GridChar( x, y ), "N" + cBg )
                ENDIF
            ENDIF
            cFill := IIF( x < n, cH, " " )
            DispOutAt( y, 4 + ( x - 1 ) * 2, cFill, cWood )
        NEXT
    NEXT

RETURN

/* a larger board: stones are round shapes of block characters. Every cell is
   cut in four quarters (a quarter is about square: a cell is twice as high as
   wide); a quarter belongs to the stone whose circle holds its centre, and the
   cell shows the split - █ ▀ ▄ ▌ ▐ - closest to its quarters. Touching stones
   share the cells between them (▀ of the upper one on the lower one's color) */
METHOD PROCEDURE paintLarge() CLASS HTGoBoard

    LOCAL n := s_nSize, k := ::Fk, cBoard := GO_BOARD( s_hGame ), aInfo := GO_INFO( s_hGame )
    LOCAL cDead := IIF( s_lScoring .OR. s_lOver, hb_defaultValue( s_cDead, "" ), "" )
    LOCAL aStone := Array( n * n ), nR2 := { 1, 2.0, 2.5, 3.3 }[ k ] ^ 2   /* stone radius in columns: a gap between stones from k = 3 */
    LOCAL nC0 := ::lineCol( 1 ), nR0 := ::lineRow( 1 ), nC9 := ::lineCol( n ), nR9 := ::lineRow( n )
    LOCAL nBottom := nR9 + ::Fmy, nRight := nC9 + ::Fmx
    LOCAL lCursor := ::hasFocus() .AND. ! s_lOver, nCurRow := ::lineRow( ::FcurY ), nCurCol := ::lineCol( ::FcurX )
    LOCAL x, y, p, nRow, nCol, a, cChar, cColor, cRun, cRunColor, nRunCol, nOwn, c, lPoint, cLine

    /* the stones: 1 black, 2 white, 3 / 4 the same marked dead */
    FOR p := 1 TO n * n
        c := SubStr( cBoard, p, 1 )
        aStone[ p ] := IIF( c == "X", 1, IIF( c == "O", 2, 0 ) )
        IF aStone[ p ] > 0 .AND. SubStr( cDead, p, 1 ) == "x"
            aStone[ p ] += 2
        ENDIF
    NEXT

    /* the coordinates above and below */
    cLine := Space( ::Fwidth )
    FOR x := 1 TO n
        cLine := Stuff( cLine, ::lineCol( x ) + 1, 1, SubStr( LETTERS, x, 1 ) )
    NEXT
    DispOutAt( 0, 0, cLine, "W+/N" )
    DispOutAt( nBottom + 1, 0, cLine, "W+/N" )

    FOR nRow := 1 TO nBottom
        y := IIF( nRow >= nR0 .AND. nRow <= nR9 .AND. ( nRow - nR0 ) % k == 0, Int( ( nRow - nR0 ) / k ) + 1, 0 )
        DispOutAt( nRow, 0, IIF( y > 0, PadL( hb_ntos( n + 1 - y ), 2 ) + " ", "   " ), "W+/N" )
        DispOutAt( nRow, nRight + 1, PadR( IIF( y > 0, " " + hb_ntos( n + 1 - y ), "" ), ::Fwidth - nRight - 1 ), "W+/N" )
        cRun := ""
        cRunColor := ""
        nRunCol := 3
        FOR nCol := 3 TO nRight
            a := GoCell( aStone, n, k, nR2, nCol - nC0, nRow - nR0 )
            IF a[ 2 ] == 0 .AND. a[ 3 ] == 0
                cChar := GoLineChar( nRow, nCol, nR0, nR9, nC0, nC9, k )
                cColor := "N/GR"
            ELSE
                cChar := a[ 1 ]
                cColor := GoColor( a[ 2 ] ) + "/" + IIF( a[ 3 ] == 0, "GR", GoBack( a[ 3 ] ) )
            ENDIF
            /* the intersection itself and its markers */
            lPoint := y > 0 .AND. nCol >= nC0 .AND. nCol <= nC9 .AND. ( nCol - nC0 ) % ( 2 * k ) == 0
            x := IIF( lPoint, Int( ( nCol - nC0 ) / ( 2 * k ) ) + 1, 0 )
            p := IIF( lPoint, ( y - 1 ) * n + x, 0 )
            IF lPoint .AND. aStone[ p ] > 0
                c := GoBack( aStone[ p ] )
                DO CASE
                /* markers in the other stone color: the theme's palette may
                   turn the bright colors into grays */
                CASE lCursor .AND. nRow == nCurRow .AND. nCol == nCurCol
                    cChar := " "
                    cColor := "N/BG"
                CASE aStone[ p ] > 2
                    cChar := ht_glyph( 0x00D7, "x" )
                    cColor := IIF( aStone[ p ] == 3, "W+", "N" ) + "/" + c
                CASE aInfo[ 7 ] == x .AND. aInfo[ 8 ] == y
                    cChar := ht_glyph( 0x25CB, "o" )
                    cColor := IIF( aStone[ p ] == 1, "W+", "N" ) + "/" + c
                ENDCASE
            ELSEIF y > 0 .AND. Abs( nCol - nCurCol ) <= 1 .AND. nRow == nCurRow .AND. lCursor .AND. ;
                   aStone[ ( y - 1 ) * n + ::FcurX ] == 0
                cColor := "N/BG"
            ELSEIF y > 0 .AND. s_aHint != NIL .AND. y == s_aHint[ 2 ] .AND. Abs( nCol - ::lineCol( s_aHint[ 1 ] ) ) <= 1
                cColor := "W+/G"
            ELSEIF lPoint .AND. ( s_lScoring .OR. s_lOver ) .AND. s_aOwner != NIL .AND. ! Empty( s_cDead )
                nOwn := s_aOwner[ p ]
                IF Abs( nOwn ) > 0.5
                    /* territory */
                    cChar := ht_glyph( 0x25A0, "#" )
                    cColor := IIF( nOwn > 0, "N", "W+" ) + "/GR"
                ENDIF
            ENDIF
            IF ! cColor == cRunColor
                IF ! Empty( cRunColor )
                    DispOutAt( nRow, nRunCol, cRun, cRunColor )
                ENDIF
                cRun := ""
                cRunColor := cColor
                nRunCol := nCol
            ENDIF
            cRun += cChar
        NEXT
        DispOutAt( nRow, nRunCol, cRun, cRunColor )
    NEXT

RETURN

STATIC FUNCTION GoColor( nStone )
RETURN { "N", "W+", "N+", "W" }[ nStone ]

/* as a background: "+" brightens only the foreground, "*" the background */
STATIC FUNCTION GoBack( nStone )
RETURN { "N", "W*", "N*", "W" }[ nStone ]

/* the stone (0 none) owning the quarter at gx, gy: board cells from the first
   intersection, fractions inside a cell */
STATIC FUNCTION GoQuarter( aStone, n, k, nR2, gx, gy )

    LOCAL ix := Round( ( gx - 0.5 ) / ( 2 * k ), 0 ), iy := Round( ( gy - 0.5 ) / k, 0 ), dx, dy, c

    IF ix < 0 .OR. iy < 0 .OR. ix >= n .OR. iy >= n
        RETURN 0
    ENDIF
    IF ( c := aStone[ iy * n + ix + 1 ] ) == 0
        RETURN 0
    ENDIF
    dx := gx - 0.5 - ix * 2 * k
    dy := ( gy - 0.5 - iy * k ) * 2      /* rows are twice as high as columns are wide */

RETURN IIF( dx * dx + dy * dy <= nR2, c, 0 )

/* the cell at nCol, nRow (from the first intersection): { cChar, nFg, nBg },
   stones 1..4, 0 = the wood (nFg = nBg = 0: a line or nothing) */
STATIC FUNCTION GoCell( aStone, n, k, nR2, nCol, nRow )

    LOCAL tl := GoQuarter( aStone, n, k, nR2, nCol + 0.25, nRow + 0.25 )
    LOCAL tr := GoQuarter( aStone, n, k, nR2, nCol + 0.75, nRow + 0.25 )
    LOCAL bl := GoQuarter( aStone, n, k, nR2, nCol + 0.25, nRow + 0.75 )
    LOCAL br := GoQuarter( aStone, n, k, nR2, nCol + 0.75, nRow + 0.75 )
    LOCAL aCnt := { 0, 0, 0, 0 }, nMost := 0, nUni := 0, nStones := 0, c, nCostU, nCostH, nCostV

    IF tl == 0 .AND. tr == 0 .AND. bl == 0 .AND. br == 0
        RETURN { "", 0, 0 }
    ENDIF
    /* one color for the whole cell: a stone wins a tie with the wood */
    FOR EACH c IN { tl, tr, bl, br }
        IF c > 0
            nStones++
            IF ++aCnt[ c ] > nMost
                nMost := aCnt[ c ]
                nUni := c
            ENDIF
        ENDIF
    NEXT
    IF nMost >= 2
        nCostU := 4 - nMost
    ELSE
        nUni := 0
        nCostU := nStones
    ENDIF
    nCostH := IIF( tl == tr, 0, 1 ) + IIF( bl == br, 0, 1 )      /* top / bottom half */
    nCostV := IIF( tl == bl, 0, 1 ) + IIF( tr == br, 0, 1 )      /* left / right half */
    DO CASE
    CASE nCostU <= nCostH .AND. nCostU <= nCostV
        RETURN IIF( nUni == 0, { "", 0, 0 }, { ht_glyph( 0x2588, "#" ), nUni, 0 } )
    CASE nCostH <= nCostV
        RETURN GoHalves( GoPair( tl, tr ), GoPair( bl, br ), 0x2580, 0x2584 )
    ENDCASE

RETURN GoHalves( GoPair( tl, bl ), GoPair( tr, br ), 0x258C, 0x2590 )

/* two quarters as one half: a stone wins over the wood */
STATIC FUNCTION GoPair( a, b )
RETURN IIF( a == b, a, Max( a, b ) )

/* a cell of two halves: nFirst = the upper / left half glyph, nSecond the other */
STATIC FUNCTION GoHalves( a, b, nFirst, nSecond )

    DO CASE
    CASE a == b
        RETURN IIF( a == 0, { "", 0, 0 }, { ht_glyph( 0x2588, "#" ), a, 0 } )
    CASE b == 0
        RETURN { ht_glyph( nFirst, "#" ), a, 0 }
    CASE a == 0
        RETURN { ht_glyph( nSecond, "#" ), b, 0 }
    ENDCASE

RETURN { ht_glyph( nFirst, "#" ), a, b }

STATIC FUNCTION GoLineChar( nRow, nCol, nR0, nR9, nC0, nC9, k )

    LOCAL lRow := nRow >= nR0 .AND. nRow <= nR9 .AND. ( nRow - nR0 ) % k == 0
    LOCAL lCol := nCol >= nC0 .AND. nCol <= nC9 .AND. ( nCol - nC0 ) % ( 2 * k ) == 0

    DO CASE
    CASE lRow .AND. lCol
        RETURN GridChar( ( nCol - nC0 ) / ( 2 * k ) + 1, ( nRow - nR0 ) / k + 1 )
    CASE lRow .AND. nCol > nC0 .AND. nCol < nC9
        RETURN ht_glyph( 0x2500, "-" )
    CASE lCol .AND. nRow > nR0 .AND. nRow < nR9
        RETURN ht_glyph( 0x2502, "|" )
    ENDCASE

RETURN " "

STATIC FUNCTION GridChar( x, y )

    LOCAL n := s_nSize

    IF IsStar( x, y )
        RETURN ht_glyph( 0x254B, "+" )
    ENDIF
    DO CASE
    CASE y == 1 .AND. x == 1 ; RETURN ht_glyph( 0x250C, "+" )
    CASE y == 1 .AND. x == n ; RETURN ht_glyph( 0x2510, "+" )
    CASE y == n .AND. x == 1 ; RETURN ht_glyph( 0x2514, "+" )
    CASE y == n .AND. x == n ; RETURN ht_glyph( 0x2518, "+" )
    CASE y == 1              ; RETURN ht_glyph( 0x252C, "+" )
    CASE y == n              ; RETURN ht_glyph( 0x2534, "+" )
    CASE x == 1              ; RETURN ht_glyph( 0x251C, "+" )
    CASE x == n              ; RETURN ht_glyph( 0x2524, "+" )
    ENDCASE

RETURN ht_glyph( 0x253C, "+" )

/* the intersection (1-based) under widget cell nRow, nCol */
METHOD FUNCTION pointAt( nRow, nCol, nX, nY ) CLASS HTGoBoard

    IF ::Fk == 1
        IF nRow < 1 .OR. nRow > s_nSize .OR. nCol < 3 .OR. nCol > 2 + s_nSize * 2
            RETURN .F.
        ENDIF
        nY := nRow
        nX := Int( ( nCol - 3 ) / 2 ) + 1
    ELSE
        /* the nearest intersection: anywhere on its stone counts */
        IF nRow < 1 .OR. nRow > ::lineRow( s_nSize ) + ::Fmy .OR. nCol < 3 .OR. nCol > ::lineCol( s_nSize ) + ::Fmx
            RETURN .F.
        ENDIF
        nX := Round( ( nCol - ::lineCol( 1 ) ) / ( 2 * ::Fk ), 0 ) + 1
        nY := Round( ( nRow - ::lineRow( 1 ) ) / ::Fk, 0 ) + 1
    ENDIF

RETURN nX >= 1 .AND. nX <= s_nSize .AND. nY >= 1 .AND. nY <= s_nSize

METHOD PROCEDURE mouseEvent( eventMouse ) CLASS HTGoBoard

    LOCAL nX, nY

    IF eventMouse:nKey == K_LBUTTONDOWN .AND. ::pointAt( eventMouse:mouseRow, eventMouse:mouseCol, @nX, @nY )
        ::FcurX := nX
        ::FcurY := nY
        IF s_lScoring
            ToggleDead( nX, nY )
        ELSE
            HumanMove( nX, nY )
        ENDIF
        Refresh()
    ENDIF

RETURN

METHOD PROCEDURE keyEvent( keyEvent ) CLASS HTGoBoard

    LOCAL nKey := keyEvent:key, cKey := Upper( hb_keyChar( nKey ) ), n := s_nSize

    DO CASE
    CASE nKey == K_LEFT
        ::FcurX := IIF( ::FcurX > 1, ::FcurX - 1, n )
    CASE nKey == K_RIGHT
        ::FcurX := IIF( ::FcurX < n, ::FcurX + 1, 1 )
    CASE nKey == K_UP
        ::FcurY := IIF( ::FcurY > 1, ::FcurY - 1, n )
    CASE nKey == K_DOWN
        ::FcurY := IIF( ::FcurY < n, ::FcurY + 1, 1 )
    CASE nKey == K_ENTER .OR. nKey == K_SPACE
        IF s_lScoring
            IF nKey == K_ENTER
                FinishScoring()
            ELSE
                ToggleDead( ::FcurX, ::FcurY )
            ENDIF
        ELSE
            HumanMove( ::FcurX, ::FcurY )
        ENDIF
    CASE cKey == "P"
        HumanMove( 0, 0 )
    CASE cKey == "U"
        Undo()
    CASE cKey == "H"
        Hint()
    CASE cKey == "R"
        Resign()
    OTHERWISE
        RETURN
    ENDCASE
    keyEvent:accept()
    Refresh()

RETURN

/*----------------------------------------------------------- the panel */

CLASS HTGoInfo FROM HTWidget

PUBLIC:

    CONSTRUCTOR new( parent )
    METHOD paintEvent( event )

ENDCLASS

METHOD new( parent ) CLASS HTGoInfo

    ::super:new( parent )
    ::FisVisible := .T.

RETURN self

METHOD PROCEDURE paintEvent( event ) CLASS HTGoInfo

    LOCAL aInfo := GO_INFO( s_hGame ), nW := ::Fwidth, r, a, nBar, cStone := ht_glyph( 0x25CF, "O" )
    LOCAL cWin := "W/N", nRate

    HB_SYMBOL_UNUSED( event )
    FOR r := 0 TO ::Fheight - 1
        DispOutAt( r, 0, Space( nW ), cWin )
    NEXT
    r := 0
    DispOutAt( r++, 0, PadR( "Go " + hb_ntos( s_nSize ) + "x" + hb_ntos( s_nSize ) + ", komi " + hb_ntos( s_nKomi ) + ;
                             ", " + LevelName(), nW ), "W+/N" )
    r++
    DispOutAt( r, 0, cStone, "N/GR" )
    DispOutAt( r++, 2, PadR( "Black: " + IIF( s_nHuman == 1, "you", "computer" ) + ;
                             "  captured " + hb_ntos( aInfo[ 5 ] ), nW - 2 ), cWin )
    DispOutAt( r, 0, cStone, "W+/GR" )
    DispOutAt( r++, 2, PadR( "White: " + IIF( s_nHuman == 2, "you", "computer" ) + ;
                             "  captured " + hb_ntos( aInfo[ 6 ] ), nW - 2 ), cWin )
    r++
    DispOutAt( r++, 0, PadR( "Move " + hb_ntos( aInfo[ 4 ] ) + ;
                             IIF( aInfo[ 7 ] >= 0, ", last " + MoveName( aInfo[ 7 ], aInfo[ 8 ] ), "" ), nW ), cWin )
    DispOutAt( r++, 0, PadR( IIF( s_lOver, "Result: " + s_cResult, ;
                         IIF( s_lScoring, "Counting: click groups, Enter", ;
                         IIF( aInfo[ 3 ] == 1, "Black", "White" ) + " to play" ) ), nW ), cWin )
    r++
    a := s_aThink
    IF a != NIL .AND. a[ 1 ] > 0
        /* the computer's view: its chance to win, from its own side */
        nRate := a[ 4 ]
        DispOutAt( r++, 0, PadR( IIF( s_lThinking, "Thinking: ", "Last search: " ) + ;
                                 hb_ntos( a[ 1 ] ) + " games" + ;
                                 IIF( Len( a ) >= 6 .AND. a[ 6 ] > 1, ", " + hb_ntos( a[ 6 ] ) + " threads", "" ), nW ), cWin )
        DispOutAt( r++, 0, PadR( "Best " + MoveName( a[ 2 ], a[ 3 ] ) + ", " + ;
                                 IIF( s_lHint .OR. ( s_aHint != NIL ), "your", "its" ) + " chance " + ;
                                 hb_ntos( Round( nRate * 100, 0 ) ) + "%", nW ), cWin )
        nBar := Min( nW, 30 )
        DispOutAt( r++, 0, Replicate( ht_glyph( 0x2588, "#" ), Round( nRate * nBar, 0 ) ) + ;
                           Replicate( ht_glyph( 0x2591, "." ), nBar - Round( nRate * nBar, 0 ) ), "G+/N" )
    ENDIF
    IF s_lOver .OR. s_lScoring
        r++
        DispOutAt( r, 0, PadR( "Estimate: " + IIF( GO_SCORE( s_hGame, hb_defaultValue( s_cDead, "" ) ) > 0, "B+", "W+" ) + ;
                                 hb_ntos( Abs( GO_SCORE( s_hGame, hb_defaultValue( s_cDead, "" ) ) ) ), nW ), cWin )
    ENDIF

RETURN
