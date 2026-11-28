/** @file logview.prg
 * HTLogView demo - the output of a command while it runs
 *
 * Demonstrates:
 *   - runProcess(): the command typed above runs in the shell (cmd /c,
 *     /bin/sh -c) without a console window; its output comes line by line
 *   - colors by the kind of a line: errors, warnings, the command, the end
 *   - following the end; scrolled up it stays and shows "N new" (End follows)
 *   - F7 / Shift-F7 find, F8 / Shift-F8 errors and warnings, Shift+arrows
 *     mark lines, Ctrl-C copies, Enter shows the line
 *   - F5: lines from a timer (no process), to see the following
 *
 * Keyboard:
 *   Enter in the command - run      Ctrl-K - stop     F2 - clear
 *   Tab - command / output          Alt-X - quit
 */

#include "hbtui.ch"
#include "inkey.ch"

STATIC s_oLog, s_oCmd, s_oStatus, s_nTimer, s_nTick := 0

PROCEDURE Main()

    LOCAL oApp, oWin, oLbl

    oApp := HTApplication():new()
    ht_cuiSetupDisplay( oApp:rows(), oApp:cols() )

    oWin := HTMainWindow():new()
    oWin:setWindowTitle( "HTLogView" )
    oWin:show()

    oLbl := HTLabel():new( "Command:", oWin )
    oLbl:setGeometry( 1, 0, 9, 1 )
    s_oCmd := HTLineEdit():new( oWin )
    s_oCmd:setGeometry( 10, 0, oWin:width - 12, 1 )
#ifdef __PLATFORM__WINDOWS
    s_oCmd:setText( "dir /s ..\..\src" )
#else
    s_oCmd:setText( "ls -la ../../src; sleep 1; echo warning: a test; ls /nothing" )
#endif

    s_oLog := HTLogView():new( oWin )
    s_oLog:setGeometry( 0, 2, oWin:width, oWin:height - 4 )
    s_oLog:onActivated := {| n, x, c | HB_SYMBOL_UNUSED( x ), ;
                           HTMessageBox():information( "Line " + hb_ntos( n ), c ) }
    s_oLog:addLine( "Enter in the command runs it; F5 adds lines from a timer", HT_LOG_INFO )

    s_oStatus := HTStatusBar():new( oWin )
    s_oStatus:setGeometry( 0, oWin:height - 2, oWin:width, 1 )
    s_oStatus:addSection( " Enter run  Ctrl-K stop  F2 clear  F5 timer  F7 find  F8 next error  Shift+arrows mark  Ctrl-C copy  Alt-X quit" )

    oWin:onKey( K_ENTER, {|| IIF( oWin:focusWidget() == s_oCmd, RunIt(), s_oLog:handleKey( K_ENTER ) ) } )
    oWin:onKey( K_CTRL_K, {|| s_oLog:kill() } )
    oWin:onKey( K_F2, {|| s_oLog:clear() } )
    oWin:onKey( K_F5, {|| Timer() } )
    oWin:onKey( K_ALT_X, {|| HTApplication():quit() } )
    oWin:setFocusChild( s_oCmd )
    oApp:exec()

RETURN

STATIC PROCEDURE RunIt()

    LOCAL cCmd := AllTrim( s_oCmd:text ), nStart := hb_MilliSeconds()

    IF Empty( cCmd ) .OR. s_oLog:isRunning()
        RETURN
    ENDIF
    s_oLog:addLine( "> " + cCmd, HT_LOG_CMD )
    s_oLog:runProcess( cCmd, hb_cwd(), {| n | s_oLog:addLine( IIF( n == -2, "Stopped", "Exit code " + hb_ntos( n ) ) + ;
        ", " + hb_ntos( Round( ( hb_MilliSeconds() - nStart ) / 1000, 1 ) ) + " s", IIF( n == 0, HT_LOG_OK, HT_LOG_ERROR ) ) } )

RETURN

/* F5: 40 lines, one every 100 ms (F5 again stops) */
STATIC PROCEDURE Timer()

    IF s_nTimer != NIL
        HTEventLoop():cancelTask( s_nTimer )
        s_nTimer := NIL
        RETURN
    ENDIF
    s_nTick := 0
    s_nTimer := HTEventLoop():scheduleRepeat( {|| Tick() }, 100 )

RETURN

STATIC PROCEDURE Tick()

    s_nTick++
    DO CASE
    CASE s_nTick % 10 == 0 ; s_oLog:addLine( "line " + hb_ntos( s_nTick ) + ": error, something went wrong" )
    CASE s_nTick % 7 == 0  ; s_oLog:addLine( "line " + hb_ntos( s_nTick ) + ": warning, look at this" )
    OTHERWISE              ; s_oLog:addLine( "line " + hb_ntos( s_nTick ) + ": " + Replicate( "text ", s_nTick % 5 + 1 ) )
    ENDCASE
    IF s_nTick >= 40
        HTEventLoop():cancelTask( s_nTimer )
        s_nTimer := NIL
        s_oLog:addLine( "40 lines", HT_LOG_OK )
    ENDIF

RETURN
