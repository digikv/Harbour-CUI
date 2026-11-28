/** @file hexview.prg
 * HTHexView + HTBreadcrumb demo
 *
 * Demonstrates:
 *   - HTHexView: a file in hex and text, read in blocks (any size); arrows,
 *     PgUp/PgDn, Tab hex / text, F7 find (text or "4D 5A"), F5 go to
 *   - HTBreadcrumb: the path of the file above; a click on a part (or Tab to
 *     it, Left/Right, Enter) opens that folder in the file dialog
 *   - F3: another file (HTFileDialog)
 *
 * hexview [file]   (default: the program itself)
 *
 * Keyboard:
 *   F3 - open   Tab - the path / the bytes   Alt-X - quit
 */

#include "hbtui.ch"
#include "inkey.ch"

STATIC s_oHex, s_oCrumb, s_oStatus

PROCEDURE Main( cFile )

    LOCAL oApp, oWin

    oApp := HTApplication():new()
    ht_cuiSetupDisplay( oApp:rows(), oApp:cols() )

    oWin := HTMainWindow():new()
    oWin:setWindowTitle( "HTHexView" )
    oWin:show()

    s_oCrumb := HTBreadcrumb():new( oWin )
    s_oCrumb:setGeometry( 1, 0, oWin:width - 2, 1 )
    s_oCrumb:onSelected := {| c | OpenFile( ht_getOpenFileName( "Open", FolderOf( c ) ) ) }
    s_oHex := HTHexView():new( oWin )
    s_oHex:setGeometry( 0, 2, Min( oWin:width, 78 ), oWin:height - 4 )
    s_oHex:onCursor := {|| ShowStatus() }

    s_oStatus := HTStatusBar():new( oWin )
    s_oStatus:setGeometry( 0, oWin:height - 2, oWin:width, 1 )
    s_oStatus:addSection( "" )

    OpenFile( IIF( Empty( cFile ), hb_ProgName(), cFile ) )

    oWin:onKey( K_F3, {|| OpenFile( ht_getOpenFileName( "Open", hb_FNameDir( s_oHex:fileName() ) ) ) } )
    oWin:onKey( K_ALT_X, {|| HTApplication():quit() } )
    oWin:setFocusChild( s_oHex )
    oApp:exec()

RETURN

STATIC PROCEDURE OpenFile( cFile )

    IF Empty( cFile )
        RETURN
    ENDIF
    IF ! s_oHex:loadFile( cFile )
        HTMessageBox():error( "HTHexView", "Cannot open " + cFile )
        RETURN
    ENDIF
    s_oCrumb:setPath( cFile )
    ShowStatus()

RETURN

/* the last part of the path is the file itself: its folder */
STATIC FUNCTION FolderOf( c )
    IF hb_FileExists( Left( c, Len( c ) - 1 ) )
        RETURN hb_FNameDir( Left( c, Len( c ) - 1 ) )
    ENDIF
RETURN c

STATIC PROCEDURE ShowStatus()
    s_oStatus:setSection( 1, " " + s_oHex:statusText() + "   F3 open  F5 go to  F7 find  Tab path  Alt-X quit" )
    s_oStatus:parent():repaintChild( s_oStatus )
RETURN
