/** @file filedialog.prg
 * HTFileDialog: open one or several files, save as, choose a folder.
 *
 * Keys: F3 open, Shift-F3 open several, F2 save as, F7 choose a folder, Esc quit.
 * In the dialog: Tab between the folder tree, the files, the name and the
 * type; Enter opens a folder / takes a file, Backspace goes up, typing finds
 * a name, Space marks (several), Ctrl-F3..F6 sort, Alt-H hidden files.
 */

#include "hbtui.ch"
#include "inkey.ch"

STATIC s_oOut, s_win

PROCEDURE Main()

    LOCAL app, oBtn, aFilters

    SetMode( 30, 100 )
    app := HTApplication():new()

    s_win := HTMainWindow():new()
    s_win:setWindowTitle( " HTFileDialog " )
    s_win:resize( 98, 28 )

    aFilters := { { "Harbour", "*.prg;*.ch;*.hbp;*.hbm" }, { "C", "*.c;*.h" }, "Text (*.txt;*.md)" }

    oBtn := HTPushButton():new( "&Open  F3", s_win )
    oBtn:setGeometry( 2, 1, 20, 1 )
    oBtn:onClicked := {|| Show( "Open", ht_getOpenFileName( "Open a file", hb_cwd(), aFilters ) ) }
    oBtn := HTPushButton():new( "Open &several", s_win )
    oBtn:setGeometry( 24, 1, 20, 1 )
    oBtn:onClicked := {|| Show( "Open several", ht_getOpenFileNames( "Open files (Space marks)", hb_cwd(), aFilters ) ) }
    oBtn := HTPushButton():new( "Save &as  F2", s_win )
    oBtn:setGeometry( 46, 1, 20, 1 )
    oBtn:onClicked := {|| Show( "Save as", ht_getSaveFileName( "Save as", hb_cwd() + "new.prg", aFilters ) ) }
    oBtn := HTPushButton():new( "&Folder  F7", s_win )
    oBtn:setGeometry( 68, 1, 20, 1 )
    oBtn:onClicked := {|| Show( "Folder", ht_getExistingDirectory( "Choose a folder", hb_cwd() ) ) }

    s_oOut := HTListBox():new( s_win )
    s_oOut:addItem( "Choose a button (or F3, Shift-F3, F2, F7)." )
    s_oOut:setGeometry( 2, 4, 92, 20 )

    s_win:onKey( K_F3, {|| Show( "Open", ht_getOpenFileName( "Open a file", hb_cwd(), aFilters ) ) } )
    s_win:onKey( K_SH_F3, {|| Show( "Open several", ht_getOpenFileNames( "Open files (Space marks)", hb_cwd(), aFilters ) ) } )
    s_win:onKey( K_F2, {|| Show( "Save as", ht_getSaveFileName( "Save as", hb_cwd() + "new.prg", aFilters ) ) } )
    s_win:onKey( K_F7, {|| Show( "Folder", ht_getExistingDirectory( "Choose a folder", hb_cwd() ) ) } )
    s_win:onKey( K_ESC, {|| app:quit() } )

    s_win:show()
    app:exec()

RETURN

STATIC PROCEDURE Show( cWhat, xResult )

    s_oOut:clear()
    IF HB_ISARRAY( xResult )
        s_oOut:addItem( cWhat + ": " + IIF( Len( xResult ) == 0, "(cancelled)", hb_ntos( Len( xResult ) ) + " files" ) )
        AEval( xResult, {| f | s_oOut:addItem( "  " + f ) } )
    ELSE
        s_oOut:addItem( cWhat + ": " + IIF( Empty( xResult ), "(cancelled)", xResult ) )
    ENDIF
    s_oOut:setGeometry( 2, 4, 92, 20 )
    s_win:repaint()

RETURN
