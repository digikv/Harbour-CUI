/** @file sidebar.prg
 * HTSideBar: a navigation pane on the left, the chosen page on the right.
 *
 * Up / Down and Enter in the bar, a click selects; Left folds the bar to its
 * icons, Right (or a click on the top row) unfolds it. Tab goes to the page.
 * F2 adds an invoice: the badge on "Invoices" counts them.
 */

#include "hbtui.ch"
#include "inkey.ch"

STATIC s_oBar
STATIC s_oPage
STATIC s_oStatus
STATIC s_nNew := 2
STATIC s_nW
STATIC s_nH

PROCEDURE Main()

    LOCAL app, win

    app := HTApplication():new()
    app:setDisplaySize( 36, 110 )          /* win:show() sets the grid to this */
    ht_cuiSetupDisplay( app:rows(), app:cols() )
    s_nW := MaxCol() + 1
    s_nH := MaxRow()                       /* under the title row */

    win := HTMainWindow():new()
    win:setWindowTitle( " Firma " )

    s_oBar := HTSideBar():new( win )
    s_oBar:setGeometry( 0, 0, 24, s_nH - 1 )
    s_oBar:setTitle( "Firma" )
    s_oBar:addItem( "home", "Home", ht_glyph( 0x2302, "H" ) )
    s_oBar:addGroup( "Sales" )
    s_oBar:addItem( "customers", "Customers", ht_glyph( 0x263A, "C" ) )
    s_oBar:addItem( "invoices", "Invoices", ht_glyph( 0x00A7, "I" ) )
    s_oBar:addItem( "orders", "Orders", ht_glyph( 0x2666, "O" ) )
    s_oBar:addGroup( "Warehouse" )
    s_oBar:addItem( "stock", "Stock", ht_glyph( 0x25A0, "S" ) )
    s_oBar:addItem( "reports", "Reports", ht_glyph( 0x25B2, "R" ) )
    s_oBar:addItem( "archive", "Archive", ht_glyph( 0x00A4, "A" ) )
    s_oBar:addItem( "settings", "Settings", ht_glyph( 0x263C, "*" ), .T. )
    s_oBar:setItemEnabled( "archive", .F. )
    s_oBar:setBadge( "invoices", s_nNew )
    s_oBar:setBadge( "orders", "new" )
    s_oBar:onSelected := {| cId | ShowPage( cId ), win:repaint() }
    s_oBar:onCollapsed := {| l, nW | Arrange( nW ), ;
        s_oStatus:setSection( 1, IIF( l, "Folded - Right unfolds", "Left folds the bar" ) ), win:repaint() }

    s_oPage := HTMarkdownView():new( win )
    s_oStatus := HTStatusBar():new( win )
    s_oStatus:setGeometry( 0, s_nH - 1, s_nW, 1 )
    s_oStatus:addSection( "Left folds the bar" )
    s_oStatus:addSection( "F2 a new invoice   Tab page / bar" )
    Arrange( s_oBar:width )

    win:onKey( K_F2, {|| s_oBar:setBadge( "invoices", ++s_nNew ), ;
        s_oStatus:setSection( 1, hb_ntos( s_nNew ) + " new invoices" ), win:repaintChild( s_oStatus ) } )

    ShowPage( s_oBar:current() )
    win:show()
    win:setFocusChild( s_oBar )
    app:exec()

RETURN

/* the page takes what the bar leaves */
STATIC PROCEDURE Arrange( nBarW )
    s_oPage:setGeometry( nBarW + 1, 0, s_nW - nBarW - 1, s_nH - 1 )
RETURN

STATIC PROCEDURE ShowPage( cId )

    LOCAL cText

    SWITCH cId
    CASE "home"
        cText := "# Home" + hb_eol() + hb_eol() + ;
                 "Welcome. Choose a page in the bar on the left." + hb_eol() + hb_eol() + ;
                 "* **Up / Down** move, **Enter** opens" + hb_eol() + ;
                 "* **Left** folds the bar to its icons, **Right** unfolds it" + hb_eol() + ;
                 "* a click on the top row does the same" + hb_eol() + ;
                 "* a letter goes to the item starting with it"
        EXIT
    CASE "customers"
        cText := "# Customers" + hb_eol() + hb_eol() + ;
                 "| Code | Name | City |" + hb_eol() + "|---|---|---|" + hb_eol() + ;
                 "| 101 | Alfa d.o.o. | Beograd |" + hb_eol() + ;
                 "| 102 | Beta a.d. | Novi Sad |" + hb_eol() + ;
                 "| 103 | Gama | Nis |"
        EXIT
    CASE "invoices"
        cText := "# Invoices" + hb_eol() + hb_eol() + ;
                 "**" + hb_ntos( s_nNew ) + "** new invoices (the badge in the bar). F2 adds one."
        EXIT
    CASE "orders"
        cText := "# Orders" + hb_eol() + hb_eol() + "The badge says *new*: `setBadge( cId, cText )`."
        EXIT
    CASE "stock"
        cText := "# Stock" + hb_eol() + hb_eol() + "Items in the warehouse."
        EXIT
    CASE "reports"
        cText := "# Reports" + hb_eol() + hb_eol() + "* Sales by month" + hb_eol() + "* Stock value"
        EXIT
    CASE "settings"
        cText := "# Settings" + hb_eol() + hb_eol() + ;
                 "An item added with `addItem( cId, cText, cIcon, .T. )` stays at the bottom."
        EXIT
    OTHERWISE
        cText := ""
    ENDSWITCH
    s_oPage:setMarkdown( cText )
    IF s_oStatus != NIL
        s_oStatus:setSection( 1, s_oBar:itemText( s_oBar:currentIndex() ) )
    ENDIF

RETURN
