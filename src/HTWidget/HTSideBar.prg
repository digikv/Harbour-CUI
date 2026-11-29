/** @class HTSideBar
 * A navigation pane down one side of a window, as in Windows 11 apps: a
 * row with ≡ on top (folds the bar to its icons and back), items with an
 * icon and a text, group headings, items kept at the bottom (Settings),
 * a badge per item (a count, "new").
 *
 *   addItem( cId, cText, [cIcon], [lBottom] ) -> n   addGroup( cTitle )
 *   setCurrent( cId ), current() (the id), currentIndex(), cursor()
 *   setBadge( cId, xBadge ), setItemEnabled( cId, l ), setItemText( cId, c )
 *   setCollapsed( l ), toggle(), isCollapsed(), setTitle( c )
 *   expandedWidth (the width unfolded, kept while folded), collapsedWidth (5)
 *   rowText( nRow ) (what paint draws), itemAt( nRow ), handleKey( nKey )
 *
 * Up / Down move the cursor (headings and disabled items are skipped), Enter
 * or Space selects it: onSelected( cId, n ). A letter goes to the next item
 * starting with it; Home / End; Left folds the bar, Right unfolds it. A click
 * selects; a click on the ≡ row folds / unfolds. Folding resizes the widget
 * and calls onCollapsed( lCollapsed, nWidth ): the program moves what is next
 * to it (without the block the parent is repainted).
 *
 * A row: col 0 the mark of the current item, col 2-3 the icon (one or two
 * cells), the text from col 5, the badge on the right.
 * @extends HTWidget
 */

#include "hbtui.ch"
#include "inkey.ch"

#define SB_KIND     1   /* "I" item, "G" group heading */
#define SB_ID       2
#define SB_TEXT     3
#define SB_ICON     4
#define SB_BOTTOM   5
#define SB_BADGE    6
#define SB_ENABLED  7
#define SB_LEN      7

#define SB_TEXTCOL  5

CLASS HTSideBar FROM HTWidget

PROTECTED:
    DATA FaItems    INIT {}
    DATA FnCurrent  INIT 0          /* the selected item (index into FaItems) */
    DATA FnCursor   INIT 0          /* the keyboard cursor */
    DATA FnTop      INIT 1          /* first shown entry of the upper part */
    DATA Fcollapsed INIT .F.
    DATA Ftitle     INIT ""

    METHOD order()
    METHOD rows()
    METHOD findId( cId )
    METHOD moveCursor( nDir )
    METHOD selectIndex( n )
    METHOD repaintSelf()

PUBLIC:
    DATA expandedWidth  INIT 24
    DATA collapsedWidth INIT 5

    METHOD new( parent )
    METHOD addItem( cId, cText, cIcon, lBottom )
    METHOD addGroup( cTitle )
    METHOD clear()
    METHOD itemCount()              INLINE Len( ::FaItems )
    METHOD itemId( n )              INLINE IIF( n >= 1 .AND. n <= Len( ::FaItems ), ::FaItems[ n ][ SB_ID ], NIL )
    METHOD itemText( n )            INLINE IIF( n >= 1 .AND. n <= Len( ::FaItems ), ::FaItems[ n ][ SB_TEXT ], "" )
    METHOD isGroup( n )             INLINE n >= 1 .AND. n <= Len( ::FaItems ) .AND. ::FaItems[ n ][ SB_KIND ] == "G"
    METHOD setCurrent( cId )
    METHOD current()                INLINE IIF( ::FnCurrent > 0, ::FaItems[ ::FnCurrent ][ SB_ID ], NIL )
    METHOD currentIndex()           INLINE ::FnCurrent
    METHOD cursor()                 INLINE ::FnCursor
    METHOD setBadge( cId, xBadge )
    METHOD badge( cId )
    METHOD setItemEnabled( cId, lOn )
    METHOD setItemText( cId, cText )
    METHOD setTitle( cTitle )
    METHOD title()                  INLINE ::Ftitle
    METHOD setCollapsed( lOn )
    METHOD isCollapsed()            INLINE ::Fcollapsed
    METHOD toggle()                 INLINE ::setCollapsed( ! ::Fcollapsed )
    METHOD itemAt( nRow )
    METHOD rowText( nRow )
    METHOD handleKey( nKey )
    METHOD paintEvent( event )
    METHOD keyEvent( keyEvent )
    METHOD mouseEvent( eventMouse )

    PROPERTY onSelected READWRITE   /* {| cId, n | } */
    PROPERTY onCollapsed READWRITE  /* {| lCollapsed, nWidth | } */

ENDCLASS

METHOD new( parent ) CLASS HTSideBar
    ::super:new( parent )
    ::setFocusPolicy( HT_FOCUS_STRONG )
    ::FisVisible := .T.
    ::Fwidth := ::expandedWidth
RETURN self

/** Adds an item; the first one becomes current. @return its index */
METHOD FUNCTION addItem( cId, cText, cIcon, lBottom ) CLASS HTSideBar

    LOCAL a := Array( SB_LEN )

    a[ SB_KIND ] := "I"
    a[ SB_ID ] := cId
    a[ SB_TEXT ] := hb_defaultValue( cText, hb_CStr( cId ) )
    a[ SB_ICON ] := hb_defaultValue( cIcon, "" )
    a[ SB_BOTTOM ] := hb_defaultValue( lBottom, .F. )
    a[ SB_BADGE ] := ""
    a[ SB_ENABLED ] := .T.
    AAdd( ::FaItems, a )
    IF ::FnCurrent == 0
        ::FnCurrent := Len( ::FaItems )
        ::FnCursor := ::FnCurrent
    ENDIF

RETURN Len( ::FaItems )

/** A heading above the items that follow (a line when folded) */
METHOD FUNCTION addGroup( cTitle ) CLASS HTSideBar

    LOCAL a := Array( SB_LEN )

    a[ SB_KIND ] := "G"
    a[ SB_TEXT ] := hb_defaultValue( cTitle, "" )
    a[ SB_ICON ] := ""
    a[ SB_BOTTOM ] := .F.
    a[ SB_BADGE ] := ""
    a[ SB_ENABLED ] := .F.
    AAdd( ::FaItems, a )

RETURN Len( ::FaItems )

METHOD PROCEDURE clear() CLASS HTSideBar
    ::FaItems := {}
    ::FnCurrent := 0
    ::FnCursor := 0
    ::FnTop := 1
    ::repaintSelf()
RETURN

METHOD FUNCTION findId( cId ) CLASS HTSideBar

    LOCAL a

    FOR EACH a IN ::FaItems
        IF a[ SB_KIND ] == "I" .AND. ValType( a[ SB_ID ] ) == ValType( cId ) .AND. a[ SB_ID ] == cId
            RETURN a:__enumIndex()
        ENDIF
    NEXT

RETURN 0

/** Makes an item current (no onSelected: the program chose it) */
METHOD PROCEDURE setCurrent( cId ) CLASS HTSideBar

    LOCAL n := ::findId( cId )

    IF n > 0
        ::FnCurrent := n
        ::FnCursor := n
        ::repaintSelf()
    ENDIF

RETURN

/** A badge on the right of an item: a number ( 0 = none ) or a text ( "" = none ) */
METHOD PROCEDURE setBadge( cId, xBadge ) CLASS HTSideBar

    LOCAL n := ::findId( cId )

    IF n > 0
        ::FaItems[ n ][ SB_BADGE ] := IIF( HB_ISNUMERIC( xBadge ), IIF( xBadge == 0, "", ;
                                       IIF( xBadge > 99, "99+", hb_ntos( xBadge ) ) ), hb_defaultValue( xBadge, "" ) )
        ::repaintSelf()
    ENDIF

RETURN

METHOD FUNCTION badge( cId ) CLASS HTSideBar

    LOCAL n := ::findId( cId )

RETURN IIF( n > 0, ::FaItems[ n ][ SB_BADGE ], "" )

METHOD PROCEDURE setItemEnabled( cId, lOn ) CLASS HTSideBar

    LOCAL n := ::findId( cId )

    IF n > 0
        ::FaItems[ n ][ SB_ENABLED ] := lOn
        IF ! lOn .AND. ::FnCursor == n
            ::moveCursor( 1 )
        ENDIF
        ::repaintSelf()
    ENDIF

RETURN

METHOD PROCEDURE setItemText( cId, cText ) CLASS HTSideBar

    LOCAL n := ::findId( cId )

    IF n > 0
        ::FaItems[ n ][ SB_TEXT ] := cText
        ::repaintSelf()
    ENDIF

RETURN

/** The text next to ≡ in the top row (unfolded) */
METHOD PROCEDURE setTitle( cTitle ) CLASS HTSideBar
    ::Ftitle := hb_defaultValue( cTitle, "" )
    ::repaintSelf()
RETURN

/** Folds the bar to its icons (.T.) or unfolds it; resizes the widget */
METHOD PROCEDURE setCollapsed( lOn ) CLASS HTSideBar

    LOCAL parent

    IF lOn == ::Fcollapsed
        RETURN
    ENDIF
    IF lOn
        IF ::Fwidth > ::collapsedWidth
            ::expandedWidth := ::Fwidth
        ENDIF
    ENDIF
    ::Fcollapsed := lOn
    ::setGeometry( ::Fx, ::Fy, IIF( lOn, ::collapsedWidth, ::expandedWidth ), ::Fheight )
    IF ::FonCollapsed != NIL
        Eval( ::FonCollapsed, lOn, ::Fwidth )
    ELSE
        parent := ::parent()
        IF parent != NIL .AND. parent:isDerivedFrom( "HTWidget" ) .AND. ::FisVisible
            parent:repaint()
        ENDIF
    ENDIF

RETURN

/* the items in the order of the cursor: the upper part, then the bottom one */
METHOD FUNCTION order() CLASS HTSideBar

    LOCAL aTop := {}, aBot := {}, a, n

    FOR EACH a IN ::FaItems
        IF a[ SB_BOTTOM ]
            AAdd( aBot, a:__enumIndex() )
        ELSE
            AAdd( aTop, a:__enumIndex() )
        ENDIF
    NEXT
    FOR EACH n IN aBot
        AAdd( aTop, n )
    NEXT

RETURN aTop

/* the entry shown on each row of the widget: -1 = the ≡ row, 0 = empty */
METHOD FUNCTION rows() CLASS HTSideBar

    LOCAL nH := Max( 1, ::Fheight ), aRow := Array( nH ), aTop := {}, aBot := {}, a, nUp, i, nPos

    AFill( aRow, 0 )
    aRow[ 1 ] := -1
    FOR EACH a IN ::FaItems
        IF a[ SB_BOTTOM ]
            AAdd( aBot, a:__enumIndex() )
        ELSE
            AAdd( aTop, a:__enumIndex() )
        ENDIF
    NEXT
    /* the bottom items on the last rows, as many as fit under at least one upper row */
    nUp := nH - 1 - Len( aBot )
    IF nUp < 1
        aBot := ASize( aBot, Max( 0, nH - 2 ) )
        nUp := nH - 1 - Len( aBot )
    ENDIF
    /* the cursor stays in sight in the upper part */
    nPos := hb_AScan( aTop, ::FnCursor,,, .T. )
    IF nPos > 0
        IF nPos < ::FnTop
            ::FnTop := nPos
        ELSEIF nPos > ::FnTop + nUp - 1
            ::FnTop := nPos - nUp + 1
        ENDIF
    ENDIF
    ::FnTop := Max( 1, Min( ::FnTop, Len( aTop ) - nUp + 1 ) )
    FOR i := 1 TO nUp
        IF ::FnTop + i - 1 <= Len( aTop )
            aRow[ 1 + i ] := aTop[ ::FnTop + i - 1 ]
        ENDIF
    NEXT
    FOR i := 1 TO Len( aBot )
        aRow[ nH - Len( aBot ) + i ] := aBot[ i ]
    NEXT

RETURN aRow

/** The entry on a row (0 based): an index into the items, -1 = the ≡ row, 0 = none */
METHOD FUNCTION itemAt( nRow ) CLASS HTSideBar

    LOCAL aRow := ::rows()

RETURN IIF( nRow >= 0 .AND. nRow < Len( aRow ), aRow[ nRow + 1 ], 0 )

/** What a row (0 based) shows, ::Fwidth cells */
METHOD FUNCTION rowText( nRow ) CLASS HTSideBar

    LOCAL n := ::itemAt( nRow ), nW := ::Fwidth, a, c, cIcon, nB

    IF n == -1
        c := "  " + ht_glyph( 0x2261, "=" ) + "  " + IIF( ::Fcollapsed, "", ::Ftitle )
    ELSEIF n == 0
        c := ""
    ELSE
        a := ::FaItems[ n ]
        IF a[ SB_KIND ] == "G"
            IF ::Fcollapsed .OR. Empty( a[ SB_TEXT ] )
                c := " " + Replicate( ht_glyph( 0x2500, "-" ), Max( 0, nW - 2 ) )
            ELSE
                c := " " + a[ SB_TEXT ]
            ENDIF
        ELSE
            cIcon := IIF( Empty( a[ SB_ICON ] ), Left( a[ SB_TEXT ], 1 ), a[ SB_ICON ] )
            c := IIF( n == ::FnCurrent, ht_glyph( 0x258E, ">" ), " " ) + " " + ht_cellPadR( cIcon, 2 ) + " "
            IF ! ::Fcollapsed
                c += a[ SB_TEXT ]
                IF ! Empty( a[ SB_BADGE ] )
                    nB := ht_strWidth( a[ SB_BADGE ] )
                    c := ht_cellPadR( ht_cellLeft( c, Max( SB_TEXTCOL, nW - nB - 2 ) ), Max( SB_TEXTCOL, nW - nB - 2 ) ) + ;
                         " " + a[ SB_BADGE ]
                ENDIF
            ENDIF
        ENDIF
    ENDIF

RETURN ht_cellPadR( ht_cellLeft( c, nW ), nW )

METHOD PROCEDURE moveCursor( nDir ) CLASS HTSideBar

    LOCAL aOrd := ::order(), nPos := hb_AScan( aOrd, ::FnCursor,,, .T. ), i, n

    FOR i := 1 TO Len( aOrd )
        nPos += nDir
        IF nPos < 1 .OR. nPos > Len( aOrd )
            RETURN
        ENDIF
        n := aOrd[ nPos ]
        IF ::FaItems[ n ][ SB_KIND ] == "I" .AND. ::FaItems[ n ][ SB_ENABLED ]
            ::FnCursor := n
            RETURN
        ENDIF
    NEXT

RETURN

METHOD PROCEDURE selectIndex( n ) CLASS HTSideBar
    IF n >= 1 .AND. n <= Len( ::FaItems ) .AND. ::FaItems[ n ][ SB_KIND ] == "I" .AND. ::FaItems[ n ][ SB_ENABLED ]
        ::FnCurrent := n
        ::FnCursor := n
        ::repaintSelf()
        IF ::FonSelected != NIL
            Eval( ::FonSelected, ::FaItems[ n ][ SB_ID ], n )
        ENDIF
    ENDIF
RETURN

METHOD FUNCTION handleKey( nKey ) CLASS HTSideBar

    LOCAL aOrd, nPos, i, n, c := Upper( ht_keyText( nKey ) )

    SWITCH nKey
    CASE K_UP
        ::moveCursor( -1 )
        EXIT
    CASE K_DOWN
        ::moveCursor( 1 )
        EXIT
    CASE K_HOME
        ::FnCursor := 0
        ::moveCursor( 1 )
        EXIT
    CASE K_END
        ::FnCursor := 0
        ::moveCursor( -1 )
        IF ::FnCursor == 0
            aOrd := ::order()
            ::FnCursor := ATail( aOrd )
            IF ! ::FaItems[ ::FnCursor ][ SB_ENABLED ]
                ::moveCursor( -1 )
            ENDIF
        ENDIF
        EXIT
    CASE K_ENTER
    CASE K_SPACE
        ::selectIndex( ::FnCursor )
        RETURN .T.
    CASE K_LEFT
        ::setCollapsed( .T. )
        RETURN .T.
    CASE K_RIGHT
        ::setCollapsed( .F. )
        RETURN .T.
    OTHERWISE
        IF Empty( c ) .OR. nKey < 32
            RETURN .F.
        ENDIF
        /* a letter: the next item whose text starts with it */
        aOrd := ::order()
        nPos := hb_AScan( aOrd, ::FnCursor,,, .T. )
        FOR i := 1 TO Len( aOrd )
            n := aOrd[ ( nPos + i - 1 ) % Len( aOrd ) + 1 ]
            IF ::FaItems[ n ][ SB_KIND ] == "I" .AND. ::FaItems[ n ][ SB_ENABLED ] .AND. ;
               Upper( Left( ::FaItems[ n ][ SB_TEXT ], 1 ) ) == c
                ::FnCursor := n
                EXIT
            ENDIF
        NEXT
    ENDSWITCH
    ::repaintSelf()

RETURN .T.

METHOD PROCEDURE keyEvent( keyEvent ) CLASS HTSideBar
    IF ::handleKey( keyEvent:key )
        keyEvent:accept()
    ENDIF
RETURN

METHOD PROCEDURE mouseEvent( eventMouse ) CLASS HTSideBar

    LOCAL n

    SWITCH eventMouse:nKey
    CASE K_LBUTTONDOWN
        n := ::itemAt( eventMouse:mouseRow )
        IF n == -1
            ::toggle()
        ELSEIF n > 0
            ::selectIndex( n )
        ENDIF
        EXIT
    CASE K_MWFORWARD
        ::moveCursor( -1 )
        ::repaintSelf()
        EXIT
    CASE K_MWBACKWARD
        ::moveCursor( 1 )
        ::repaintSelf()
        EXIT
    ENDSWITCH

RETURN

METHOD PROCEDURE paintEvent( event ) CLASS HTSideBar

    LOCAL aRow := ::rows(), i, n, cClr, lFoc := ::hasFocus()
    LOCAL cNorm := HTTheme():getColor( HT_CLR_MENU_ITEM )

    HB_SYMBOL_UNUSED( event )
    FOR i := 1 TO Len( aRow )
        n := aRow[ i ]
        cClr := cNorm
        DO CASE
        CASE n == -1
            cClr := HTTheme():getColor( HT_CLR_MENU_BAR )
        CASE n > 0 .AND. ::FaItems[ n ][ SB_KIND ] == "G"
            cClr := HTTheme():getColor( HT_CLR_MENU_HOTKEY )
        CASE n > 0 .AND. lFoc .AND. n == ::FnCursor
            cClr := HTTheme():getColor( HT_CLR_MENU_ITEM_SEL )
        CASE n > 0 .AND. n == ::FnCurrent
            cClr := HTTheme():getColor( HT_CLR_LIST_SEL_UNFOC )
        CASE n > 0 .AND. ! ::FaItems[ n ][ SB_ENABLED ]
            cClr := ht_sideBarDim( cNorm )
        ENDCASE
        DispOutAt( i - 1, 0, ::rowText( i - 1 ), cClr )
    NEXT

RETURN

METHOD PROCEDURE repaintSelf() CLASS HTSideBar

    LOCAL parent := ::parent()

    IF parent != NIL .AND. parent:isDerivedFrom( "HTWidget" ) .AND. ::FisVisible
        parent:repaintChild( self )
    ENDIF

RETURN

/* a disabled item: gray text on the item's background (dark gray on a light one) */
STATIC FUNCTION ht_sideBarDim( cClr )

    LOCAL cBg := Upper( StrTran( hb_TokenGet( hb_TokenGet( cClr, 1, "," ), 2, "/" ), "*", "" ) )

RETURN IIF( "+" $ cBg .OR. cBg == "W", "N+", "W" ) + "/" + IIF( Empty( cBg ), "N", cBg )
