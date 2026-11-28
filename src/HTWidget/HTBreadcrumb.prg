/** @class HTBreadcrumb
 * A path as parts to click: "D: > projekti > Harbour-CUI". A click (or
 * Enter on the part chosen with Left / Right) gives the path up to that
 * part to onSelected( cPath ). Too long: the first parts give way to "...".
 *
 *   setPath( cPath, [cSep] )  path(), parts(), pathAt( n ), selected(),
 *   setSelected( n ), partAt( nCol )
 * The separator is hb_ps() unless given ("/" for an FTP or LetoDB path);
 * a root (C:\, /, //server/share/) is the first part.
 * @extends HTWidget
 */

#include "hbtui.ch"
#include "inkey.ch"

CLASS HTBreadcrumb FROM HTWidget

PROTECTED:
    DATA Fpath      INIT ""
    DATA Fsep
    DATA FaParts    INIT {}         /* { cShown, cPathUpTo } */
    DATA Fsel       INIT 0
    DATA FaPos      INIT {}         /* { nFrom, nTo } of each part as painted, NIL = hidden */
    DATA FnWidth    INIT -1

    METHOD layout( nW )
    METHOD repaintSelf()

PUBLIC:
    METHOD new( parent )
    METHOD setPath( cPath, cSep )
    METHOD path()                   INLINE ::Fpath
    METHOD parts()
    METHOD partCount()              INLINE Len( ::FaParts )
    METHOD pathAt( n )              INLINE IIF( n >= 1 .AND. n <= Len( ::FaParts ), ::FaParts[ n ][ 2 ], "" )
    METHOD selected()               INLINE ::Fsel
    METHOD setSelected( n )
    METHOD partAt( nCol )
    METHOD text( nW )
    METHOD handleKey( nKey )
    METHOD paintEvent( event )
    METHOD keyEvent( keyEvent )
    METHOD mouseEvent( eventMouse )

    PROPERTY onSelected READWRITE   /* {| cPath, nPart | } */

ENDCLASS

METHOD new( parent ) CLASS HTBreadcrumb
    ::super:new( parent )
    ::setFocusPolicy( HT_FOCUS_STRONG )
    ::FisVisible := .T.
    ::Fheight := 1
    ::Fsep := hb_ps()
RETURN self

METHOD PROCEDURE setPath( cPath, cSep ) CLASS HTBreadcrumb

    LOCAL cRoot := "", cRest, c, cUpTo

    ::Fsep := hb_defaultValue( cSep, hb_ps() )
    ::Fpath := cPath
    ::FaParts := {}
    cRest := cPath
    DO CASE
    CASE Left( cRest, 2 ) == ::Fsep + ::Fsep          /* //server/share/ */
        c := hb_ATokens( SubStr( cRest, 3 ), ::Fsep )
        cRoot := ::Fsep + ::Fsep + c[ 1 ] + IIF( Len( c ) > 1, ::Fsep + c[ 2 ], "" ) + ::Fsep
        cRest := SubStr( cRest, Len( cRoot ) + 1 )
    CASE SubStr( cRest, 2, 1 ) == ":"                  /* C:\ */
        cRoot := Left( cRest, 2 ) + ::Fsep
        cRest := SubStr( cRest, 4 )
    CASE Left( cRest, 1 ) == ::Fsep
        cRoot := ::Fsep
        cRest := SubStr( cRest, 2 )
    ENDCASE
    cUpTo := cRoot
    IF ! Empty( cRoot )
        /* shown: "/" stays, "C:\" -> "C:", "//srv/share/" -> "//srv/share" */
        AAdd( ::FaParts, { IIF( cRoot == ::Fsep, cRoot, Left( cRoot, Len( cRoot ) - 1 ) ), cRoot } )
    ENDIF
    FOR EACH c IN hb_ATokens( cRest, ::Fsep )
        IF ! Empty( c )
            cUpTo += c + ::Fsep
            AAdd( ::FaParts, { c, cUpTo } )
        ENDIF
    NEXT
    ::Fsel := Len( ::FaParts )
    ::FnWidth := -1
    ::repaintSelf()

RETURN

METHOD FUNCTION parts() CLASS HTBreadcrumb

    LOCAL a := {}, x

    FOR EACH x IN ::FaParts
        AAdd( a, x[ 1 ] )
    NEXT

RETURN a

METHOD PROCEDURE setSelected( n ) CLASS HTBreadcrumb
    IF n >= 1 .AND. n <= Len( ::FaParts )
        ::Fsel := n
        ::repaintSelf()
    ENDIF
RETURN

/* the positions of the parts at width nW: from the last one back while they fit */
METHOD PROCEDURE layout( nW ) CLASS HTBreadcrumb

    LOCAL i, nCol, nLen, cSep := " " + ht_glyph( 0x203A, ">" ) + " ", nSep, nFirst := 1, nTotal := 0

    nSep := ht_strWidth( cSep )
    ::FaPos := Array( Len( ::FaParts ) )
    FOR i := Len( ::FaParts ) TO 1 STEP -1
        nLen := ht_strWidth( ::FaParts[ i ][ 1 ] ) + IIF( i < Len( ::FaParts ), nSep, 0 )
        IF nTotal + nLen > nW - IIF( i > 1, 4, 0 ) .AND. i < Len( ::FaParts )
            nFirst := i + 1
            EXIT
        ENDIF
        nTotal += nLen
    NEXT
    nCol := IIF( nFirst > 1, 4, 0 )                  /* "... " */
    FOR i := nFirst TO Len( ::FaParts )
        nLen := ht_strWidth( ::FaParts[ i ][ 1 ] )
        ::FaPos[ i ] := { nCol, nCol + nLen - 1 }
        nCol += nLen + nSep
    NEXT
    ::FnWidth := nW

RETURN

/* what is painted at width nW */
METHOD FUNCTION text( nW ) CLASS HTBreadcrumb

    LOCAL c := "", i, cSep := " " + ht_glyph( 0x203A, ">" ) + " "

    ::layout( nW )
    FOR i := 1 TO Len( ::FaParts )
        IF ::FaPos[ i ] != NIL
            c += IIF( Empty( c ), IIF( i > 1, PadR( ht_glyph( 0x2026, "..." ), 4 ), "" ), cSep ) + ::FaParts[ i ][ 1 ]
        ENDIF
    NEXT

RETURN c

/* the part painted at a column, 0 = none */
METHOD FUNCTION partAt( nCol ) CLASS HTBreadcrumb

    LOCAL i

    IF ::FnWidth < 0
        ::layout( ::Fwidth )
    ENDIF
    FOR i := 1 TO Len( ::FaPos )
        IF ::FaPos[ i ] != NIL .AND. nCol >= ::FaPos[ i ][ 1 ] .AND. nCol <= ::FaPos[ i ][ 2 ]
            RETURN i
        ENDIF
    NEXT

RETURN 0

METHOD FUNCTION handleKey( nKey ) CLASS HTBreadcrumb

    SWITCH nKey
    CASE K_LEFT  ; ::setSelected( Max( 1, ::Fsel - 1 ) ) ; RETURN .T.
    CASE K_RIGHT ; ::setSelected( Min( Len( ::FaParts ), ::Fsel + 1 ) ) ; RETURN .T.
    CASE K_HOME  ; ::setSelected( 1 ) ; RETURN .T.
    CASE K_END   ; ::setSelected( Len( ::FaParts ) ) ; RETURN .T.
    CASE K_BS
        IF Len( ::FaParts ) > 1 .AND. ::FonSelected != NIL
            Eval( ::FonSelected, ::FaParts[ Len( ::FaParts ) - 1 ][ 2 ], Len( ::FaParts ) - 1 )
        ENDIF
        RETURN .T.
    CASE K_ENTER
    CASE K_SPACE
        IF ::Fsel > 0 .AND. ::FonSelected != NIL
            Eval( ::FonSelected, ::FaParts[ ::Fsel ][ 2 ], ::Fsel )
        ENDIF
        RETURN .T.
    ENDSWITCH

RETURN .F.

METHOD PROCEDURE keyEvent( keyEvent ) CLASS HTBreadcrumb
    IF ::handleKey( keyEvent:key )
        keyEvent:accept()
    ENDIF
RETURN

METHOD PROCEDURE mouseEvent( eventMouse ) CLASS HTBreadcrumb

    LOCAL n

    IF eventMouse:nKey == K_LBUTTONDOWN
        n := ::partAt( eventMouse:mouseCol )
        IF n > 0
            ::Fsel := n
            ::repaintSelf()
            IF ::FonSelected != NIL
                Eval( ::FonSelected, ::FaParts[ n ][ 2 ], n )
            ENDIF
        ENDIF
    ENDIF

RETURN

METHOD PROCEDURE paintEvent( event ) CLASS HTBreadcrumb

    LOCAL nW := MaxCol() + 1, c := ::text( nW ), i, lFoc := ::hasFocus()
    LOCAL cWin := HTTheme():getColor( HT_CLR_WINDOW ), cPart := HTTheme():getColor( HT_CLR_LABEL )

    HB_SYMBOL_UNUSED( event )
    DispOutAt( 0, 0, ht_cellPadR( ht_cellLeft( c, nW ), nW ), cWin )
    FOR i := 1 TO Len( ::FaParts )
        IF ::FaPos[ i ] != NIL .AND. ::FaPos[ i ][ 1 ] < nW
            DispOutAt( 0, ::FaPos[ i ][ 1 ], ht_cellLeft( ::FaParts[ i ][ 1 ], nW - ::FaPos[ i ][ 1 ] ), ;
                       IIF( lFoc .AND. i == ::Fsel, HTTheme():getColor( HT_CLR_LIST_SELECTED ), ;
                       cPart ) )
        ENDIF
    NEXT

RETURN

METHOD PROCEDURE repaintSelf() CLASS HTBreadcrumb

    LOCAL parent := ::parent()

    IF parent != NIL .AND. parent:isDerivedFrom( "HTWidget" ) .AND. ::FisVisible
        parent:repaintChild( self )
    ENDIF

RETURN
