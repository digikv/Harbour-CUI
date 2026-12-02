/** @class HTImage
 * A picture (RGB pixels) on the widget's cells: a child window of the GT
 * window draws it (src/HTWindow/ht_image.c: gtwvt on Windows, gtxwc on X11).
 * @extends HTWidget
 *
 * The pixels come from the program: setImage( cRGB, nW, nH ) (3 bytes R, G, B
 * per pixel, rows top down), or setSource( bSource ): bSource( nPixW, nPixH )
 * returns the pixels for exactly the widget's size, called again when the
 * size changes or after refresh() - e.g. a chart of hbplot:
 *
 *   oImg := HTImage():new( win )
 *   oImg:move( 2, 1 ) ; oImg:resize( 60, 18 )
 *   oImg:setSource( {| nW, nH | HP_RGB( oChart, nW, nH ) } )
 *
 * Where the GT has no window (gttrm, gtnul) the widget shows fallbackText.
 * The picture stays above the text: a window of the program opened over it
 * does not cover it (hideImage() / showImage()); hiding or closing its window
 * removes it. On Linux the program links -lX11 (gtxwc programs have it).
 */

#include "hbtui.ch"

STATIC s_nNextId := 0

CLASS HTImage FROM HTWidget

PROTECTED:

    DATA FnId INIT 0
    DATA FcRGB INIT ""
    DATA FnW INIT 0
    DATA FnH INIT 0
    DATA FbSource
    DATA FlDirty INIT .T.
    DATA FlHidden INIT .F.

PUBLIC:

    CONSTRUCTOR new( parent )

    METHOD paintEvent( paintEvent )
    METHOD hideEvent( hideEvent )
    METHOD destroy()
    METHOD setImage( cRGB, nW, nH )
    METHOD setSource( bSource )
    METHOD refresh()
    METHOD hideImage()
    METHOD showImage()
    METHOD imageSize() INLINE { ::FnW, ::FnH }
    METHOD imageId() INLINE ::FnId
    METHOD isShown() INLINE ! ::FlHidden .AND. ::FnId > 0 .AND. ! Empty( ::FcRGB )

    PROPERTY fallbackText READWRITE INIT "[picture]"   /* shown where the GT has no window */

ENDCLASS

/** Creates a picture widget (20 x 6) with optional parent. */
METHOD new( parent ) CLASS HTImage

    IF parent != NIL
        ::super:new( parent )
    ELSE
        ::super:new()
    ENDIF

    ::setFocusPolicy( HT_FOCUS_NONE )
    ::FisVisible := .T.
    ::Fwidth := 20
    ::Fheight := 6
    ::FnId := ( s_nNextId % 64 ) + 1
    s_nNextId++

RETURN self

/** Fixed pixels: cRGB = nW * nH * 3 bytes; shown at the widget's top left. */
METHOD PROCEDURE setImage( cRGB, nW, nH ) CLASS HTImage

    ::FbSource := NIL
    IF HB_ISSTRING( cRGB ) .AND. HB_ISNUMERIC( nW ) .AND. HB_ISNUMERIC( nH ) .AND. ;
       nW > 0 .AND. nH > 0 .AND. hb_BLen( cRGB ) >= nW * nH * 3
        ::FcRGB := cRGB
        ::FnW := nW
        ::FnH := nH
    ELSE
        ::FcRGB := ""
        ::FnW := ::FnH := 0
    ENDIF
    ::FlDirty := .F.
    ht_chartRepaint( self )

RETURN

/** bSource( nPixW, nPixH ) -> cRGB for the widget's size in pixels. */
METHOD PROCEDURE setSource( bSource ) CLASS HTImage

    ::FbSource := IIF( HB_ISEVALITEM( bSource ), bSource, NIL )
    ::FlDirty := .T.
    ht_chartRepaint( self )

RETURN

/** The source is asked again (new data) on the next paint. */
METHOD PROCEDURE refresh() CLASS HTImage

    ::FlDirty := .T.
    ht_chartRepaint( self )

RETURN

/** Removes the picture from the screen until showImage() (e.g. a window over it). */
METHOD PROCEDURE hideImage() CLASS HTImage

    ::FlHidden := .T.
    ht_imageHide( ::FnId )

RETURN

METHOD PROCEDURE showImage() CLASS HTImage

    ::FlHidden := .F.
    ht_chartRepaint( self )

RETURN

METHOD PROCEDURE hideEvent( hideEvent ) CLASS HTImage

    ht_imageHide( ::FnId )
    ::super:hideEvent( hideEvent )

RETURN

METHOD PROCEDURE destroy() CLASS HTImage

    ht_imageHide( ::FnId )
    ::super:destroy()

RETURN

/** Clears the cells; puts the picture over them (or the fallback text). */
METHOD PROCEDURE paintEvent( paintEvent ) CLASS HTImage

    LOCAL nRows := MaxRow() + 1
    LOCAL nCols := MaxCol() + 1
    LOCAL cColor := HTTheme():getColor( HT_CLR_WINDOW )
    LOCAL aCell, nPW, nPH, cRGB, nRow

    HB_SYMBOL_UNUSED( paintEvent )

    FOR nRow := 0 TO nRows - 1
        DispOutAt( nRow, 0, Space( nCols ), cColor )
    NEXT
    IF ::FlHidden
        RETURN
    ENDIF
    IF ! ht_imageAvailable()
        DispOutAt( Int( ( nRows - 1 ) / 2 ), Max( 0, Int( ( nCols - ht_strWidth( ::FfallbackText ) ) / 2 ) ), ;
                   ::FfallbackText, cColor )
        RETURN
    ENDIF
    aCell := ht_cellSize()
    nPW := nCols * aCell[ 1 ]
    nPH := nRows * aCell[ 2 ]
    IF ::FbSource != NIL .AND. nPW > 0 .AND. nPH > 0 .AND. ( ::FlDirty .OR. nPW != ::FnW .OR. nPH != ::FnH )
        cRGB := Eval( ::FbSource, nPW, nPH )
        IF HB_ISSTRING( cRGB ) .AND. hb_BLen( cRGB ) >= nPW * nPH * 3
            ::FcRGB := cRGB
            ::FnW := nPW
            ::FnH := nPH
        ELSE
            ::FcRGB := ""
        ENDIF
        ::FlDirty := .F.
    ENDIF
    IF Empty( ::FcRGB )
        ht_imageHide( ::FnId )
    ELSE
        ht_imageShow( ::FnId, ::FcRGB, ::FnW, ::FnH, ht_absRow( 0 ), ht_absCol( 0 ) )
    ENDIF

RETURN

/** Removes the pictures of every HTImage under oWidget (its window minimized);
 * they come back when their window paints again. */
FUNCTION ht_imageHideTree( oWidget )

    LOCAL child

    IF HB_ISOBJECT( oWidget )
        FOR EACH child IN oWidget:children
            IF child:isDerivedFrom( "HTImage" )
                ht_imageHide( child:imageId() )
            ELSEIF child:isDerivedFrom( "HTWidget" )
                ht_imageHideTree( child )
            ENDIF
        NEXT
    ENDIF

RETURN NIL
