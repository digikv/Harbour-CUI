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
 * Or a picture file: loadFile( cFile ) (JPG, PNG, BMP, GIF, TGA, PSD, PNM,
 * decoded once by src/HTWindow/ht_imgfile.c - stb_image, every platform) or
 * setImageData( cBytes ) (the file's bytes, e.g. a memo field); it is scaled
 * to the widget on each size: setScaleMode( HT_IMAGE_FIT ) (default: whole
 * picture, aspect kept, the rest in the window's background), HT_IMAGE_STRETCH,
 * HT_IMAGE_FILL (aspect kept, cropped), HT_IMAGE_FITDOWN (fit, never enlarged).
 *
 * Where the GT has no window (gttrm, gtnul) the widget shows fallbackText.
 * The picture stays above the text: a window of the program opened over it
 * does not cover it (hideImage() / showImage()); hiding or closing its window
 * removes it. On Linux the program links -lX11 (gtxwc programs have it).
 */

#include "hbtui.ch"
#include "hbgtinfo.ch"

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
    DATA FcPic INIT ""          /* decoded picture file: RGB, FnPicW x FnPicH */
    DATA FnPicW INIT 0
    DATA FnPicH INIT 0
    DATA FnScale INIT HT_IMAGE_FIT
    DATA FnVersion INIT 0       /* +1 whenever the pixels may change (GUI backends re-upload) */

PUBLIC:

    CONSTRUCTOR new( parent )

    METHOD paintEvent( paintEvent )
    METHOD hideEvent( hideEvent )
    METHOD destroy()
    METHOD setImage( cRGB, nW, nH )
    METHOD setSource( bSource )
    METHOD loadFile( cFile )
    METHOD setImageData( cBytes )
    METHOD setScaleMode( nMode )
    METHOD scaleMode() INLINE ::FnScale
    METHOD pictureSize() INLINE { ::FnPicW, ::FnPicH }
    METHOD pixels( nPW, nPH )
    METHOD version() INLINE ::FnVersion
    METHOD isHidden() INLINE ::FlHidden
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
    ::FnVersion++
    ::FlDirty := .F.
    ht_chartRepaint( self )

RETURN

/** A picture file (JPG, PNG, BMP, GIF, TGA, PSD, PNM): .F. when it cannot be
 * read or is not a picture (the widget is then empty). */
METHOD FUNCTION loadFile( cFile ) CLASS HTImage

    LOCAL cBytes := ""

    IF HB_ISSTRING( cFile ) .AND. ! Empty( cFile ) .AND. hb_FileExists( cFile )
        cBytes := hb_MemoRead( cFile )
    ENDIF

RETURN ::setImageData( cBytes )

/** The bytes of a picture file (a memo field, a download): .F. when they are
 * not a picture. Scaled to the widget by scaleMode() on every size. */
METHOD FUNCTION setImageData( cBytes ) CLASS HTImage

    LOCAL aPic := IIF( HB_ISSTRING( cBytes ) .AND. hb_BLen( cBytes ) > 0, ;
                       ht_imageDecode( cBytes, ht_imageBackRGB() ), NIL )

    IF HB_ISARRAY( aPic )
        ::FcPic := aPic[ 1 ]
        ::FnPicW := aPic[ 2 ]
        ::FnPicH := aPic[ 3 ]
        ::setSource( {| nW, nH | ht_imageScale( ::FcPic, ::FnPicW, ::FnPicH, nW, nH, ;
                                                ::FnScale, ht_imageBackRGB() ) } )
        RETURN .T.
    ENDIF
    ::FcPic := ""
    ::FnPicW := ::FnPicH := 0
    ::setImage( "", 0, 0 )

RETURN .F.

/** HT_IMAGE_FIT / HT_IMAGE_STRETCH / HT_IMAGE_FILL / HT_IMAGE_FITDOWN */
METHOD PROCEDURE setScaleMode( nMode ) CLASS HTImage

    IF HB_ISNUMERIC( nMode ) .AND. nMode >= HT_IMAGE_FIT .AND. nMode <= HT_IMAGE_FITDOWN .AND. nMode != ::FnScale
        ::FnScale := nMode
        IF ! Empty( ::FcPic )
            ::refresh()
        ENDIF
    ENDIF

RETURN

/** bSource( nPixW, nPixH ) -> cRGB for the widget's size in pixels. */
METHOD PROCEDURE setSource( bSource ) CLASS HTImage

    ::FbSource := IIF( HB_ISEVALITEM( bSource ), bSource, NIL )
    ::FnVersion++
    ::FlDirty := .T.
    ht_chartRepaint( self )

RETURN

/** The source is asked again (new data) on the next paint. */
METHOD PROCEDURE refresh() CLASS HTImage

    ::FnVersion++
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
    LOCAL aCell, nPW, nPH, nRow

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
    ::pixels( nPW, nPH )
    IF Empty( ::FcRGB )
        ht_imageHide( ::FnId )
    ELSE
        ht_imageShow( ::FnId, ::FcRGB, ::FnW, ::FnH, ht_absRow( 0 ), ht_absCol( 0 ) )
    ENDIF

RETURN

/** The pixels for nPW x nPH: { cRGB, nW, nH } - the source asked only when the
 * size or the data changed; setImage() pixels as they are. A GUI backend draws
 * them itself (Harbour-GUI: a texture, re-uploaded when version() changes). */
METHOD FUNCTION pixels( nPW, nPH ) CLASS HTImage

    LOCAL cRGB

    IF ::FbSource != NIL .AND. HB_ISNUMERIC( nPW ) .AND. HB_ISNUMERIC( nPH ) .AND. nPW > 0 .AND. nPH > 0 .AND. ;
       ( ::FlDirty .OR. nPW != ::FnW .OR. nPH != ::FnH )
        nPW := Int( nPW )
        nPH := Int( nPH )
        cRGB := Eval( ::FbSource, nPW, nPH )
        IF HB_ISSTRING( cRGB ) .AND. hb_BLen( cRGB ) >= nPW * nPH * 3
            ::FcRGB := cRGB
        ELSE
            ::FcRGB := ""
        ENDIF
        ::FnW := nPW
        ::FnH := nPH
        ::FlDirty := .F.
        ::FnVersion++
    ENDIF

RETURN { ::FcRGB, ::FnW, ::FnH }

/** The window background of the theme as 0xRRGGBB, for the margins of a
 * fitted picture and transparent pixels: the GT palette (gtwvt, gtxwc), else
 * the theme's own palette (Harbour-GUI draws with it); white without either. */
FUNCTION ht_imageBackRGB()

    LOCAL aPal := hb_gtInfo( HB_GTI_PALETTE )
    LOCAL nAttr := cui_ColorToN( HTTheme():getColor( HT_CLR_WINDOW ) )
    LOCAL nBg := Int( nAttr / 16 ) % 16
    LOCAL nRef

    IF ! HB_ISARRAY( aPal ) .OR. Len( aPal ) < 16
        aPal := HTTheme():palette()
    ENDIF
    IF HB_ISARRAY( aPal ) .AND. Len( aPal ) >= nBg + 1 .AND. HB_ISNUMERIC( aPal[ nBg + 1 ] )
        nRef := aPal[ nBg + 1 ]       /* COLORREF 0x00BBGGRR */
        RETURN hb_bitShift( hb_bitAnd( nRef, 0xFF ), 16 ) + hb_bitAnd( nRef, 0xFF00 ) + ;
               hb_bitShift( hb_bitAnd( nRef, 0xFF0000 ), -16 )
    ENDIF

RETURN 0xFFFFFF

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

/** Puts the pictures of every HTImage under oWidget where their widgets are now
 * (the window was dragged or moved: the screen image moved, nothing painted). */
FUNCTION ht_imageMoveTree( oWidget )

    LOCAL child

    IF HB_ISOBJECT( oWidget )
        FOR EACH child IN oWidget:children
            IF child:isDerivedFrom( "HTImage" )
                IF ! child:isHidden() .AND. child:isVisible
                    ht_chartRepaint( child )
                ENDIF
            ELSEIF child:isDerivedFrom( "HTWidget" )
                ht_imageMoveTree( child )
            ENDIF
        NEXT
    ENDIF

RETURN NIL
