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
 * A picture file can be looked at closer: setZoom( nZoom ) (view pixels per
 * picture pixel, 1 = actual size, 0 = back to the scale mode), zoomIn() /
 * zoomOut() (by 1.25, through 100%; out past the fitted size = the scale mode
 * again), pan( nDX, nDY ) in view pixels, rotate( 1 / -1 ) a quarter right /
 * left, flip( lVertical ). setInteractive( .T. ): the wheel zooms at the mouse,
 * a drag moves a zoomed picture, a double click switches fit / 100% at that
 * point; handleKey( nKey ) gives the keys + - / * arrows R L H V to a window's
 * onKey bindings. onViewChanged( self ) after each change (a status line).
 *
 * Where the GT has no window (gttrm, gtnul) the widget shows fallbackText.
 * The picture stays above the text: a window of the program opened over it
 * does not cover it (hideImage() / showImage()); hiding or closing its window
 * removes it. On Linux the program links -lX11 (gtxwc programs have it).
 */

#include "hbtui.ch"
#include "hbgtinfo.ch"
#include "inkey.ch"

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
    DATA FnZoom INIT 0          /* 0 = by FnScale, else view pixels per picture pixel */
    DATA FnCX INIT 0            /* the picture point in the middle of the view (zoomed) */
    DATA FnCY INIT 0
    DATA FlDrag INIT .F.
    DATA FnDragRow INIT 0
    DATA FnDragCol INIT 0

    METHOD render( nW, nH )
    METHOD clampCenter( nVW, nVH )
    METHOD viewChanged()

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
    METHOD setZoom( nZoom, nAtX, nAtY )
    METHOD zoom()
    METHOD isZoomed() INLINE ::FnZoom > 0
    METHOD zoomIn( nAtX, nAtY )
    METHOD zoomOut( nAtX, nAtY )
    METHOD pan( nDX, nDY )
    METHOD canPan()
    METHOD center() INLINE { ::FnCX, ::FnCY }
    METHOD rotate( nQuarters )
    METHOD flip( lVertical )
    METHOD viewSize()
    METHOD handleKey( nKey )
    METHOD mouseEvent( eventMouse )
    METHOD mouseDragWanted() INLINE ::FlDrag
    METHOD setInteractive( lOn )
    METHOD version() INLINE ::FnVersion
    METHOD isHidden() INLINE ::FlHidden
    METHOD refresh()
    METHOD hideImage()
    METHOD showImage()
    METHOD imageSize() INLINE { ::FnW, ::FnH }
    METHOD imageId() INLINE ::FnId
    METHOD isShown() INLINE ! ::FlHidden .AND. ::FnId > 0 .AND. ! Empty( ::FcRGB )

    PROPERTY fallbackText READWRITE INIT "[picture]"   /* shown where the GT has no window */
    PROPERTY interactive WRITE setInteractive INIT .F. /* wheel zoom, drag, double click */
    PROPERTY onViewChanged READWRITE                   /* {| oImg | ... } zoom / pan / turn */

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
        ::FnZoom := 0
        ::FnCX := ::FnPicW / 2
        ::FnCY := ::FnPicH / 2
        ::setSource( {| nW, nH | ::render( nW, nH ) } )
        ::viewChanged()
        RETURN .T.
    ENDIF
    ::FcPic := ""
    ::FnPicW := ::FnPicH := 0
    ::FnZoom := 0
    ::setImage( "", 0, 0 )
    ::viewChanged()

RETURN .F.

/** HT_IMAGE_FIT / HT_IMAGE_STRETCH / HT_IMAGE_FILL / HT_IMAGE_FITDOWN */
METHOD PROCEDURE setScaleMode( nMode ) CLASS HTImage

    IF HB_ISNUMERIC( nMode ) .AND. nMode >= HT_IMAGE_FIT .AND. nMode <= HT_IMAGE_FITDOWN .AND. ;
       ( nMode != ::FnScale .OR. ::FnZoom > 0 )
        ::FnScale := nMode
        ::FnZoom := 0                /* the scale mode instead of a zoom */
        IF ! Empty( ::FcPic )
            ::refresh()
        ENDIF
        ::viewChanged()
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

/* the pixels of a picture file for nW x nH: by the scale mode, or zoomed */
METHOD FUNCTION render( nW, nH ) CLASS HTImage

    IF ::FnZoom > 0
        ::clampCenter( nW, nH )
        RETURN ht_imageView( ::FcPic, ::FnPicW, ::FnPicH, nW, nH, ::FnZoom, ::FnCX, ::FnCY, ht_imageBackRGB() )
    ENDIF

RETURN ht_imageScale( ::FcPic, ::FnPicW, ::FnPicH, nW, nH, ::FnScale, ht_imageBackRGB() )

/* a zoomed picture smaller than the view stays in its middle; a larger one
   does not leave an empty edge */
METHOD PROCEDURE clampCenter( nVW, nVH ) CLASS HTImage

    LOCAL nHalf

    IF ::FnZoom <= 0
        RETURN
    ENDIF
    nHalf := nVW / ( 2 * ::FnZoom )
    ::FnCX := IIF( ::FnPicW <= 2 * nHalf, ::FnPicW / 2, Max( nHalf, Min( ::FnPicW - nHalf, ::FnCX ) ) )
    nHalf := nVH / ( 2 * ::FnZoom )
    ::FnCY := IIF( ::FnPicH <= 2 * nHalf, ::FnPicH / 2, Max( nHalf, Min( ::FnPicH - nHalf, ::FnCY ) ) )

RETURN

METHOD PROCEDURE viewChanged() CLASS HTImage

    IF HB_ISEVALITEM( ::FonViewChanged )
        Eval( ::FonViewChanged, self )
    ENDIF

RETURN

/** The view in pixels: { nW, nH } (cells x cell size; 8 x 16 a cell without a GT window). */
METHOD FUNCTION viewSize() CLASS HTImage

    LOCAL aCell := ht_cellSize()

    IF aCell[ 1 ] <= 0 .OR. aCell[ 2 ] <= 0
        aCell := { 8, 16 }
    ENDIF

RETURN { ::Fwidth * aCell[ 1 ], ::Fheight * aCell[ 2 ] }

/** The zoom shown now: view pixels per picture pixel (also in a scale mode;
 * stretched = the smaller of the two directions). 0 without a picture file. */
METHOD FUNCTION zoom() CLASS HTImage

    LOCAL aV, nFit

    IF ::FnZoom > 0 .OR. ::FnPicW <= 0
        RETURN ::FnZoom
    ENDIF
    aV := ::viewSize()
    nFit := Min( aV[ 1 ] / ::FnPicW, aV[ 2 ] / ::FnPicH )
    SWITCH ::FnScale
    CASE HT_IMAGE_FILL
        RETURN Max( aV[ 1 ] / ::FnPicW, aV[ 2 ] / ::FnPicH )
    CASE HT_IMAGE_FITDOWN
        RETURN Min( nFit, 1 )
    ENDSWITCH

RETURN nFit

/** nZoom view pixels per picture pixel (1 = actual size; 0.01 .. 64), the
 * view point nAtX, nAtY (default its middle) keeping its picture point;
 * 0 = the scale mode again (the whole picture by scaleMode()). */
METHOD PROCEDURE setZoom( nZoom, nAtX, nAtY ) CLASS HTImage

    LOCAL aV, nOld, nPX, nPY

    IF ::FnPicW <= 0 .OR. ! HB_ISNUMERIC( nZoom )
        RETURN
    ENDIF
    IF nZoom <= 0
        ::FnZoom := 0
        ::FnCX := ::FnPicW / 2
        ::FnCY := ::FnPicH / 2
    ELSE
        aV := ::viewSize()
        hb_default( @nAtX, aV[ 1 ] / 2 )
        hb_default( @nAtY, aV[ 2 ] / 2 )
        nOld := ::zoom()
        IF ::FnZoom <= 0
            ::FnCX := ::FnPicW / 2
            ::FnCY := ::FnPicH / 2
        ENDIF
        nPX := ::FnCX + ( nAtX - aV[ 1 ] / 2 ) / nOld        /* the picture point under nAt */
        nPY := ::FnCY + ( nAtY - aV[ 2 ] / 2 ) / nOld
        ::FnZoom := Max( 0.01, Min( 64, nZoom ) )
        ::FnCX := nPX - ( nAtX - aV[ 1 ] / 2 ) / ::FnZoom
        ::FnCY := nPY - ( nAtY - aV[ 2 ] / 2 ) / ::FnZoom
        ::clampCenter( aV[ 1 ], aV[ 2 ] )
    ENDIF
    ::refresh()
    ::viewChanged()

RETURN

/** 1.25 times closer (stops at 100% on the way) at view point nAtX, nAtY. */
METHOD PROCEDURE zoomIn( nAtX, nAtY ) CLASS HTImage

    LOCAL nZ := ::zoom()
    LOCAL nNew := nZ * 1.25

    IF nZ <= 0
        RETURN
    ENDIF
    IF nZ < 0.999 .AND. nNew > 1.001
        nNew := 1
    ENDIF
    ::setZoom( nNew, nAtX, nAtY )

RETURN

/** 1.25 times farther; going below the scale mode's size it is the scale mode again. */
METHOD PROCEDURE zoomOut( nAtX, nAtY ) CLASS HTImage

    LOCAL nZ := ::zoom()
    LOCAL nNew := nZ / 1.25
    LOCAL nZoom := ::FnZoom
    LOCAL nFit

    IF nZ <= 0 .OR. nZoom <= 0
        RETURN
    ENDIF
    IF nZ > 1.001 .AND. nNew < 0.999
        nNew := 1
    ENDIF
    ::FnZoom := 0                    /* the size of the scale mode */
    nFit := ::zoom()
    IF nZ > nFit + 0.0001 .AND. nNew <= nFit + 0.0001
        ::FnZoom := nZoom
        ::setZoom( 0 )
    ELSE
        ::FnZoom := nZoom
        ::setZoom( nNew, nAtX, nAtY )
    ENDIF

RETURN

/** .T. when the zoomed picture is larger than the view (there is something to move to). */
METHOD FUNCTION canPan() CLASS HTImage

    LOCAL aV

    IF ::FnZoom <= 0
        RETURN .F.
    ENDIF
    aV := ::viewSize()

RETURN ::FnPicW * ::FnZoom > aV[ 1 ] .OR. ::FnPicH * ::FnZoom > aV[ 2 ]

/** Moves a zoomed picture by nDX, nDY view pixels (right / down = positive). */
METHOD PROCEDURE pan( nDX, nDY ) CLASS HTImage

    LOCAL aV, nCX := ::FnCX, nCY := ::FnCY

    IF ::FnZoom <= 0
        RETURN
    ENDIF
    aV := ::viewSize()
    ::FnCX -= hb_defaultValue( nDX, 0 ) / ::FnZoom
    ::FnCY -= hb_defaultValue( nDY, 0 ) / ::FnZoom
    ::clampCenter( aV[ 1 ], aV[ 2 ] )
    IF nCX != ::FnCX .OR. nCY != ::FnCY
        ::refresh()
        ::viewChanged()
    ENDIF

RETURN

/** Turns the picture file a quarter right (1, clockwise), left (-1) or half (2). */
METHOD PROCEDURE rotate( nQuarters ) CLASS HTImage

    LOCAL a, nOp := ( ( hb_defaultValue( nQuarters, 1 ) % 4 ) + 4 ) % 4

    IF nOp == 0 .OR. Empty( ::FcPic )
        RETURN
    ENDIF
    a := ht_imageTransform( ::FcPic, ::FnPicW, ::FnPicH, nOp )
    IF HB_ISARRAY( a )
        ::FcPic := a[ 1 ]
        ::FnPicW := a[ 2 ]
        ::FnPicH := a[ 3 ]
        ::FnCX := ::FnPicW / 2
        ::FnCY := ::FnPicH / 2
        ::refresh()
        ::viewChanged()
    ENDIF

RETURN

/** Mirrors the picture file left - right, or top - bottom with lVertical. */
METHOD PROCEDURE flip( lVertical ) CLASS HTImage

    LOCAL a

    IF Empty( ::FcPic )
        RETURN
    ENDIF
    a := ht_imageTransform( ::FcPic, ::FnPicW, ::FnPicH, IIF( hb_defaultValue( lVertical, .F. ), 5, 4 ) )
    IF HB_ISARRAY( a )
        ::FcPic := a[ 1 ]
        IF hb_defaultValue( lVertical, .F. )
            ::FnCY := ::FnPicH - ::FnCY    /* the same part stays in view */
        ELSE
            ::FnCX := ::FnPicW - ::FnCX
        ENDIF
        ::refresh()
        ::viewChanged()
    ENDIF

RETURN

/** The viewer keys, for a window's onKey bindings: + - (zoom), / (100%),
 * * (the scale mode), arrows (move a zoomed picture by an eighth of the view),
 * R L (turn right / left), H V (mirror / flip). .T. when the key was one. */
METHOD FUNCTION handleKey( nKey ) CLASS HTImage

    LOCAL aV := ::viewSize()

    SWITCH nKey
    CASE Asc( "+" )
    CASE Asc( "=" )
        ::zoomIn()
        EXIT
    CASE Asc( "-" )
        ::zoomOut()
        EXIT
    CASE Asc( "/" )
        ::setZoom( 1 )
        EXIT
    CASE Asc( "*" )
        ::setZoom( 0 )
        EXIT
    CASE K_LEFT
        ::pan( Int( aV[ 1 ] / 8 ), 0 )
        EXIT
    CASE K_RIGHT
        ::pan( -Int( aV[ 1 ] / 8 ), 0 )
        EXIT
    CASE K_UP
        ::pan( 0, Int( aV[ 2 ] / 8 ) )
        EXIT
    CASE K_DOWN
        ::pan( 0, -Int( aV[ 2 ] / 8 ) )
        EXIT
    CASE Asc( "r" )
    CASE Asc( "R" )
        ::rotate( 1 )
        EXIT
    CASE Asc( "l" )
    CASE Asc( "L" )
        ::rotate( -1 )
        EXIT
    CASE Asc( "h" )
    CASE Asc( "H" )
        ::flip( .F. )
        EXIT
    CASE Asc( "v" )
    CASE Asc( "V" )
        ::flip( .T. )
        EXIT
    OTHERWISE
        RETURN .F.
    ENDSWITCH

RETURN .T.

/** With interactive: the wheel zooms at the mouse, the left button drags a
 * zoomed picture, a double click switches the scale mode / 100% there. */
METHOD PROCEDURE mouseEvent( eventMouse ) CLASS HTImage

    LOCAL aCell, nX, nY

    IF ! ::Finteractive .OR. Empty( ::FcPic )
        ::FlDrag := .F.
        RETURN
    ENDIF
    aCell := ht_cellSize()
    IF aCell[ 1 ] <= 0 .OR. aCell[ 2 ] <= 0
        aCell := { 8, 16 }
    ENDIF
    nX := eventMouse:mouseCol * aCell[ 1 ] + aCell[ 1 ] / 2
    nY := eventMouse:mouseRow * aCell[ 2 ] + aCell[ 2 ] / 2

    SWITCH eventMouse:nKey
    CASE K_MWFORWARD
        ::zoomIn( nX, nY )
        EXIT
    CASE K_MWBACKWARD
        ::zoomOut( nX, nY )
        EXIT
    CASE K_LDBLCLK
        ::setZoom( IIF( ::FnZoom > 0, 0, 1 ), nX, nY )
        EXIT
    CASE K_LBUTTONDOWN
        ::FlDrag := ::canPan()
        ::FnDragRow := eventMouse:mouseRow
        ::FnDragCol := eventMouse:mouseCol
        EXIT
    CASE K_MOUSEMOVE
        IF ::FlDrag
            ::pan( ( eventMouse:mouseCol - ::FnDragCol ) * aCell[ 1 ], ( eventMouse:mouseRow - ::FnDragRow ) * aCell[ 2 ] )
            ::FnDragRow := eventMouse:mouseRow
            ::FnDragCol := eventMouse:mouseCol
        ENDIF
        EXIT
    CASE K_LBUTTONUP
    CASE K_RBUTTONUP
        ::FlDrag := .F.
        EXIT
    ENDSWITCH

RETURN

METHOD PROCEDURE setInteractive( lOn ) CLASS HTImage

    ::Finteractive := hb_defaultValue( lOn, .T. )
    IF ! ::Finteractive
        ::FlDrag := .F.
    ENDIF

RETURN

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
