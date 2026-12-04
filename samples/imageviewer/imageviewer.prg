/** @file imageviewer.prg
 * HTImage:loadFile(): JPG, PNG, BMP, GIF, TGA, PSD and PNM pictures in a
 * Harbour-CUI window (gtwvt on Windows, gtxwc on Linux; Harbour-GUI draws them
 * as well). The picture is decoded once and scaled to the widget whenever its
 * size changes (idea and first version: Kamlesh Patel, issue #15).
 *
 *   imageviewer [file]       without a file: a screenshot of docs/images
 *
 * Keys:
 *   F3            open another picture (HTFileDialog)
 *   PgDn / PgUp   next / previous picture in the same folder
 *   1 2 3 4       fit / stretch / fill (cropped) / fit, never enlarged
 *   ESC, Alt-X    quit
 *
 * Build: hbmk2 imageviewer.prg hbmk.hbm
 */

#include "hbtui.ch"
#include "inkey.ch"

#define PIC_MASK  "*.jpg;*.jpeg;*.png;*.bmp;*.gif;*.tga;*.psd;*.pnm;*.ppm;*.pgm"

STATIC s_oWin, s_oImg, s_oStatus
STATIC s_cFile := ""

PROCEDURE Main( cFile )

    LOCAL app

    SetMode( 32, 100 )
    app := HTApplication():new()
    s_oWin := HTMainWindow():new()
    s_oWin:setWindowTitle( " Image viewer - HTImage " )
    s_oWin:move( 1, 1 )
    s_oWin:resize( 96, 29 )

    HTLabel():new( "F3 open   PgDn/PgUp next/previous   1 fit  2 stretch  3 fill  4 fit, not larger   ESC quit", ;
                   s_oWin ):move( 2, 0 )

    s_oImg := HTImage():new( s_oWin )
    s_oImg:move( 1, 2 )
    s_oImg:resize( 92, 22 )
    s_oImg:fallbackText := "[ pictures need gtwvt, gtxwc or Harbour-GUI ]"

    s_oStatus := HTStatusBar():new( s_oWin )
    s_oStatus:move( 1, 25 )
    s_oStatus:addSection( "" )

    IF ! HB_ISSTRING( cFile ) .OR. Empty( cFile )
        cFile := hb_DirBase() + ".." + hb_ps() + ".." + hb_ps() + "docs" + hb_ps() + "images" + hb_ps() + "cuibuilder.png"
        IF ! hb_FileExists( cFile )
            cFile := ""
        ENDIF
    ENDIF
    IF ! Empty( cFile )
        Load( cFile )
    ENDIF

    s_oWin:onKey( K_F3, {|| OpenFile() } )
    s_oWin:onKey( K_PGDN, {|| Neighbour( 1 ) } )
    s_oWin:onKey( K_PGUP, {|| Neighbour( -1 ) } )
    s_oWin:onKey( Asc( "1" ), {|| Scale( HT_IMAGE_FIT ) } )
    s_oWin:onKey( Asc( "2" ), {|| Scale( HT_IMAGE_STRETCH ) } )
    s_oWin:onKey( Asc( "3" ), {|| Scale( HT_IMAGE_FILL ) } )
    s_oWin:onKey( Asc( "4" ), {|| Scale( HT_IMAGE_FITDOWN ) } )
    s_oWin:onKey( K_ALT_X, {|| HTApplication():quit() } )
    s_oWin:show()
    HTEventLoop():schedule( {|| ShowStatus() }, 300 )   /* the GT window exists once exec() runs */
    app:exec()

RETURN

STATIC PROCEDURE Load( cFile )

    IF s_oImg:loadFile( cFile )
        s_cFile := cFile
    ELSE
        s_oImg:hideImage()          /* the picture stays above the text: away while the box is open */
        HTMessageBox():warning( "Image viewer", "Not a picture this viewer reads: " + cFile )
        s_oImg:showImage()
    ENDIF
    ShowStatus()

RETURN

STATIC PROCEDURE OpenFile()

    LOCAL cFile

    s_oImg:hideImage()
    cFile := ht_getOpenFileName( "Open a picture", ;
                 IIF( Empty( s_cFile ), hb_cwd(), hb_FNameDir( s_cFile ) ), ;
                 { { "Pictures", PIC_MASK }, { "All files", "*.*" } } )
    s_oImg:showImage()
    IF HB_ISSTRING( cFile ) .AND. ! Empty( cFile )
        Load( cFile )
    ENDIF

RETURN

/* the next / previous picture of the folder, by name */
STATIC PROCEDURE Neighbour( nStep )

    LOCAL cDir, aFiles := {}, aDir, cMask, n

    IF Empty( s_cFile )
        RETURN
    ENDIF
    cDir := hb_FNameDir( s_cFile )
    FOR EACH cMask IN hb_ATokens( PIC_MASK, ";" )
        FOR EACH aDir IN hb_vfDirectory( cDir + cMask )
            IF hb_AScan( aFiles, aDir[ 1 ],,, .T. ) == 0
                AAdd( aFiles, aDir[ 1 ] )
            ENDIF
        NEXT
    NEXT
    IF Len( aFiles ) < 2
        RETURN
    ENDIF
    ASort( aFiles,,, {| a, b | Lower( a ) < Lower( b ) } )
    n := hb_AScan( aFiles, hb_FNameNameExt( s_cFile ),,, .T. )
    n := ( ( Max( n, 1 ) - 1 + nStep + Len( aFiles ) ) % Len( aFiles ) ) + 1
    Load( cDir + aFiles[ n ] )

RETURN

STATIC PROCEDURE Scale( nMode )

    s_oImg:setScaleMode( nMode )
    ShowStatus()

RETURN

STATIC PROCEDURE ShowStatus()

    LOCAL aPic := s_oImg:pictureSize()
    LOCAL aModes := { "fit", "stretch", "fill", "fit, not larger" }

    IF Empty( s_cFile )
        s_oStatus:setSection( 1, "F3 opens a picture" )
    ELSE
        s_oStatus:setSection( 1, hb_FNameNameExt( s_cFile ) + "  " + hb_ntos( aPic[ 1 ] ) + " x " + ;
                                 hb_ntos( aPic[ 2 ] ) + "  " + aModes[ s_oImg:scaleMode() + 1 ] + ;
                                 IIF( ht_imageAvailable() .OR. Upper( hb_gtVersion() ) == "HG", "", "  (no picture window: fallback text)" ) )
    ENDIF

RETURN
