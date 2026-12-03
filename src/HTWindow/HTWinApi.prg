/*
 * Harbour-CUI CT-compatible window API shims (SaveScreen/RestScreen).
 *
 * Framework foundation: https://github.com/tfonrouge/HBTui
 *
 * Replaces hbct ctwin GT layer — no hbct.hbc dependency.
 */

#include "hbgtinfo.ch"
#include "inkey.ch"
#include "setcurs.ch"

#define _HT_BOX_SINGLE  e"\xDA\xC4\xBF\xB3\xD9\xC4\xC0\xB3"

STATIC s_aWindows   := { => }
STATIC s_aZOrder    := {}
STATIC s_nCurrent   := 0
STATIC s_nNextId    := 1
STATIC s_nShadow    := -1   /* off until a secondary window enables HT_SHADOW_ATTR */
STATIC s_aBoard     := { 0, 0, 0, 0 }
STATIC s_lInit      := .F.
STATIC s_cDesktop   := NIL  /* full-screen base layer (stack bottom) */
STATIC s_lMoveMode  := .T.  /* wSetMove(), wStep(), ctwLastKey(): kept for CT programs */
STATIC s_aStep      := { 1, 1 }
STATIC s_nCtwKey    := 0

STATIC FUNCTION ht_winNew( nId, nTop, nLeft, nBottom, nRight )
    LOCAL hWin

    hWin := { ;
        "id"         => nId, ;
        "top"        => nTop, ;
        "left"       => nLeft, ;
        "bottom"     => nBottom, ;
        "right"      => nRight, ;
        "backImage"  => NIL, ;
        "winImage"   => NIL, ;
        "shadBottom" => nBottom, ;
        "shadRight"  => nRight, ;
        "fmtTop"     => 0, ;
        "fmtLeft"    => 0, ;
        "fmtBottom"  => 0, ;
        "fmtRight"   => 0, ;
        "color"      => NIL, ;
        "shadow"     => s_nShadow, ;
        "moveImage"  => NIL, ;
        "layerImage" => NIL, ;
        "dragging"   => .F., ;
        "hidden"     => .F. ;
        }

    s_aWindows[ nId ] := hWin

RETURN hWin

STATIC FUNCTION ht_winGet( nId )
RETURN IIF( nId != NIL .AND. hb_hHasKey( s_aWindows, nId ), s_aWindows[ nId ], NIL )

STATIC FUNCTION ht_winShadowExtents( hWin )
    LOCAL nShadow := IIF( hb_hHasKey( hWin, "shadow" ), hWin[ "shadow" ], s_nShadow )

    IF nShadow >= 0
        hWin[ "shadBottom" ] := hWin[ "bottom" ] + 1
        hWin[ "shadRight"  ] := hWin[ "right"  ] + 2
    ELSE
        hWin[ "shadBottom" ] := hWin[ "bottom" ]
        hWin[ "shadRight"  ] := hWin[ "right"  ]
    ENDIF
RETURN NIL

/* hb_Shadow's 5th argument is the color. Without it the default is 7
   (white on black): a solid bar. The window stores HT_SHADOW_ATTR. */
STATIC PROCEDURE ht_winPaintShadow( hWin, nTop, nLeft, nBottom, nRight )
    LOCAL nAttr

    IF hWin == NIL .OR. ! hb_hHasKey( hWin, "shadow" )
        RETURN
    ENDIF
    nAttr := hWin[ "shadow" ]
    IF ! HB_ISNUMERIC( nAttr ) .OR. nAttr < 0
        RETURN
    ENDIF
    IF nTop == NIL
        hb_Shadow( hWin[ "top" ], hWin[ "left" ], hWin[ "bottom" ], hWin[ "right" ], nAttr )
    ELSE
        hb_Shadow( nTop, nLeft, nBottom, nRight, nAttr )
    ENDIF
RETURN

STATIC FUNCTION ht_winArea( hWin )
RETURN { hWin[ "top" ], hWin[ "left" ], hWin[ "shadBottom" ], hWin[ "shadRight" ] }

STATIC FUNCTION ht_defaultBoxFrame()
    LOCAL cFill := Chr( GetClearB() )
RETURN _HT_BOX_SINGLE + cFill

STATIC FUNCTION ht_colorIndex( xColor, nDefault )
    LOCAL nColor := nDefault

    IF HB_ISNUMERIC( xColor )
        nColor := xColor
    ELSEIF HB_ISCHAR( xColor ) .AND. Len( xColor ) > 0
        nColor := hb_ColorToN( xColor )
        IF nColor < 0
            nColor := nDefault
        ENDIF
    ENDIF

RETURN nColor

STATIC FUNCTION ht_drawBoxAbs( nTop, nLeft, nBottom, nRight, xBox, xColor )
    LOCAL cBox := ht_defaultBoxFrame()
    LOCAL nColor := ht_colorIndex( xColor, -1 )

    IF HB_ISCHAR( xBox ) .AND. Len( xBox ) >= 8
        cBox := xBox
        IF Len( cBox ) < 9
            cBox += Chr( GetClearB() )
        ENDIF
    ENDIF

    HT_RAWDISPBOX( nTop, nLeft, nBottom, nRight, cBox, nColor )

RETURN NIL

STATIC FUNCTION ht_updateDesktopBounds()
    LOCAL hDesk := ht_winGet( 0 )

    IF hDesk != NIL
        hDesk[ "bottom"     ] := ht_ScreenMaxRow()
        hDesk[ "right"      ] := ht_ScreenMaxCol()
        hDesk[ "shadBottom" ] := hDesk[ "bottom" ]
        hDesk[ "shadRight"  ] := hDesk[ "right"  ]
        s_aBoard[ 3 ] := hDesk[ "bottom" ]
        s_aBoard[ 4 ] := hDesk[ "right"  ]
    ENDIF

RETURN NIL

/** Pushes current window position + wFormat margins to the C viewport layer. */
FUNCTION ht_SyncViewport()
    LOCAL hWin
    LOCAL nOffRow, nOffCol, nMaxRow, nMaxCol

    hWin := ht_winGet( s_nCurrent )

    IF hWin == NIL
        HT_SETVIEWPORT( 0, 0, -1, 0 )
        RETURN NIL
    ENDIF

    nOffRow := hWin[ "top"  ] + hWin[ "fmtTop"  ]
    nOffCol := hWin[ "left" ] + hWin[ "fmtLeft" ]

    nMaxRow := hWin[ "bottom" ] - hWin[ "top" ] - hWin[ "fmtTop" ] - hWin[ "fmtBottom" ]
    nMaxCol := hWin[ "right"  ] - hWin[ "left" ] - hWin[ "fmtLeft" ] - hWin[ "fmtRight" ]

    IF nMaxRow < 0
        nMaxRow := 0
    ENDIF
    IF nMaxCol < 0
        nMaxCol := 0
    ENDIF

    HT_SETWINORIGIN( hWin[ "top" ], hWin[ "left" ] )
    HT_SETVIEWPORT( nOffRow, nOffCol, nMaxRow, nMaxCol )

RETURN NIL

/** Shows the palette of the current theme (HTTheme). A GT that does not
 * report its palette (some terminals) keeps its own colors. gtwvt and gtxwc
 * take Windows COLORREF (0x00BBGGRR) values, not RRGGBB.
 */
FUNCTION ht_cuiApplyPalette()
    HTTheme():applyPalette()
RETURN NIL

/** Windows COLORREF from R,G,B (0..255). */
FUNCTION ht_rgb( nR, nG, nB )
RETURN nR + nG * 256 + nB * 65536

/** ht_fullScreen( [ lOn ] ) -> lOld : gtwvt window covers the whole screen
 * (default). With .F. ht_cuiSetupDisplay() opens a maximized window with a
 * title bar and the taskbar stays visible (the IME language/mode indicator
 * of Chinese, Japanese and Korean input lives there). Call before
 * HTApplication():exec() / ht_cuiSetupDisplay(). Alt+Enter still toggles.
 * No effect outside Windows.
 */
FUNCTION ht_fullScreen( lOn )

    STATIC s_lOn := .T.
    LOCAL lOld := s_lOn

    IF HB_ISLOGICAL( lOn )
        s_lOn := lOn
    ENDIF

RETURN lOld

/** Face used by ht_cuiSetupDisplay(). Default Consolas. Digi sets
 * "JetBrains Mono" before the first setup; the grid is fitted to that face. */
FUNCTION ht_cuiFont( cName )

    STATIC s_cFont := "Consolas"

    IF HB_ISSTRING( cName ) .AND. ! Empty( cName )
        s_cFont := cName
    ENDIF

RETURN s_cFont

/** Configures GT display like digikv awin.prg:
 * fullscreen (no OS chrome), SetMode, then scale the face to the desktop.
 * A second SetMode to DESKTOPCOLS/ROWS removes the large black side margins
 * that gtwvt leaves when Consolas metrics are narrower than the requested
 * FONTWIDTH (FitSize centers the leftover as MarginLeft/Right).
 *
 * Called again with the same request (HTMainWindow:show(), HTApplication:exec()
 * after a login dialog) while the screen is as the last setup left it, it does
 * nothing: on gtwvt every SetMode() wipes the window and draws it anew - a
 * visible flicker. Another request, face or full-screen mode, or a grid that
 * changed since (Alt+Enter, a gtxwc window resize) sets it up again.
 * @param nRows  Preferred rows (default 40); final size may grow to fill screen
 * @param nCols  Preferred cols (default 131); final size may grow to fill screen
 */
FUNCTION ht_cuiSetupDisplay( nRows, nCols )

    STATIC s_cDone := ""

    IF nRows == NIL
        nRows := 40
    ENDIF
    IF nCols == NIL
        nCols := 131
    ENDIF

    IF ! SetupState( nRows, nCols ) == s_cDone
        SetupDisplay( nRows, nCols )
        s_cDone := SetupState( nRows, nCols )
    ENDIF

RETURN NIL

/* the request and what is on the screen: equal before and after a setup
   when nothing changed in between */
STATIC FUNCTION SetupState( nRows, nCols )

    LOCAL cState := hb_ntos( nRows ) + "x" + hb_ntos( nCols ) + "|" + ht_cuiFont() + "|" + ;
                    IIF( ht_fullScreen(), "F", "W" ) + "|" + hb_gtVersion() + "|" + ;
                    hb_ntos( MaxRow() ) + "x" + hb_ntos( MaxCol() )
#ifdef __PLATFORM__WINDOWS
    cState += "|" + IIF( hb_gtInfo( HB_GTI_ISFULLSCREEN ), "F", "W" )
#endif

RETURN cState

STATIC FUNCTION SetupDisplay( nRows, nCols )
#ifdef __PLATFORM__WINDOWS
    LOCAL nWidth, nHeight, nFontW, nFontH
    LOCAL nDeskCols, nDeskRows
#endif

#ifndef __PLATFORM__WINDOWS
    /* gtxwc (X11) / gttrm (terminal): the fullscreen fit below depends on
       gtwvt and Consolas metrics. Keep the GT's own font and start with
       exactly the requested grid. gtxwc has no font-scaling resize mode:
       resizing or maximizing the window changes the grid and posts
       HB_K_RESIZE, which HTEventLoop:handleResize() follows (the
       HTMainWindow shell refits, floating windows keep their place). Window
       managers may maximize even a non-resizable window, so allow it. On a
       terminal SetMode() cannot resize, so the terminal's size is used. */
    hb_gtInfo( HB_GTI_CLOSABLE, .T. )
    hb_gtInfo( HB_GTI_RESIZABLE, .T. )
    /* gtxwc draws with one X core font. Its default "fixed" has no Chinese,
       Japanese or Korean glyphs (empty boxes); "Unifont Cell" has them, made
       to fit the wide cells (tools/unifont-cell.sh installs it). Without it
       gtxwc keeps "fixed": FONTSEL changes nothing for a missing font. */
    IF ht_cdpIsMultiByte() .AND. hb_gtVersion() == "XWC"
        /* once: a FONTSEL on an open window recreates it */
        IF ! "unifontcell" $ Lower( hb_CStr( hb_gtInfo( HB_GTI_FONTSEL ) ) )
            hb_gtInfo( HB_GTI_FONTSEL, "-hbtui-unifontcell-medium-r-normal-*-16-*-*-*-*-*-iso10646-1" )
        ENDIF
        IF "unifontcell" $ Lower( hb_CStr( hb_gtInfo( HB_GTI_FONTSEL ) ) )
            ht_wideFillerBase( 0xE100 )
        ENDIF
    ENDIF
    SetMode( nRows, nCols )
#else
    hb_gtInfo( HB_GTI_FONTNAME, ht_cuiFont() )
    /* Consolas has no CJK glyphs. With gtwvt's default OEM charset GDI draws
       them as empty boxes; DEFAULT_CHARSET lets it fall back to a system CJK
       font (MingLiU, Microsoft JhengHei, SimSun, ...). The wide-cell
       DispOutAt (ht_viewport.c) gives each of them two cells. */
    IF ht_cdpIsMultiByte()
        hb_gtInfo( HB_GTI_CODEPAGE, 1 )   /* DEFAULT_CHARSET */
    ENDIF
    hb_gtInfo( HB_GTI_SELECTCOPY, "Select and Copy" )
    hb_gtInfo( HB_GTI_RESIZEMODE, HB_GTI_RESIZEMODE_FONT )
    hb_gtInfo( HB_GTI_FONTQUALITY, HB_GTI_FONTQ_HIGH )
    hb_gtInfo( HB_GTI_FONTWEIGHT, HB_GTI_FONTW_NORMAL )
    hb_gtInfo( HB_GTI_CLOSABLE, .T. )
    hb_gtInfo( HB_GTI_MAXIMIZED, .T. )
    hb_gtInfo( HB_GTI_RESIZABLE, .T. )
    /* Digi/awin: borderless client = full desktop (no OS title-bar frame).
       ht_fullScreen( .F. ): a maximized window, the taskbar stays visible */
    hb_gtInfo( HB_GTI_ISFULLSCREEN, ht_fullScreen() )
    hb_gtInfo( HB_GTI_ALTENTER, .T. )
    /* Clipper 2-byte cells only for single-byte codepages: they store one
       byte per character, so SaveScreen()/RestScreen() (the window stack)
       would turn Unicode / Big5 text into "?" */
    hb_gtInfo( HB_GTI_COMPATBUFFER, ! ht_cdpIsMultiByte() )

    SetMode( nRows, nCols )

    IF ! ht_fullScreen()
        /* maximized: RESIZEMODE_FONT scales the font to the work area and
           keeps the grid (the desktop fit below would size it for the whole
           screen, taskbar included) */
        ht_cuiApplyPalette()
        RETURN NIL
    ENDIF

    nWidth  := hb_gtInfo( HB_GTI_DESKTOPWIDTH )
    nHeight := hb_gtInfo( HB_GTI_DESKTOPHEIGHT )
    IF HB_ISNUMERIC( nWidth ) .AND. nWidth > 0 .AND. ;
       HB_ISNUMERIC( nHeight ) .AND. nHeight > 0 .AND. ;
       MaxCol() >= 0 .AND. MaxRow() >= 0
        nFontW := Int( nWidth / ( MaxCol() + 1 ) )
        nFontH := Int( nHeight / ( MaxRow() + 1 ) )
        IF nFontW < 4
            nFontW := 4
        ENDIF
        IF nFontH < 8
            nFontH := 8
        ENDIF
        hb_gtInfo( HB_GTI_FONTWIDTH, nFontW )
        hb_gtInfo( HB_GTI_FONTSIZE, nFontH )

        /* Grow the character grid to what actually fits at the real cell size.
         * Without this, Consolas often renders narrower than FONTWIDTH and
         * gtwvt paints large black margins on both sides. */
        nDeskCols := hb_gtInfo( HB_GTI_DESKTOPCOLS )
        nDeskRows := hb_gtInfo( HB_GTI_DESKTOPROWS )
        IF HB_ISNUMERIC( nDeskCols ) .AND. nDeskCols >= 40 .AND. ;
           HB_ISNUMERIC( nDeskRows ) .AND. nDeskRows >= 20
            IF nDeskCols != MaxCol() + 1 .OR. nDeskRows != MaxRow() + 1
                SetMode( nDeskRows, nDeskCols )
                nFontW := Int( nWidth / ( MaxCol() + 1 ) )
                nFontH := Int( nHeight / ( MaxRow() + 1 ) )
                IF nFontW < 4
                    nFontW := 4
                ENDIF
                IF nFontH < 8
                    nFontH := 8
                ENDIF
                hb_gtInfo( HB_GTI_FONTWIDTH, nFontW )
                hb_gtInfo( HB_GTI_FONTSIZE, nFontH )
            ENDIF
        ENDIF
    ENDIF
#endif

    ht_cuiApplyPalette()

RETURN NIL

/** Initializes the window system and virtual desktop (window 0). */
FUNCTION ctWInit()
    IF ! s_lInit
        s_lInit := .T.
        ht_cuiApplyPalette()
        s_aWindows := { => }
        s_aZOrder  := { 0 }
        s_nCurrent := 0
        s_nNextId  := 1
        ht_winNew( 0, 0, 0, ht_ScreenMaxRow(), ht_ScreenMaxCol() )
        ht_updateDesktopBounds()
        ht_SyncViewport()
    ENDIF
RETURN .T.

/** Opens a new window at screen coordinates; returns numeric window id. */
FUNCTION wOpen( nTop, nLeft, nBottom, nRight, lClear )
    LOCAL nId
    LOCAL hWin
    LOCAL aArea

    ctWInit()
    hb_default( @lClear, .F. )   /* CT: optional (was a runtime error when left out) */

    nId  := s_nNextId++
    hWin := ht_winNew( nId, nTop, nLeft, nBottom, nRight )
    ht_winShadowExtents( hWin )

    HT_SETVIEWPORT( 0, 0, -1, 0 )

    aArea := ht_winArea( hWin )
    hWin[ "backImage" ] := SaveScreen( aArea[ 1 ], aArea[ 2 ], aArea[ 3 ], aArea[ 4 ] )

    ht_winPaintShadow( hWin )

    IF lClear
        /* full window clear — CUI chrome has no 1-char CT border ring */
        Scroll( hWin[ "top" ], hWin[ "left" ], ;
                hWin[ "bottom" ], hWin[ "right" ] )
    ENDIF

    AAdd( s_aZOrder, nId )
    s_nCurrent := nId
    hWin[ "fmtTop" ] := 0
    hWin[ "fmtLeft" ] := 0
    hWin[ "fmtBottom" ] := 0
    hWin[ "fmtRight" ] := 0
    ht_SyncViewport()

RETURN nId

/** Closes a window, restoring the saved background. */
FUNCTION wClose( nId )
    LOCAL hWin
    LOCAL aArea
    LOCAL nPrev
    LOCAL i

    IF nId == NIL
        nId := s_nCurrent
    ENDIF

    IF nId == 0 .OR. ht_winGet( nId ) == NIL
        RETURN 0
    ENDIF

    hWin  := ht_winGet( nId )
    aArea := ht_winArea( hWin )

    HT_SETVIEWPORT( 0, 0, -1, 0 )
    RestScreen( aArea[ 1 ], aArea[ 2 ], aArea[ 3 ], aArea[ 4 ], hWin[ "backImage" ] )

    hb_hDel( s_aWindows, nId )

    i := AScan( s_aZOrder, nId )
    IF i > 0
        hb_ADel( s_aZOrder, i, .T. )
    ENDIF

    /* recomposite remaining stack so holes under the closed window are filled */
    ht_winCompose( 0 )

    nPrev := 0
    IF s_nCurrent == nId
        IF Len( s_aZOrder ) > 0
            nPrev := s_aZOrder[ Len( s_aZOrder ) ]
        ENDIF
        wSelect( nPrev, .F. )
    ENDIF

RETURN nPrev

/** Selects the active window; no args returns current id. */
FUNCTION wSelect( nId, lBringToFront )
    LOCAL i

    ctWInit()

    IF nId == NIL
        RETURN s_nCurrent
    ENDIF

    IF ! hb_hHasKey( s_aWindows, nId )
        RETURN -1
    ENDIF

    IF lBringToFront == NIL
        lBringToFront := .T.
    ENDIF

    /* the desktop (0) is the stack base: selecting it to paint must never
       lift it above the windows, or it swallows every click and key */
    IF lBringToFront .AND. nId != 0
        i := AScan( s_aZOrder, nId )
        IF i > 0
            hb_ADel( s_aZOrder, i, .T. )
            AAdd( s_aZOrder, nId )
        ENDIF
    ENDIF

    s_nCurrent := nId

    IF nId == 0
        ht_updateDesktopBounds()
    ENDIF

    ht_SyncViewport()

RETURN nId

/** Sets additive viewport margins; no args resets to 0,0,0,0. */
FUNCTION wFormat( nTop, nLeft, nBottom, nRight )
    LOCAL hWin

    hWin := ht_winGet( s_nCurrent )

    IF hWin == NIL
        RETURN -1
    ENDIF

    IF nTop == NIL
        hWin[ "fmtTop"    ] := 0
        hWin[ "fmtLeft"   ] := 0
        hWin[ "fmtBottom" ] := 0
        hWin[ "fmtRight"  ] := 0
    ELSE
        hWin[ "fmtTop"    ] := Max( hWin[ "fmtTop"    ] + nTop,    0 )
        hWin[ "fmtLeft"   ] := Max( hWin[ "fmtLeft"   ] + nLeft,   0 )
        hWin[ "fmtBottom" ] := Max( hWin[ "fmtBottom" ] + nBottom, 0 )
        hWin[ "fmtRight"  ] := Max( hWin[ "fmtRight"  ] + nRight,  0 )
    ENDIF

    ht_SyncViewport()

RETURN 0

/** Draws a border on the current window and sets 1,1,1,1 content margins. */
FUNCTION wBox( xBox, cColor )
    LOCAL hWin
    LOCAL nTop, nLeft, nBottom, nRight

    hWin := ht_winGet( s_nCurrent )

    IF hWin == NIL
        RETURN -1
    ENDIF

    IF cColor != NIL
        hWin[ "color" ] := cColor
    ENDIF

    HT_SETVIEWPORT( 0, 0, -1, 0 )

    nTop    := hWin[ "top"    ]
    nLeft   := hWin[ "left"   ]
    nBottom := hWin[ "bottom" ]
    nRight  := hWin[ "right"  ]

    ht_drawBoxAbs( nTop, nLeft, nBottom, nRight, xBox, cColor )

    IF s_nCurrent > 0
        hWin[ "fmtTop"    ] := 1
        hWin[ "fmtLeft"   ] := 1
        hWin[ "fmtBottom" ] := 1
        hWin[ "fmtRight"  ] := 1
    ENDIF

    ht_SyncViewport()

RETURN 0

/** Snapshot the full screen as the desktop base layer (bottom of the stack). */
FUNCTION ht_winSaveDesktop()
    HT_SETVIEWPORT( 0, 0, -1, 0 )
    s_cDesktop := SaveScreen( 0, 0, ht_ScreenMaxRow(), ht_ScreenMaxCol() )
    ht_SyncViewport()
RETURN NIL

/** Blit one window layer (chrome) onto the physical screen; shadow applied after. */
STATIC PROCEDURE ht_winBlitLayer( hWin )
    LOCAL cImg

    IF hWin == NIL
        RETURN
    ENDIF

    cImg := hWin[ "winImage" ]
    IF cImg == NIL
        cImg := hWin[ "layerImage" ]
    ENDIF
    IF cImg == NIL
        RETURN
    ENDIF

    RestScreen( hWin[ "top" ], hWin[ "left" ], ;
        hWin[ "bottom" ], hWin[ "right" ], cImg )
    ht_winPaintShadow( hWin )
RETURN

/** Recompose screen from desktop stack base + windows in z-order.
 * @param nSkipId  Window id to omit (0 = omit none); use while dragging that window
 */
FUNCTION ht_winCompose( nSkipId )
    LOCAL i, nId, hWin

    IF nSkipId == NIL
        nSkipId := 0
    ENDIF

    HT_SETVIEWPORT( 0, 0, -1, 0 )

    IF s_cDesktop != NIL
        RestScreen( 0, 0, ht_ScreenMaxRow(), ht_ScreenMaxCol(), s_cDesktop )
    ENDIF

    FOR i := 1 TO Len( s_aZOrder )
        nId := s_aZOrder[ i ]
        IF nId == 0 .OR. nId == nSkipId
            LOOP
        ENDIF
        hWin := ht_winGet( nId )
        IF hWin != NIL .AND. hb_hHasKey( hWin, "hidden" ) .AND. hWin[ "hidden" ]
            LOOP
        ENDIF
        ht_winBlitLayer( hWin )
    NEXT

RETURN NIL

/** Digi/win.prg blocking drag with screen stack compose.
 * Desktop + other windows are the stack under the dragged layer.
 */
FUNCTION ht_winDrag( nId, nGrabAbsRow, nGrabAbsCol )
    LOCAL hWin
    LOCAL cImage
    LOCAL nOffR, nOffC
    LOCAL nH, nW, nShadH, nShadW
    LOCAL nMaxR, nMaxC
    LOCAL nNewR, nNewC
    LOCAL nKey
    LOCAL aArea
    LOCAL lShadow
    LOCAL nCursor

    hWin := ht_winGet( nId )
    IF hWin == NIL .OR. nId == 0
        RETURN { 0, 0 }
    ENDIF

    /* ensure we have a desktop base */
    IF s_cDesktop == NIL
        ht_winSaveDesktop()
    ENDIF

    wSelect( nId, .T. )
    HT_SETVIEWPORT( 0, 0, -1, 0 )

    nOffR := nGrabAbsRow - hWin[ "top" ]
    nOffC := nGrabAbsCol - hWin[ "left" ]
    nH := hWin[ "bottom" ] - hWin[ "top" ] + 1
    nW := hWin[ "right"  ] - hWin[ "left" ] + 1

    lShadow := hb_hHasKey( hWin, "shadow" ) .AND. hWin[ "shadow" ] >= 0
    IF lShadow
        nShadH := 1
        nShadW := 2
    ELSE
        nShadH := 0
        nShadW := 0
    ENDIF

    nMaxR := ht_ScreenMaxRow()
    nMaxC := ht_ScreenMaxCol()

    /* freeze window chrome only; shadow is recomputed each frame over the stack */
    IF hWin[ "winImage" ] != NIL
        cImage := hWin[ "winImage" ]
    ELSE
        cImage := SaveScreen( hWin[ "top" ], hWin[ "left" ], ;
            hWin[ "bottom" ], hWin[ "right" ] )
        hWin[ "winImage" ] := cImage
    ENDIF
    hWin[ "layerImage" ] := cImage
    hWin[ "dragging" ] := .T.
    /* no blinking text cursor over the moving window; back on release */
    nCursor := SetCursor( SC_NONE )

    DO WHILE MLeftDown()
        nKey := Inkey( 0.01 )
        HB_SYMBOL_UNUSED( nKey )

        nNewR := MRow( .T. ) - nOffR
        nNewC := MCol( .T. ) - nOffC

        IF nNewR < 0 .OR. nNewC < 0
            LOOP
        ENDIF
        IF nNewR + nH - 1 + nShadH > nMaxR
            LOOP
        ENDIF
        IF nNewC + nW - 1 + nShadW > nMaxC
            LOOP
        ENDIF
        IF nNewR == hWin[ "top" ] .AND. nNewC == hWin[ "left" ]
            LOOP
        ENDIF

        DispBegin()
        /* stack: desktop + all other windows */
        ht_winCompose( nId )
        hWin[ "top"    ] := nNewR
        hWin[ "left"   ] := nNewC
        hWin[ "bottom" ] := nNewR + nH - 1
        hWin[ "right"  ] := nNewC + nW - 1
        hWin[ "shadBottom" ] := hWin[ "bottom" ] + nShadH
        hWin[ "shadRight"  ] := hWin[ "right"  ] + nShadW
        /* top of stack: dragged window + live shadow */
        RestScreen( hWin[ "top" ], hWin[ "left" ], ;
            hWin[ "bottom" ], hWin[ "right" ], cImage )
        IF lShadow
            ht_winPaintShadow( hWin )
        ENDIF
        DispEnd()
    ENDDO

    hWin[ "dragging" ] := .F.
    /* refresh under-image for wClose + keep layer in stack */
    aArea := ht_winArea( hWin )
    ht_winCompose( nId )
    hWin[ "backImage" ] := SaveScreen( aArea[ 1 ], aArea[ 2 ], aArea[ 3 ], aArea[ 4 ] )
    RestScreen( hWin[ "top" ], hWin[ "left" ], ;
        hWin[ "bottom" ], hWin[ "right" ], cImage )
    IF lShadow
        ht_winPaintShadow( hWin )
    ENDIF
    hWin[ "layerImage" ] := cImage
    hWin[ "winImage" ] := cImage
    hWin[ "moveImage" ] := NIL
    ht_SyncViewport()
    SetCursor( nCursor )

RETURN { hWin[ "left" ], hWin[ "top" ] }

/** Blocking bottom-right resize with screen-stack compose.
 * With bPaint, each frame calls Eval( bPaint, nLeft, nTop, nWidth, nHeight )
 * so the owner repaints live content at the new size; without it the
 * preview is a filled chrome frame. Caller must full-repaint on return.
 * @return { left, top, width, height }
 */
FUNCTION ht_winResize( nId, nMinW, nMinH, bPaint )
    LOCAL hWin
    LOCAL nTop, nLeft
    LOCAL nNewBottom, nNewRight
    LOCAL nShadH, nShadW
    LOCAL nMaxR, nMaxC
    LOCAL nKey
    LOCAL aArea
    LOCAL lShadow
    LOCAL nOldBottom, nOldRight
    LOCAL nRow, nW
    LOCAL cWin, cTitle
    LOCAL nCursor

    IF nMinW == NIL
        nMinW := 20
    ENDIF
    IF nMinH == NIL
        nMinH := 5
    ENDIF

    hWin := ht_winGet( nId )
    IF hWin == NIL .OR. nId == 0
        RETURN { 0, 0, 0, 0 }
    ENDIF

    IF s_cDesktop == NIL
        ht_winSaveDesktop()
    ENDIF

    wSelect( nId, .T. )
    HT_SETVIEWPORT( 0, 0, -1, 0 )

    nTop  := hWin[ "top" ]
    nLeft := hWin[ "left" ]
    nOldBottom := hWin[ "bottom" ]
    nOldRight  := hWin[ "right" ]

    lShadow := hb_hHasKey( hWin, "shadow" ) .AND. hWin[ "shadow" ] >= 0
    IF lShadow
        nShadH := 1
        nShadW := 2
    ELSE
        nShadH := 0
        nShadW := 0
    ENDIF

    nMaxR := ht_ScreenMaxRow()
    nMaxC := ht_ScreenMaxCol()

    /* size change invalidates frozen chrome */
    hWin[ "winImage" ]   := NIL
    hWin[ "layerImage" ] := NIL
    hWin[ "dragging" ]   := .T.
    /* no blinking text cursor while resizing; back on release */
    nCursor := SetCursor( SC_NONE )

    cWin   := "0/9"
    cTitle := "0/11"
    IF hb_hHasKey( hWin, "color" ) .AND. hWin[ "color" ] != NIL
        cWin := hWin[ "color" ]
    ENDIF

    DO WHILE MLeftDown()
        nKey := Inkey( 0.01 )
        HB_SYMBOL_UNUSED( nKey )

        nNewBottom := MRow( .T. )
        nNewRight  := MCol( .T. )

        IF nNewBottom < nTop + nMinH - 1
            nNewBottom := nTop + nMinH - 1
        ENDIF
        IF nNewRight < nLeft + nMinW - 1
            nNewRight := nLeft + nMinW - 1
        ENDIF
        IF nNewBottom + nShadH > nMaxR
            nNewBottom := nMaxR - nShadH
        ENDIF
        IF nNewRight + nShadW > nMaxC
            nNewRight := nMaxC - nShadW
        ENDIF
        IF nNewBottom == nOldBottom .AND. nNewRight == nOldRight
            LOOP
        ENDIF

        nOldBottom := nNewBottom
        nOldRight  := nNewRight

        DispBegin()
        ht_winCompose( nId )
        hWin[ "bottom" ] := nNewBottom
        hWin[ "right"  ] := nNewRight
        hWin[ "shadBottom" ] := hWin[ "bottom" ] + nShadH
        hWin[ "shadRight"  ] := hWin[ "right"  ] + nShadW

        IF HB_ISBLOCK( bPaint )
            /* live content: owner repaints chrome + children at the new size */
            Eval( bPaint, nLeft, nTop, nNewRight - nLeft + 1, nNewBottom - nTop + 1 )
            HT_SETVIEWPORT( 0, 0, -1, 0 )
            SetCursor( SC_NONE )   /* the repaint may have turned it on */
        ELSE
            /* lightweight preview frame (absolute coords; viewport off) */
            HT_SETVIEWPORT( 0, 0, -1, 0 )
            nW := nNewRight - nLeft + 1
            FOR nRow := nTop TO nNewBottom
                hb_DispOutAt( nRow, nLeft, Space( nW ), cWin )
            NEXT
            hb_DispOutAt( nTop, nLeft, Space( nW ), cTitle )
            hb_DispOutAt( nNewBottom, nNewRight, "/", cWin )
        ENDIF
        IF lShadow
            ht_winPaintShadow( hWin, nTop, nLeft, nNewBottom, nNewRight )
        ENDIF
        DispEnd()
    ENDDO

    hWin[ "dragging" ] := .F.
    aArea := ht_winArea( hWin )
    ht_winCompose( nId )
    hWin[ "backImage" ] := SaveScreen( aArea[ 1 ], aArea[ 2 ], aArea[ 3 ], aArea[ 4 ] )
    /* caller repaints only the window rect — lay the shadow down now */
    IF lShadow
        ht_winPaintShadow( hWin )
    ENDIF
    ht_SyncViewport()
    SetCursor( nCursor )

RETURN { hWin[ "left" ], hWin[ "top" ], ;
         hWin[ "right" ] - hWin[ "left" ] + 1, ;
         hWin[ "bottom" ] - hWin[ "top" ] + 1 }

/** Apply geometry to the window hash without composing (paint will redraw). */
FUNCTION ht_winApplyRect( nId, nTop, nLeft, nBottom, nRight )
    LOCAL hWin

    hWin := ht_winGet( nId )
    IF hWin == NIL .OR. nId == 0
        RETURN -1
    ENDIF

    IF hWin[ "top" ] == nTop .AND. hWin[ "left" ] == nLeft .AND. ;
       hWin[ "bottom" ] == nBottom .AND. hWin[ "right" ] == nRight
        RETURN 0
    ENDIF

    hWin[ "top"    ] := nTop
    hWin[ "left"   ] := nLeft
    hWin[ "bottom" ] := nBottom
    hWin[ "right"  ] := nRight
    ht_winShadowExtents( hWin )
    hWin[ "winImage" ]   := NIL
    hWin[ "layerImage" ] := NIL
    ht_SyncViewport()

RETURN 0

/** Reposition/resize a window in the stack (no content paint — caller repaints). */
FUNCTION ht_winSetRect( nId, nTop, nLeft, nBottom, nRight )
    LOCAL hWin
    LOCAL aArea

    hWin := ht_winGet( nId )
    IF hWin == NIL .OR. nId == 0
        RETURN -1
    ENDIF

    IF s_cDesktop == NIL
        ht_winSaveDesktop()
    ENDIF

    HT_SETVIEWPORT( 0, 0, -1, 0 )
    DispBegin()
    ht_winCompose( nId )
    hWin[ "top"    ] := nTop
    hWin[ "left"   ] := nLeft
    hWin[ "bottom" ] := nBottom
    hWin[ "right"  ] := nRight
    ht_winShadowExtents( hWin )
    hWin[ "winImage" ]   := NIL
    hWin[ "layerImage" ] := NIL
    aArea := ht_winArea( hWin )
    hWin[ "backImage" ] := SaveScreen( aArea[ 1 ], aArea[ 2 ], aArea[ 3 ], aArea[ 4 ] )
    /* caller repaints only the window rect — lay the shadow down now */
    IF hb_hHasKey( hWin, "shadow" ) .AND. hWin[ "shadow" ] >= 0
        ht_winPaintShadow( hWin )
    ENDIF
    DispEnd()
    ht_SyncViewport()

RETURN 0

/** Next free column on the bottom row for a minimized title strip. */
FUNCTION ht_winMinimizeSlot( nExcludeId, nWidth )
    LOCAL nCol := 0
    LOCAL nMaxC := ht_ScreenMaxCol()
    LOCAL nRow := ht_ScreenMaxRow()
    LOCAL i, nId, hWin

    IF nWidth == NIL .OR. nWidth < 1
        nWidth := 16
    ENDIF

    FOR i := 1 TO Len( s_aZOrder )
        nId := s_aZOrder[ i ]
        IF nId == 0 .OR. nId == nExcludeId
            LOOP
        ENDIF
        hWin := ht_winGet( nId )
        IF hWin == NIL
            LOOP
        ENDIF
        /* already docked icon strips live on the last row with height 1 */
        IF hWin[ "top" ] == nRow .AND. hWin[ "bottom" ] == nRow
            nCol := Max( nCol, hWin[ "right" ] + 2 )
        ENDIF
    NEXT

    IF nCol + nWidth - 1 > nMaxC
        nCol := Max( 0, nMaxC - nWidth + 1 )
    ENDIF

RETURN nCol

/** Hide window in the compose stack (keeps handle for later show). */
FUNCTION ht_winHide( nId )
    LOCAL hWin

    hWin := ht_winGet( nId )
    IF hWin == NIL .OR. nId == 0
        RETURN -1
    ENDIF

    hWin[ "hidden" ] := .T.
    hWin[ "winImage" ] := NIL
    HT_SETVIEWPORT( 0, 0, -1, 0 )
    DispBegin()
    ht_winCompose( 0 )
    DispEnd()
    ht_SyncViewport()

RETURN 0

/** Unhide window; caller must repaint content and ht_winCapture. */
FUNCTION ht_winShow( nId )
    LOCAL hWin

    hWin := ht_winGet( nId )
    IF hWin == NIL .OR. nId == 0
        RETURN -1
    ENDIF

    hWin[ "hidden" ] := .F.
    ht_SyncViewport()

RETURN 0

/** Compatibility stubs — drag uses ht_winDrag(). */
FUNCTION ht_winDragBegin( nId )
    HB_SYMBOL_UNUSED( nId )
RETURN .T.

FUNCTION ht_winDragEnd( nId )
    HB_SYMBOL_UNUSED( nId )
RETURN NIL

/** Programmatic move via compose stack + DispBegin. */
FUNCTION wMove( nRow, nCol )
    LOCAL hWin
    LOCAL nHeight, nWidth
    LOCAL nShadH, nShadW
    LOCAL nMaxRow, nMaxCol
    LOCAL cImage
    LOCAL aArea
    LOCAL nId

    hWin := ht_winGet( s_nCurrent )
    IF hWin == NIL .OR. s_nCurrent == 0
        RETURN -1
    ENDIF
    IF nRow == hWin[ "top" ] .AND. nCol == hWin[ "left" ]
        RETURN 0
    ENDIF

    nId := s_nCurrent
    nMaxRow := ht_ScreenMaxRow()
    nMaxCol := ht_ScreenMaxCol()
    nHeight := hWin[ "bottom" ] - hWin[ "top" ] + 1
    nWidth  := hWin[ "right"  ] - hWin[ "left" ] + 1

    IF hb_hHasKey( hWin, "shadow" ) .AND. hWin[ "shadow" ] >= 0
        nShadH := 1
        nShadW := 2
    ELSE
        nShadH := 0
        nShadW := 0
    ENDIF

    IF nRow < 0 .OR. nCol < 0
        RETURN 0
    ENDIF
    IF nRow + nHeight - 1 + nShadH > nMaxRow .OR. nCol + nWidth - 1 + nShadW > nMaxCol
        RETURN 0
    ENDIF

    IF s_cDesktop == NIL
        ht_winSaveDesktop()
    ENDIF

    HT_SETVIEWPORT( 0, 0, -1, 0 )
    IF hWin[ "winImage" ] != NIL
        cImage := hWin[ "winImage" ]
    ELSEIF hWin[ "layerImage" ] != NIL
        cImage := hWin[ "layerImage" ]
    ELSE
        cImage := SaveScreen( hWin[ "top" ], hWin[ "left" ], ;
            hWin[ "bottom" ], hWin[ "right" ] )
    ENDIF
    hWin[ "winImage" ] := cImage
    hWin[ "layerImage" ] := cImage

    DispBegin()
    ht_winCompose( nId )
    hWin[ "top"    ] := nRow
    hWin[ "left"   ] := nCol
    hWin[ "bottom" ] := nRow + nHeight - 1
    hWin[ "right"  ] := nCol + nWidth - 1
    hWin[ "shadBottom" ] := hWin[ "bottom" ] + nShadH
    hWin[ "shadRight"  ] := hWin[ "right"  ] + nShadW
    RestScreen( hWin[ "top" ], hWin[ "left" ], ;
        hWin[ "bottom" ], hWin[ "right" ], cImage )
    IF nShadH > 0
        ht_winPaintShadow( hWin )
    ENDIF
    DispEnd()

    aArea := ht_winArea( hWin )
    ht_winCompose( nId )
    hWin[ "backImage" ] := SaveScreen( aArea[ 1 ], aArea[ 2 ], aArea[ 3 ], aArea[ 4 ] )
    RestScreen( hWin[ "top" ], hWin[ "left" ], ;
        hWin[ "bottom" ], hWin[ "right" ], cImage )
    IF nShadH > 0
        ht_winPaintShadow( hWin )
    ENDIF

    ht_SyncViewport()

RETURN 0

/** Returns the top row of the current window (screen-absolute). */
FUNCTION wRow()
    LOCAL hWin := ht_winGet( s_nCurrent )
RETURN IIF( hWin != NIL, hWin[ "top" ], 0 )

/** Returns the left column of the current window (screen-absolute). */
FUNCTION wCol()
    LOCAL hWin := ht_winGet( s_nCurrent )
RETURN IIF( hWin != NIL, hWin[ "left" ], 0 )

/** Stores or returns the window board (movable area). */
FUNCTION wBoard( nTop, nLeft, nBottom, nRight )
    IF nTop == NIL .AND. nLeft == NIL .AND. nBottom == NIL .AND. nRight == NIL
        s_aBoard[ 1 ] := 0
        s_aBoard[ 2 ] := 0
        s_aBoard[ 3 ] := ht_ScreenMaxRow()
        s_aBoard[ 4 ] := ht_ScreenMaxCol()
    ELSEIF nTop != NIL .OR. nLeft != NIL .OR. nBottom != NIL .OR. nRight != NIL
        IF nTop != NIL
            s_aBoard[ 1 ] := nTop
        ENDIF
        IF nLeft != NIL
            s_aBoard[ 2 ] := nLeft
        ENDIF
        IF nBottom != NIL
            s_aBoard[ 3 ] := nBottom
        ELSE
            s_aBoard[ 3 ] := ht_ScreenMaxRow()
        ENDIF
        IF nRight != NIL
            s_aBoard[ 4 ] := nRight
        ELSE
            s_aBoard[ 4 ] := ht_ScreenMaxCol()
        ENDIF
    ENDIF
RETURN 0

/** Border mode — no-op compatibility stub. */
FUNCTION wMode( nTop, nLeft, nBottom, nRight )
    HB_SYMBOL_UNUSED( nTop )
    HB_SYMBOL_UNUSED( nLeft )
    HB_SYMBOL_UNUSED( nBottom )
    HB_SYMBOL_UNUSED( nRight )
RETURN 0

/** Sets the default shadow color attribute; returns previous value. */
FUNCTION wSetShadow( nAttr )
    LOCAL nOld := s_nShadow
    IF nAttr != NIL
        s_nShadow := nAttr
    ENDIF
RETURN nOld

/** Sets the screen clear color (attribute A). */
FUNCTION SetClearA( xColor )
    HT_SETCLEARA( xColor )
RETURN NIL

/** Sets the screen clear character (attribute B). */
FUNCTION SetClearB( x )
    HT_SETCLEARB( x )
RETURN NIL

/** Returns the screen clear character. */
FUNCTION GetClearB()
RETURN HT_GETCLEARB()

/* The rest of hbct's window functions (ctwfunc.c). With all of them here a
   program that also links hbct (for its other functions) never pulls in
   ctwfunc.o - its wOpen(), wSelect() ... clashed with these ("multiple
   definition of HB_FUN_WOPEN"). */

/** Returns the screen clear color. */
FUNCTION GetClearA()
RETURN HT_GETCLEARA()

/** Closes every window (the desktop stays); returns 0. */
FUNCTION wAClose()
    LOCAL i
    FOR i := Len( s_aZOrder ) TO 1 STEP -1
        IF i <= Len( s_aZOrder ) .AND. s_aZOrder[ i ] != 0
            wClose( s_aZOrder[ i ] )
        ENDIF
    NEXT
    wSelect( 0, .F. )
RETURN 0

/** The highest window handle in use. */
FUNCTION wNum()
    LOCAL nMax := 0, nId
    FOR EACH nId IN hb_hKeys( s_aWindows )
        nMax := Max( nMax, nId )
    NEXT
RETURN nMax

/** Bottom row of the current window (screen-absolute). */
FUNCTION wLastRow()
    LOCAL hWin := ht_winGet( s_nCurrent )
RETURN IIF( hWin != NIL, hWin[ "bottom" ], ht_ScreenMaxRow() )

/** Right column of the current window (screen-absolute). */
FUNCTION wLastCol()
    LOCAL hWin := ht_winGet( s_nCurrent )
RETURN IIF( hWin != NIL, hWin[ "right" ], ht_ScreenMaxCol() )

/* the format area (inside wFormat()'s margins): lRelative = the margins
   themselves, else screen-absolute coordinates; nPart 1 top 2 left 3 bottom 4 right */
STATIC FUNCTION ht_winFormatCord( nPart, lRelative )
    LOCAL hWin := ht_winGet( s_nCurrent )
    IF hWin == NIL
        RETURN 0
    ENDIF
    IF hb_defaultValue( lRelative, .F. )
        RETURN hWin[ { "fmtTop", "fmtLeft", "fmtBottom", "fmtRight" }[ nPart ] ]
    ENDIF
    SWITCH nPart
    CASE 1 ; RETURN hWin[ "top" ] + hWin[ "fmtTop" ]
    CASE 2 ; RETURN hWin[ "left" ] + hWin[ "fmtLeft" ]
    CASE 3 ; RETURN hWin[ "bottom" ] - hWin[ "fmtBottom" ]
    ENDSWITCH
RETURN hWin[ "right" ] - hWin[ "fmtRight" ]

FUNCTION wFRow( lRelative )
RETURN ht_winFormatCord( 1, lRelative )

FUNCTION wFCol( lRelative )
RETURN ht_winFormatCord( 2, lRelative )

FUNCTION wFLastRow( lRelative )
RETURN ht_winFormatCord( 3, lRelative )

FUNCTION wFLastCol( lRelative )
RETURN ht_winFormatCord( 4, lRelative )

/** Centers the current window on the screen (lCenter .T.), else only moves
 *  it back into the screen when it is partly outside; returns its handle. */
FUNCTION wCenter( lCenter )
    LOCAL hWin := ht_winGet( s_nCurrent )
    LOCAL nH, nW, nRow, nCol
    IF hWin == NIL .OR. s_nCurrent == 0
        RETURN 0
    ENDIF
    nH := hWin[ "bottom" ] - hWin[ "top" ] + 1
    nW := hWin[ "right" ] - hWin[ "left" ] + 1
    IF hb_defaultValue( lCenter, .F. )
        nRow := Max( 0, Int( ( ht_ScreenMaxRow() + 1 - nH ) / 2 ) )
        nCol := Max( 0, Int( ( ht_ScreenMaxCol() + 1 - nW ) / 2 ) )
    ELSE
        nRow := Max( 0, Min( hWin[ "top" ], ht_ScreenMaxRow() + 1 - nH ) )
        nCol := Max( 0, Min( hWin[ "left" ], ht_ScreenMaxCol() + 1 - nW ) )
    ENDIF
    wMove( nRow, nCol )
RETURN s_nCurrent

/** Hides a window (default: the current one); its content is kept. */
FUNCTION wHide( nId )
    LOCAL hWin
    hb_default( @nId, s_nCurrent )
    hWin := ht_winGet( nId )
    IF hWin == NIL .OR. nId == 0 .OR. hWin[ "hidden" ]
        RETURN NIL
    ENDIF
    ht_winCapture( nId )
    hWin[ "hidden" ] := .T.
    HT_SETVIEWPORT( 0, 0, -1, 0 )
    DispBegin()
    ht_winCompose( 0 )
    DispEnd()
    ht_SyncViewport()
RETURN NIL

/** Shows a window hidden by wHide() again, with its content. */
FUNCTION wShow( nId )
    LOCAL hWin
    hb_default( @nId, s_nCurrent )
    hWin := ht_winGet( nId )
    IF hWin == NIL .OR. nId == 0 .OR. ! hWin[ "hidden" ]
        RETURN NIL
    ENDIF
    hWin[ "hidden" ] := .F.
    HT_SETVIEWPORT( 0, 0, -1, 0 )
    DispBegin()
    ht_winCompose( 0 )
    DispEnd()
    ht_SyncViewport()
RETURN NIL

/** The current window's own shadow attribute (-1 none); returns the old one. */
FUNCTION wShadow( nAttr )
    LOCAL hWin := ht_winGet( s_nCurrent ), nOld
    IF hWin == NIL .OR. s_nCurrent == 0
        RETURN -1
    ENDIF
    nOld := hWin[ "shadow" ]
    IF HB_ISNUMERIC( nAttr )
        hWin[ "shadow" ] := nAttr
    ENDIF
RETURN nOld

/** Window level (CT: normal / top / bottom) - all windows are one level here. */
FUNCTION wLevel( nLevel )
    HB_SYMBOL_UNUSED( nLevel )
RETURN 0

/** The window handles from the bottom up as a string of Chr( nId ); the
 *  desktop (0) only when it is selected. */
FUNCTION wList()
    LOCAL cList := "", nId
    FOR EACH nId IN s_aZOrder
        IF nId != 0 .AND. ht_winGet( nId ) != NIL
            cList += hb_BChar( nId )
        ENDIF
    NEXT
    IF s_nCurrent == 0
        cList += hb_BChar( 0 )
    ENDIF
RETURN cList

FUNCTION _wStack()
RETURN wList()

/** Gives the current window another handle; returns it, -1 when taken. */
FUNCTION wAlias( nNew )
    LOCAL hWin := ht_winGet( s_nCurrent ), i
    IF ! HB_ISNUMERIC( nNew )
        RETURN s_nCurrent
    ENDIF
    IF hWin == NIL .OR. s_nCurrent == 0 .OR. nNew <= 0 .OR. nNew > 255 .OR. hb_hHasKey( s_aWindows, nNew )
        RETURN -1
    ENDIF
    hb_hDel( s_aWindows, s_nCurrent )
    hWin[ "id" ] := nNew
    s_aWindows[ nNew ] := hWin
    IF ( i := AScan( s_aZOrder, s_nCurrent ) ) > 0
        s_aZOrder[ i ] := nNew
    ENDIF
    s_nCurrent := nNew
    s_nNextId := Max( s_nNextId, nNew + 1 )
RETURN nNew

/** CT move mode (windows movable by keys): kept, returns the old value. */
FUNCTION wSetMove( lMove )
    LOCAL lOld := s_lMoveMode
    IF HB_ISLOGICAL( lMove )
        s_lMoveMode := lMove
    ENDIF
RETURN lOld

/** CT move step (rows, columns): kept, returns 0. */
FUNCTION wStep( nRows, nCols )
    IF HB_ISNUMERIC( nRows ) .AND. HB_ISNUMERIC( nCols ) .AND. nRows >= 1 .AND. nCols >= 1
        s_aStep := { nRows, nCols }
        RETURN 0
    ENDIF
RETURN -1

/** CT's key that moves windows: kept, returns the old one. */
FUNCTION ctwLastKey( nKey )
    LOCAL nOld := s_nCtwKey
    IF HB_ISNUMERIC( nKey )
        s_nCtwKey := nKey
    ENDIF
RETURN nOld

/** MaxRow() / MaxCol() of the current window, or of the screen (lScreen). */
FUNCTION hbct_MaxRow( lScreen )
RETURN IIF( hb_defaultValue( lScreen, .F. ), ht_ScreenMaxRow(), MaxRow() )

FUNCTION hbct_MaxCol( lScreen )
RETURN IIF( hb_defaultValue( lScreen, .F. ), ht_ScreenMaxCol(), MaxCol() )

/** Captures window chrome for the compose stack (winImage only; shadow is live). */
FUNCTION ht_winCapture( nId )
    LOCAL hWin

    IF nId == NIL
        nId := s_nCurrent
    ENDIF

    hWin := ht_winGet( nId )

    IF hWin != NIL .AND. nId > 0
        HT_SETVIEWPORT( 0, 0, -1, 0 )
        hWin[ "winImage" ] := SaveScreen( hWin[ "top" ], hWin[ "left" ], ;
            hWin[ "bottom" ], hWin[ "right" ] )
        hWin[ "layerImage" ] := hWin[ "winImage" ]
        ht_SyncViewport()
    ENDIF

RETURN NIL

/** .T. when a visible window above nId in the z-order overlaps it (that
 * window's shadow included): the screen cells there are not nId's content.
 */
STATIC FUNCTION ht_winCovered( nId )
    LOCAL hWin, hOther
    LOCAL i, nPos

    hWin := ht_winGet( nId )
    nPos := AScan( s_aZOrder, nId )
    IF hWin == NIL .OR. nPos == 0
        RETURN .F.
    ENDIF

    FOR i := nPos + 1 TO Len( s_aZOrder )
        hOther := ht_winGet( s_aZOrder[ i ] )
        IF hOther != NIL .AND. ! hOther[ "hidden" ] .AND. ;
           hOther[ "top" ] <= hWin[ "bottom" ] .AND. hOther[ "shadBottom" ] >= hWin[ "top" ] .AND. ;
           hOther[ "left" ] <= hWin[ "right" ] .AND. hOther[ "shadRight" ] >= hWin[ "left" ]
            RETURN .T.
        ENDIF
    NEXT

RETURN .F.

/** Re-blits every visible window above nId (restores what nId painted over). */
STATIC PROCEDURE ht_winBlitAbove( nId )
    LOCAL i, nPos, hWin

    nPos := AScan( s_aZOrder, nId )
    IF nPos == 0
        RETURN
    ENDIF

    HT_SETVIEWPORT( 0, 0, -1, 0 )
    FOR i := nPos + 1 TO Len( s_aZOrder )
        hWin := ht_winGet( s_aZOrder[ i ] )
        IF hWin != NIL .AND. s_aZOrder[ i ] != 0 .AND. ! hWin[ "hidden" ]
            ht_winBlitLayer( hWin )
        ENDIF
    NEXT
    ht_SyncViewport()

RETURN

/** Topmost visible window id (0 when only the desktop is shown). */
STATIC FUNCTION ht_winTopmost()
    LOCAL i, nId, hWin

    FOR i := Len( s_aZOrder ) TO 1 STEP -1
        nId  := s_aZOrder[ i ]
        hWin := ht_winGet( nId )
        IF nId != 0 .AND. hWin != NIL .AND. ! hWin[ "hidden" ]
            RETURN nId
        ENDIF
    NEXT

RETURN 0

/** Starts an in-place paint of window nId. When other windows cover it, the
 * paint is buffered (DispBegin) on top of nId's own layer, so it neither
 * lands on the covering windows nor mixes their cells into the capture.
 * @return state for ht_winPaintEnd(): { lCovered, lLayerRestored }
 */
FUNCTION ht_winPaintBegin( nId )
    LOCAL hWin, hOther
    LOCAL i, nPos, nOther

    hWin := ht_winGet( nId )
    IF hWin == NIL .OR. nId == 0 .OR. hWin[ "hidden" ] .OR. ! ht_winCovered( nId )
        RETURN { .F., .F. }
    ENDIF

    /* the windows above get re-blitted afterwards from their layers. Popups
       (menus, combo lists, message boxes) paint straight to the screen and
       may have no layer yet, so refresh every exposed one from the screen,
       which is exact for an uncovered window */
    nPos := AScan( s_aZOrder, nId )
    FOR i := nPos + 1 TO Len( s_aZOrder )
        nOther := s_aZOrder[ i ]
        hOther := ht_winGet( nOther )
        IF nOther != 0 .AND. hOther != NIL .AND. ! hOther[ "hidden" ] .AND. ! ht_winCovered( nOther )
            ht_winCapture( nOther )
        ENDIF
    NEXT

    DispBegin()

    IF hWin[ "winImage" ] == NIL
        RETURN { .T., .F. }
    ENDIF

    HT_SETVIEWPORT( 0, 0, -1, 0 )
    RestScreen( hWin[ "top" ], hWin[ "left" ], ;
        hWin[ "bottom" ], hWin[ "right" ], hWin[ "winImage" ] )
    ht_SyncViewport()

RETURN { .T., .T. }

/** Finishes a paint begun with ht_winPaintBegin(): captures the window layer
 * and puts the covering windows back on top.
 * @param aState value returned by ht_winPaintBegin()
 * @param lFull  .T. when the paint filled the whole window rect (chrome +
 *               content), so the rect holds only this window's cells
 */
FUNCTION ht_winPaintEnd( nId, aState, lFull )
    LOCAL hWin
    LOCAL lCapture

    hWin := ht_winGet( nId )

    IF hWin != NIL .AND. nId != 0
        IF aState[ 1 ]
            lCapture := lFull .OR. aState[ 2 ]
        ELSE
            lCapture := lFull .OR. ! hWin[ "hidden" ]
        ENDIF
        IF lCapture
            ht_winCapture( nId )
        ENDIF
        IF aState[ 1 ]
            ht_winBlitAbove( nId )
        ENDIF
    ENDIF

    IF aState[ 1 ]
        DispEnd()
    ENDIF

RETURN NIL

/** Brings window nId to the front of the stack and shows its layer.
 * The previous front window is captured first: typing and other direct
 * paints in it are on screen but may not be in its layer yet.
 * @return .T. if the stacking order changed
 */
FUNCTION ht_winRaise( nId )
    LOCAL hWin
    LOCAL nTop, i

    hWin := ht_winGet( nId )
    IF hWin == NIL .OR. nId == 0 .OR. hWin[ "hidden" ]
        RETURN .F.
    ENDIF

    nTop := ht_winTopmost()
    IF nTop != 0
        ht_winCapture( nTop )
    ENDIF

    IF nTop == nId
        RETURN .F.
    ENDIF

    i := AScan( s_aZOrder, nId )
    IF i == 0
        RETURN .F.
    ENDIF
    hb_ADel( s_aZOrder, i, .T. )
    AAdd( s_aZOrder, nId )

    HT_SETVIEWPORT( 0, 0, -1, 0 )
    DispBegin()
    ht_winBlitLayer( hWin )
    DispEnd()
    ht_SyncViewport()

RETURN .T.

/** Places the hardware cursor at a window-relative row/col, but only where
 * that window is the topmost one (never on top of a covering window).
 * @return .T. if the cursor was placed
 */
FUNCTION ht_winSetCursor( nId, nRow, nCol )
    LOCAL hWin
    LOCAL nAbsRow, nAbsCol

    hWin := ht_winGet( nId )
    IF hWin == NIL .OR. hWin[ "hidden" ]
        RETURN .F.
    ENDIF

    nAbsRow := hWin[ "top"  ] + nRow
    nAbsCol := hWin[ "left" ] + nCol

    IF nAbsRow < hWin[ "top" ] .OR. nAbsRow > hWin[ "bottom" ] .OR. ;
       nAbsCol < hWin[ "left" ] .OR. nAbsCol > hWin[ "right" ] .OR. ;
       ht_winAtPos( nAbsRow, nAbsCol ) != nId
        RETURN .F.
    ENDIF

    /* raw SetPos: this file does not include hbtui.ch, so no viewport remap */
    SetPos( nAbsRow, nAbsCol )

RETURN .T.

/** .T. when window nId is open and not hidden. */
FUNCTION ht_winIsShown( nId )
    LOCAL hWin := ht_winGet( nId )
RETURN hWin != NIL .AND. ! hWin[ "hidden" ]

/** Hit-test: returns window id at screen-absolute row/col (topmost wins). */
FUNCTION ht_winAtPos( nRow, nCol )
    LOCAL i, nId, hWin

    FOR i := Len( s_aZOrder ) TO 1 STEP -1
        nId  := s_aZOrder[ i ]
        hWin := ht_winGet( nId )
        IF hWin != NIL
            IF nRow >= hWin[ "top" ] .AND. nRow <= hWin[ "bottom" ] .AND. ;
               nCol >= hWin[ "left" ] .AND. nCol <= hWin[ "right" ]
                RETURN nId
            ENDIF
        ENDIF
    NEXT

RETURN 0

/** Returns the topmost window id at the current mouse position. */
FUNCTION ht_windowAtMousePos()
    LOCAL nRow := ht_mRow( .T. )
    LOCAL nCol := ht_mCol( .T. )
RETURN ht_winAtPos( nRow, nCol )

