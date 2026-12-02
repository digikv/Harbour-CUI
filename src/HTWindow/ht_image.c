/*
 * ht_image.c - a picture (RGB pixels) over the GT window: a child window of
 * the gtwvt window (Windows) or of the gtxwc window (X11), placed on screen
 * cells. The pixels come from the program, e.g. hbplot's HP_RGB().
 *
 *   HT_IMAGEAVAILABLE()                   .T. when the GT has a window for pictures
 *   HT_CELLSIZE() -> { nWidth, nHeight }  pixels of one screen cell
 *   HT_IMAGESHOW( nId, cRGB, nW, nH, nRow, nCol ) -> lOk
 *                                         shows / moves / replaces picture nId (1..64):
 *                                         nW x nH pixels, 3 bytes (R, G, B) each, rows top
 *                                         down, its top left corner on screen cell nRow, nCol
 *   HT_IMAGEHIDE( nId )                   removes it; HT_IMAGEHIDE() removes all
 *
 * The child window does not take the mouse: clicks and moves go to the GT
 * window (Windows: WM_NCHITTEST -> HTTRANSPARENT; X11: the child selects no
 * input, so the events reach its parent). It stays above the text: a window
 * of the program opened over it does not cover it, the program hides it.
 *
 * Windows: the gtwvt window gets WS_CLIPCHILDREN, so its painting leaves the
 * picture alone; the picture paints itself from its own pixel copy.
 * X11 (a file of its own link: programs that use it need -lX11, which gtxwc
 * brings anyway): own display connection; the gtxwc window is found by its
 * title (HB_GTI_WINTITLE, gtxwc has no HB_GTI_WINHANDLE). The picture is the
 * background pixmap of the child, so the X server repaints it by itself and
 * no event loop is needed. gtxwc's X error handler ends the program on any
 * error, so ours is set around our calls.
 */

#include <string.h>
#include <stdlib.h>

#include "hbapi.h"
#include "hbapiitm.h"
#include "hbapigt.h"
#include "hbgtinfo.ch"

#define HT_IMG_MAX  64

static int ht_img_info_int( int iType )
{
   HB_GT_INFO gtInfo;
   int iRet;

   memset( &gtInfo, 0, sizeof( gtInfo ) );
   gtInfo.pResult = hb_itemNew( NULL );
   hb_gtInfo( iType, &gtInfo );
   iRet = hb_itemGetNI( gtInfo.pResult );
   hb_itemRelease( gtInfo.pResult );
   return iRet;
}

/* pixels of a cell and the top left corner of the text grid in the window
   (gtwvt centers the grid when the window is bigger, e.g. fullscreen) */
static HB_BOOL ht_img_grid( int iWinW, int iWinH, int * piCellW, int * piCellH, int * piX0, int * piY0 )
{
   int iRows = hb_gtMaxRow() + 1, iCols = hb_gtMaxCol() + 1;

   if( iRows <= 0 || iCols <= 0 )
      return HB_FALSE;
   *piCellW = ht_img_info_int( HB_GTI_SCREENWIDTH ) / iCols;
   *piCellH = ht_img_info_int( HB_GTI_SCREENHEIGHT ) / iRows;
   if( *piCellW <= 0 || *piCellH <= 0 )
      return HB_FALSE;
   *piX0 = iWinW > 0 ? HB_MAX( 0, ( iWinW - *piCellW * iCols ) / 2 ) : 0;
   *piY0 = iWinH > 0 ? HB_MAX( 0, ( iWinH - *piCellH * iRows ) / 2 ) : 0;
   return HB_TRUE;
}

static HB_BOOL ht_img_args( int * piId, const char ** pszRGB, int * piW, int * piH )
{
   *piId = hb_parni( 1 );
   *pszRGB = hb_parc( 2 );
   *piW = hb_parni( 3 );
   *piH = hb_parni( 4 );
   return *piId >= 1 && *piId <= HT_IMG_MAX && *pszRGB && *piW > 0 && *piH > 0 &&
          hb_parclen( 2 ) >= ( HB_SIZE ) *piW * *piH * 3;
}

#if defined( HB_OS_WIN )

#include <windows.h>

typedef struct
{
   HWND      hWnd;
   HB_BYTE * pBits;           /* BGRA, rows top down */
   int       iW;
   int       iH;
} HT_IMG;

static HT_IMG s_img[ HT_IMG_MAX ];

static HWND ht_img_parent( void )
{
   HB_GT_INFO gtInfo;
   HWND hWnd;

   memset( &gtInfo, 0, sizeof( gtInfo ) );
   gtInfo.pResult = hb_itemNew( NULL );
   hb_gtInfo( HB_GTI_WINHANDLE, &gtInfo );
   hWnd = ( HWND ) hb_itemGetPtr( gtInfo.pResult );
   hb_itemRelease( gtInfo.pResult );
   return hWnd && IsWindow( hWnd ) ? hWnd : NULL;
}

static LRESULT CALLBACK ht_img_proc( HWND hWnd, UINT msg, WPARAM wParam, LPARAM lParam )
{
   HT_IMG * pImg = ( HT_IMG * ) GetWindowLongPtrW( hWnd, GWLP_USERDATA );

   switch( msg )
   {
      case WM_NCHITTEST:
         return HTTRANSPARENT;               /* the mouse goes to the GT window */
      case WM_ERASEBKGND:
         return 1;
      case WM_PAINT:
      {
         PAINTSTRUCT ps;
         HDC hdc = BeginPaint( hWnd, &ps );

         if( pImg && pImg->pBits )
         {
            BITMAPINFO bmi;

            memset( &bmi, 0, sizeof( bmi ) );
            bmi.bmiHeader.biSize = sizeof( BITMAPINFOHEADER );
            bmi.bmiHeader.biWidth = pImg->iW;
            bmi.bmiHeader.biHeight = -pImg->iH;          /* top down */
            bmi.bmiHeader.biPlanes = 1;
            bmi.bmiHeader.biBitCount = 32;
            bmi.bmiHeader.biCompression = BI_RGB;
            SetDIBitsToDevice( hdc, 0, 0, pImg->iW, pImg->iH, 0, 0, 0, pImg->iH,
                               pImg->pBits, &bmi, DIB_RGB_COLORS );
         }
         EndPaint( hWnd, &ps );
         return 0;
      }
   }
   return DefWindowProcW( hWnd, msg, wParam, lParam );
}

static HB_BOOL ht_img_class( void )
{
   static HB_BOOL s_fDone = HB_FALSE;

   if( ! s_fDone )
   {
      WNDCLASSW wc;

      memset( &wc, 0, sizeof( wc ) );
      wc.lpfnWndProc = ht_img_proc;
      wc.hInstance = GetModuleHandleW( NULL );
      wc.lpszClassName = L"HTImage";
      wc.hCursor = LoadCursor( NULL, IDC_ARROW );
      s_fDone = RegisterClassW( &wc ) != 0 || GetLastError() == ERROR_CLASS_ALREADY_EXISTS;
   }
   return s_fDone;
}

static void ht_img_free( HT_IMG * pImg )
{
   if( pImg->hWnd )
   {
      DestroyWindow( pImg->hWnd );
      pImg->hWnd = NULL;
   }
   if( pImg->pBits )
   {
      hb_xfree( pImg->pBits );
      pImg->pBits = NULL;
   }
}

HB_FUNC( HT_IMAGEAVAILABLE )
{
   hb_retl( ht_img_parent() != NULL );
}

HB_FUNC( HT_IMAGESHOW )
{
   HWND hParent = ht_img_parent();
   const char * szRGB;
   int iId, iW, iH, iCellW, iCellH, iX0, iY0, i;
   RECT rc;
   HB_BOOL fOk = HB_FALSE;

   if( hParent && ht_img_args( &iId, &szRGB, &iW, &iH ) && ht_img_class() &&
       GetClientRect( hParent, &rc ) &&
       ht_img_grid( rc.right, rc.bottom, &iCellW, &iCellH, &iX0, &iY0 ) )
   {
      HT_IMG * pImg = &s_img[ iId - 1 ];
      HB_BYTE * pBits = ( HB_BYTE * ) hb_xgrab( ( HB_SIZE ) iW * iH * 4 );
      const HB_BYTE * p = ( const HB_BYTE * ) szRGB;
      int iX = iX0 + hb_parni( 6 ) * iCellW, iY = iY0 + hb_parni( 5 ) * iCellH;
      LONG_PTR nStyle = GetWindowLongPtrW( hParent, GWL_STYLE );

      for( i = 0; i < iW * iH; ++i )                    /* RGB -> BGRA */
      {
         pBits[ i * 4 ]     = p[ i * 3 + 2 ];
         pBits[ i * 4 + 1 ] = p[ i * 3 + 1 ];
         pBits[ i * 4 + 2 ] = p[ i * 3 ];
         pBits[ i * 4 + 3 ] = 0;
      }
      if( ! ( nStyle & WS_CLIPCHILDREN ) )               /* gtwvt paints around it */
         SetWindowLongPtrW( hParent, GWL_STYLE, nStyle | WS_CLIPCHILDREN );
      if( pImg->hWnd && GetParent( pImg->hWnd ) != hParent )
         ht_img_free( pImg );
      if( pImg->pBits )
         hb_xfree( pImg->pBits );
      pImg->pBits = pBits;
      pImg->iW = iW;
      pImg->iH = iH;
      if( ! pImg->hWnd )
      {
         pImg->hWnd = CreateWindowExW( 0, L"HTImage", L"", WS_CHILD | WS_CLIPSIBLINGS,
                                       iX, iY, iW, iH, hParent, NULL, GetModuleHandleW( NULL ), NULL );
         if( pImg->hWnd )
            SetWindowLongPtrW( pImg->hWnd, GWLP_USERDATA, ( LONG_PTR ) pImg );
      }
      if( pImg->hWnd )
      {
         SetWindowPos( pImg->hWnd, HWND_TOP, iX, iY, iW, iH, SWP_NOACTIVATE | SWP_SHOWWINDOW );
         InvalidateRect( pImg->hWnd, NULL, FALSE );
         fOk = HB_TRUE;
      }
   }
   hb_retl( fOk );
}

HB_FUNC( HT_IMAGEHIDE )
{
   int iId = hb_parni( 1 ), i;

   for( i = 1; i <= HT_IMG_MAX; ++i )
   {
      if( iId == 0 || iId == i )
         ht_img_free( &s_img[ i - 1 ] );
   }
}

HB_FUNC( HT_CELLSIZE )
{
   HWND hParent = ht_img_parent();
   PHB_ITEM pRet = hb_itemArrayNew( 2 );
   int iCellW = 0, iCellH = 0, iX0, iY0;
   RECT rc;

   if( hParent && GetClientRect( hParent, &rc ) )
      ht_img_grid( rc.right, rc.bottom, &iCellW, &iCellH, &iX0, &iY0 );
   hb_arraySetNI( pRet, 1, iCellW );
   hb_arraySetNI( pRet, 2, iCellH );
   hb_itemReturnRelease( pRet );
}

#else /* X11 */

#if defined( __has_include )
#  if __has_include( <X11/Xlib.h> )
#     define HT_IMG_X11
#  endif
#endif

#if defined( HT_IMG_X11 )

#include <X11/Xlib.h>
#include <X11/Xutil.h>
#include <string.h>

typedef struct
{
   Window win;
   Window parent;
} HT_IMG;

static HT_IMG    s_img[ HT_IMG_MAX ];
static Display * s_dpy = NULL;
static HB_BOOL   s_fTried = HB_FALSE;
static HB_BOOL   s_fXError = HB_FALSE;

static int ht_img_xerror( Display * dpy, XErrorEvent * e )
{
   HB_SYMBOL_UNUSED( dpy );
   HB_SYMBOL_UNUSED( e );
   s_fXError = HB_TRUE;
   return 0;
}

static Display * ht_img_display( void )
{
   if( ! s_fTried )
   {
      s_fTried = HB_TRUE;
      s_dpy = XOpenDisplay( NULL );
   }
   return s_dpy;
}

/* the window titled szTitle under win, nDepth levels down (window manager frames) */
static Window ht_img_find( Display * dpy, Window win, const char * szTitle, int nDepth )
{
   XTextProperty text;
   Window found = None, root, parent, * aChildren = NULL;
   unsigned int nChildren = 0, i;

   /* XGetWMName: gtxwc stores WM_NAME as UTF8_STRING, XFetchName reads only STRING */
   if( XGetWMName( dpy, win, &text ) && text.value )
   {
      if( text.format == 8 && text.nitems == strlen( szTitle ) &&
          memcmp( text.value, szTitle, text.nitems ) == 0 )
         found = win;
      XFree( text.value );
   }
   if( found == None && nDepth > 0 && XQueryTree( dpy, win, &root, &parent, &aChildren, &nChildren ) )
   {
      for( i = 0; i < nChildren && found == None; ++i )
         found = ht_img_find( dpy, aChildren[ i ], szTitle, nDepth - 1 );
      if( aChildren )
         XFree( aChildren );
   }
   return found;
}

static Window ht_img_parent( Display * dpy )
{
   HB_GT_INFO gtInfo;
   Window win = None;

   memset( &gtInfo, 0, sizeof( gtInfo ) );
   gtInfo.pResult = hb_itemNew( NULL );
   hb_gtInfo( HB_GTI_WINTITLE, &gtInfo );
   if( hb_itemGetCLen( gtInfo.pResult ) > 0 )
      win = ht_img_find( dpy, DefaultRootWindow( dpy ), hb_itemGetCPtr( gtInfo.pResult ), 3 );
   hb_itemRelease( gtInfo.pResult );
   return win;
}

/* bits of a TrueColor mask: shift of the lowest bit and the number of bits */
static void ht_img_mask( unsigned long ulMask, int * piShift, int * piBits )
{
   *piShift = *piBits = 0;
   while( ulMask && ! ( ulMask & 1 ) )
   {
      ulMask >>= 1;
      ( *piShift )++;
   }
   while( ulMask & 1 )
   {
      ulMask >>= 1;
      ( *piBits )++;
   }
}

static void ht_img_free( Display * dpy, HT_IMG * pImg )
{
   if( pImg->win != None )
   {
      XDestroyWindow( dpy, pImg->win );
      pImg->win = None;
   }
}

HB_FUNC( HT_IMAGEAVAILABLE )
{
   Display * dpy = ht_img_display();
   HB_BOOL fOk = HB_FALSE;

   if( dpy )
   {
      XErrorHandler old = XSetErrorHandler( ht_img_xerror );

      fOk = ht_img_parent( dpy ) != None;
      XSync( dpy, False );
      XSetErrorHandler( old );
   }
   hb_retl( fOk );
}

HB_FUNC( HT_IMAGESHOW )
{
   Display * dpy = ht_img_display();
   const char * szRGB;
   int iId, iW, iH, iCellW, iCellH, iX0, iY0;
   HB_BOOL fOk = HB_FALSE;

   if( dpy && ht_img_args( &iId, &szRGB, &iW, &iH ) )
   {
      XErrorHandler old = XSetErrorHandler( ht_img_xerror );
      Window parent = ht_img_parent( dpy );
      XWindowAttributes wa;

      s_fXError = HB_FALSE;
      if( parent != None && XGetWindowAttributes( dpy, parent, &wa ) &&
          wa.visual->class == TrueColor && wa.depth >= 15 &&
          ht_img_grid( wa.width, wa.height, &iCellW, &iCellH, &iX0, &iY0 ) )
      {
         HT_IMG * pImg = &s_img[ iId - 1 ];
         const unsigned char * p = ( const unsigned char * ) szRGB;
         int iX = hb_parni( 6 ) * iCellW, iY = hb_parni( 5 ) * iCellH;   /* gtxwc draws from 0,0 */
         int iRS, iRB, iGS, iGB, iBS, iBB, x, y;
         char * pData = ( char * ) malloc( ( size_t ) iW * iH * 4 );   /* XDestroyImage frees it */
         XImage * img;

         HB_SYMBOL_UNUSED( iX0 );
         HB_SYMBOL_UNUSED( iY0 );
         ht_img_mask( wa.visual->red_mask, &iRS, &iRB );
         ht_img_mask( wa.visual->green_mask, &iGS, &iGB );
         ht_img_mask( wa.visual->blue_mask, &iBS, &iBB );
         img = pData ? XCreateImage( dpy, wa.visual, wa.depth, ZPixmap, 0, pData, iW, iH, 32, 0 ) : NULL;
         if( img )
         {
            Pixmap pix;
            GC gc;

            for( y = 0; y < iH; ++y )
            {
               for( x = 0; x < iW; ++x, p += 3 )
                  XPutPixel( img, x, y, ( ( unsigned long ) ( p[ 0 ] >> ( 8 - iRB ) ) << iRS ) |
                                        ( ( unsigned long ) ( p[ 1 ] >> ( 8 - iGB ) ) << iGS ) |
                                        ( ( unsigned long ) ( p[ 2 ] >> ( 8 - iBB ) ) << iBS ) );
            }
            if( pImg->win != None && pImg->parent != parent )
               ht_img_free( dpy, pImg );
            if( pImg->win == None )
            {
               XSetWindowAttributes swa;

               memset( &swa, 0, sizeof( swa ) );
               swa.colormap = wa.colormap;
               swa.border_pixel = 0;
               pImg->win = XCreateWindow( dpy, parent, iX, iY, iW, iH, 0, wa.depth, InputOutput,
                                          wa.visual, CWColormap | CWBorderPixel, &swa );
               pImg->parent = parent;
            }
            pix = XCreatePixmap( dpy, pImg->win, iW, iH, wa.depth );
            gc = XCreateGC( dpy, pix, 0, NULL );
            XPutImage( dpy, pix, gc, img, 0, 0, 0, 0, iW, iH );
            XFreeGC( dpy, gc );
            XDestroyImage( img );
            /* the background: the server repaints it on every expose */
            XSetWindowBackgroundPixmap( dpy, pImg->win, pix );
            XFreePixmap( dpy, pix );
            XMoveResizeWindow( dpy, pImg->win, iX, iY, iW, iH );
            XMapRaised( dpy, pImg->win );
            XClearWindow( dpy, pImg->win );
            XSync( dpy, False );
            fOk = ! s_fXError;
         }
         else if( pData )
            free( pData );
      }
      XSync( dpy, False );
      XSetErrorHandler( old );
   }
   hb_retl( fOk );
}

HB_FUNC( HT_IMAGEHIDE )
{
   Display * dpy = ht_img_display();
   int iId = hb_parni( 1 ), i;

   if( dpy )
   {
      XErrorHandler old = XSetErrorHandler( ht_img_xerror );

      for( i = 1; i <= HT_IMG_MAX; ++i )
      {
         if( iId == 0 || iId == i )
            ht_img_free( dpy, &s_img[ i - 1 ] );
      }
      XSync( dpy, False );
      XSetErrorHandler( old );
   }
}

HB_FUNC( HT_CELLSIZE )
{
   PHB_ITEM pRet = hb_itemArrayNew( 2 );
   int iCellW = 0, iCellH = 0, iX0, iY0;

   ht_img_grid( 0, 0, &iCellW, &iCellH, &iX0, &iY0 );
   hb_arraySetNI( pRet, 1, iCellW );
   hb_arraySetNI( pRet, 2, iCellH );
   hb_itemReturnRelease( pRet );
}

#else /* neither Windows nor X11 headers */

HB_FUNC( HT_IMAGEAVAILABLE ) { hb_retl( HB_FALSE ); }
HB_FUNC( HT_IMAGESHOW )      { hb_retl( HB_FALSE ); }
HB_FUNC( HT_IMAGEHIDE )      { }
HB_FUNC( HT_CELLSIZE )
{
   PHB_ITEM pRet = hb_itemArrayNew( 2 );

   hb_itemReturnRelease( pRet );
}

#endif /* HT_IMG_X11 */

#endif /* HB_OS_WIN */
