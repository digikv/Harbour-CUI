/*
 * ht_imgfile.c - picture files for HTImage: JPG, PNG, BMP, GIF (first frame),
 * TGA, PSD, PNM decoded by stb_image (public domain / MIT, vendored as
 * stb_image.h), the same on every platform (gtwvt, gtxwc, Harbour-GUI, Android).
 *
 *   HT_IMAGEDECODE( cBytes ) -> { cRGB, nWidth, nHeight } | NIL
 *        the file's bytes (hb_MemoRead / hb_vfLoad / a memo field) as RGB
 *        pixels, 3 bytes each, rows top down; transparent pixels are blended
 *        onto nBackRGB (3rd parameter, 0xRRGGBB, default white)
 *   HT_IMAGEINFO( cBytes ) -> { nWidth, nHeight } | NIL   (header only)
 *   HT_IMAGESCALE( cRGB, nW, nH, nOutW, nOutH [, nMode, nBackRGB ] ) -> cRGB
 *        nOutW x nOutH pixels: nMode 0 = fit (aspect kept, centered on
 *        nBackRGB), 1 = stretch, 2 = fill (aspect kept, cropped), 3 = fit
 *        but never enlarged. Smaller = area average, larger = bilinear.
 *
 * Nothing here talks to a window: the pixels go to HT_IMAGESHOW (ht_image.c)
 * or to the GUI backend.
 */

#include <string.h>

#include "hbapi.h"
#include "hbapiitm.h"

/* stb calls realloc with NULL (a PNG's first IDAT); hb_xrealloc() does not take it */
static void * ht_img_realloc( void * p, size_t n )
{
   if( n == 0 )
      n = 1;
   return p ? hb_xrealloc( p, n ) : hb_xgrab( n );
}

#define STBI_MALLOC( sz )        hb_xgrab( ( sz ) ? ( sz ) : 1 )
#define STBI_REALLOC( p, sz )    ht_img_realloc( p, sz )
#define STBI_FREE( p )           do { if( p ) hb_xfree( p ); } while( 0 )
#define STBI_NO_STDIO
#define STBI_NO_HDR
#define STBI_NO_LINEAR
#define STBI_NO_PIC
#define STB_IMAGE_STATIC
#define STB_IMAGE_IMPLEMENTATION

#if defined( __GNUC__ )
#  pragma GCC diagnostic push
#  pragma GCC diagnostic ignored "-Wunused-function"
#  pragma GCC diagnostic ignored "-Wsign-compare"
#  pragma GCC diagnostic ignored "-Wunused-parameter"
#  pragma GCC diagnostic ignored "-Wimplicit-fallthrough"
#  pragma GCC diagnostic ignored "-Wmissing-field-initializers"
#  pragma GCC diagnostic ignored "-Wtype-limits"
#  pragma GCC diagnostic ignored "-Wshadow"
#  pragma GCC diagnostic ignored "-Wcast-qual"
#  pragma GCC diagnostic ignored "-Wconversion"
#elif defined( _MSC_VER )
#  pragma warning( push )
#  pragma warning( disable : 4244 4245 4456 4457 4701 4702 4127 4100 4505 )
#endif

#include "stb_image.h"

#if defined( __GNUC__ )
#  pragma GCC diagnostic pop
#elif defined( _MSC_VER )
#  pragma warning( pop )
#endif

#define HT_IMG_MAXPIX  ( 64 * 1024 * 1024 )   /* 64 Mpx: a bigger picture is refused */

static HB_U32 ht_img_back( int iParam, HB_U32 nDefault )
{
   return HB_ISNUM( iParam ) ? ( HB_U32 ) hb_parnl( iParam ) & 0xFFFFFF : nDefault;
}

HB_FUNC( HT_IMAGEINFO )
{
   int w = 0, h = 0, n = 0;

   if( hb_parclen( 1 ) > 0 && hb_parclen( 1 ) < 0x7FFFFFFF &&
       stbi_info_from_memory( ( const stbi_uc * ) hb_parc( 1 ), ( int ) hb_parclen( 1 ), &w, &h, &n ) &&
       w > 0 && h > 0 )
   {
      PHB_ITEM pRet = hb_itemArrayNew( 2 );
      hb_arraySetNI( pRet, 1, w );
      hb_arraySetNI( pRet, 2, h );
      hb_itemReturnRelease( pRet );
   }
   else
      hb_ret();
}

HB_FUNC( HT_IMAGEDECODE )
{
   int w = 0, h = 0, n = 0;
   stbi_uc * pix = NULL;
   HB_SIZE nLen = hb_parclen( 1 );

   if( nLen > 0 && nLen < 0x7FFFFFFF &&
       stbi_info_from_memory( ( const stbi_uc * ) hb_parc( 1 ), ( int ) nLen, &w, &h, &n ) &&
       w > 0 && h > 0 && ( HB_SIZE ) w * ( HB_SIZE ) h <= HT_IMG_MAXPIX )
      pix = stbi_load_from_memory( ( const stbi_uc * ) hb_parc( 1 ), ( int ) nLen, &w, &h, &n, 4 );

   if( pix )
   {
      HB_U32 back = ht_img_back( 2, 0xFFFFFF );
      int br = ( int ) ( back >> 16 ) & 0xFF, bg = ( int ) ( back >> 8 ) & 0xFF, bb = ( int ) back & 0xFF;
      HB_SIZE nPix = ( HB_SIZE ) w * ( HB_SIZE ) h, i;
      char * rgb = ( char * ) hb_xgrab( nPix * 3 + 1 );
      PHB_ITEM pRet = hb_itemArrayNew( 3 );

      for( i = 0; i < nPix; ++i )
      {
         const stbi_uc * s = pix + i * 4;
         int a = s[ 3 ];
         unsigned char * d = ( unsigned char * ) rgb + i * 3;
         if( a == 255 )
         {
            d[ 0 ] = s[ 0 ]; d[ 1 ] = s[ 1 ]; d[ 2 ] = s[ 2 ];
         }
         else
         {
            d[ 0 ] = ( unsigned char ) ( ( s[ 0 ] * a + br * ( 255 - a ) + 127 ) / 255 );
            d[ 1 ] = ( unsigned char ) ( ( s[ 1 ] * a + bg * ( 255 - a ) + 127 ) / 255 );
            d[ 2 ] = ( unsigned char ) ( ( s[ 2 ] * a + bb * ( 255 - a ) + 127 ) / 255 );
         }
      }
      stbi_image_free( pix );
      hb_arraySetCLPtr( pRet, 1, rgb, nPix * 3 );
      hb_arraySetNI( pRet, 2, w );
      hb_arraySetNI( pRet, 3, h );
      hb_itemReturnRelease( pRet );
   }
   else
      hb_ret();
}

/* one output pixel = the average of the source area it covers (smaller) or
   bilinear between the four nearest source pixels (larger) */
static void ht_img_resample( const unsigned char * src, int sw, int sh,
                             unsigned char * dst, int dstride, int dw, int dh )
{
   double fx = ( double ) sw / dw, fy = ( double ) sh / dh;
   int x, y;

   for( y = 0; y < dh; ++y )
   {
      unsigned char * d = dst + ( HB_SIZE ) y * dstride;
      for( x = 0; x < dw; ++x, d += 3 )
      {
         if( fx > 1.0 || fy > 1.0 )
         {
            int x0 = ( int ) ( x * fx ), x1 = ( int ) ( ( x + 1 ) * fx );
            int y0 = ( int ) ( y * fy ), y1 = ( int ) ( ( y + 1 ) * fy );
            unsigned long r = 0, g = 0, b = 0, cnt = 0;
            int xx, yy;
            if( x1 <= x0 ) x1 = x0 + 1;
            if( y1 <= y0 ) y1 = y0 + 1;
            if( x1 > sw ) x1 = sw;
            if( y1 > sh ) y1 = sh;
            for( yy = y0; yy < y1; ++yy )
            {
               const unsigned char * s = src + ( ( HB_SIZE ) yy * sw + x0 ) * 3;
               for( xx = x0; xx < x1; ++xx, s += 3 )
               {
                  r += s[ 0 ]; g += s[ 1 ]; b += s[ 2 ]; ++cnt;
               }
            }
            if( cnt == 0 ) cnt = 1;
            d[ 0 ] = ( unsigned char ) ( r / cnt );
            d[ 1 ] = ( unsigned char ) ( g / cnt );
            d[ 2 ] = ( unsigned char ) ( b / cnt );
         }
         else
         {
            double sx = ( x + 0.5 ) * fx - 0.5, sy = ( y + 0.5 ) * fy - 0.5;
            int ix, iy, ix1, iy1, c;
            double ax, ay;
            if( sx < 0 ) sx = 0;
            if( sy < 0 ) sy = 0;
            ix = ( int ) sx; iy = ( int ) sy;
            ax = sx - ix; ay = sy - iy;
            ix1 = ix + 1 < sw ? ix + 1 : sw - 1;
            iy1 = iy + 1 < sh ? iy + 1 : sh - 1;
            for( c = 0; c < 3; ++c )
            {
               double p00 = src[ ( ( HB_SIZE ) iy * sw + ix ) * 3 + c ];
               double p01 = src[ ( ( HB_SIZE ) iy * sw + ix1 ) * 3 + c ];
               double p10 = src[ ( ( HB_SIZE ) iy1 * sw + ix ) * 3 + c ];
               double p11 = src[ ( ( HB_SIZE ) iy1 * sw + ix1 ) * 3 + c ];
               double v = ( p00 * ( 1 - ax ) + p01 * ax ) * ( 1 - ay ) + ( p10 * ( 1 - ax ) + p11 * ax ) * ay;
               d[ c ] = ( unsigned char ) ( v + 0.5 );
            }
         }
      }
   }
}

HB_FUNC( HT_IMAGESCALE )
{
   const unsigned char * src = ( const unsigned char * ) hb_parc( 1 );
   int sw = hb_parni( 2 ), sh = hb_parni( 3 );
   int ow = hb_parni( 4 ), oh = hb_parni( 5 );
   int mode = hb_parni( 6 );
   HB_U32 back = ht_img_back( 7, 0 );

   if( src == NULL || sw <= 0 || sh <= 0 || ow <= 0 || oh <= 0 ||
       hb_parclen( 1 ) < ( HB_SIZE ) sw * ( HB_SIZE ) sh * 3 ||
       ( HB_SIZE ) ow * ( HB_SIZE ) oh > HT_IMG_MAXPIX )
   {
      hb_ret();
      return;
   }
   else
   {
      HB_SIZE nOut = ( HB_SIZE ) ow * ( HB_SIZE ) oh * 3, i;
      unsigned char * out = ( unsigned char * ) hb_xgrab( nOut + 1 );
      int dw = ow, dh = oh, dx = 0, dy = 0;
      const unsigned char * s = src;
      int cw = sw, ch = sh;
      unsigned char * crop = NULL;

      for( i = 0; i < nOut; i += 3 )
      {
         out[ i ] = ( unsigned char ) ( back >> 16 );
         out[ i + 1 ] = ( unsigned char ) ( back >> 8 );
         out[ i + 2 ] = ( unsigned char ) back;
      }

      if( mode == 0 || mode == 3 )            /* fit: the whole picture */
      {
         if( ( double ) sw * oh > ( double ) sh * ow )
         {
            dw = ow;
            dh = ( int ) ( ( double ) sh * ow / sw + 0.5 );
         }
         else
         {
            dh = oh;
            dw = ( int ) ( ( double ) sw * oh / sh + 0.5 );
         }
         if( mode == 3 && sw <= ow && sh <= oh )
         {
            dw = sw;
            dh = sh;
         }
         if( dw < 1 ) dw = 1;
         if( dh < 1 ) dh = 1;
         dx = ( ow - dw ) / 2;
         dy = ( oh - dh ) / 2;
      }
      else if( mode == 2 )                    /* fill: crop the source to the aspect */
      {
         int y;
         if( ( double ) sw * oh > ( double ) sh * ow )
            cw = ( int ) ( ( double ) sh * ow / oh + 0.5 );
         else
            ch = ( int ) ( ( double ) sw * oh / ow + 0.5 );
         if( cw < 1 ) cw = 1;
         if( ch < 1 ) ch = 1;
         crop = ( unsigned char * ) hb_xgrab( ( HB_SIZE ) cw * ch * 3 + 1 );
         for( y = 0; y < ch; ++y )
            memcpy( crop + ( HB_SIZE ) y * cw * 3,
                    src + ( ( HB_SIZE ) ( y + ( sh - ch ) / 2 ) * sw + ( sw - cw ) / 2 ) * 3,
                    ( HB_SIZE ) cw * 3 );
         s = crop;
      }

      ht_img_resample( s, cw, ch, out + ( ( HB_SIZE ) dy * ow + dx ) * 3, ow * 3, dw, dh );
      if( crop )
         hb_xfree( crop );
      hb_retclen_buffer( ( char * ) out, nOut );
   }
}
