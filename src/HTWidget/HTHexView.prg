/** @class HTHexView
 * Bytes as hex and text: "0000012A  4D 5A 90 00 ...  MZ..". 16 bytes a row
 * (8 when narrow). The data is a string (setData) or a file (loadFile: read
 * in blocks as they are shown, any size).
 *
 * Keys: arrows (a byte, a row), PgUp/PgDn, Home/End (the row), Ctrl-PgUp /
 * Ctrl-PgDn (the start / the end), Tab: the hex or the text column;
 * F7 finds text or hex bytes ("4D 5A", "0x4D5A"), Shift-F7 again;
 * F5 goes to an offset (hex with 0x or h, else decimal).
 *
 *   setData( c ), loadFile( cFile ) -> lOk, size(), byteAt( nOffset )
 *   (0-based), position(), setPosition( n ), bytesPerRow(), rowText( nRow ),
 *   find( cBytes, [lNext] ) -> offset or -1, ht_hexParse( c ) -> bytes / NIL,
 *   statusText(), onCursor {| nOffset | }
 * @extends HTWidget
 */

#include "hbtui.ch"
#include "inkey.ch"
#include "fileio.ch"

#define _HV_BLOCK  65536

CLASS HTHexView FROM HTWidget

PROTECTED:
    DATA Fdata                      /* the bytes (setData), NIL = a file */
    DATA Ffile      INIT ""
    DATA FhFile
    DATA Fsize      INIT 0
    DATA FcBlock    INIT ""         /* the block of the file read last */
    DATA FnBlock    INIT -1         /* its offset */
    DATA Fpos       INIT 0          /* the byte on the cursor, 0-based */
    DATA FtopRow    INIT 0
    DATA FlText     INIT .F.        /* the cursor in the text column */
    DATA Ffind      INIT ""
    DATA FcFindIn   INIT ""

    METHOD closeFile()
    METHOD repaintSelf()
    METHOD rows()                   INLINE Max( 1, ::Fheight )

PUBLIC:
    METHOD new( parent )
    METHOD destroy()
    METHOD setData( c )
    METHOD loadFile( cFile )
    METHOD fileName()               INLINE ::Ffile
    METHOD size()                   INLINE ::Fsize
    METHOD bytes( nOffset, nLen )
    METHOD byteAt( nOffset )
    METHOD position()               INLINE ::Fpos
    METHOD setPosition( n )
    METHOD bytesPerRow( nW )
    METHOD rowText( nRow, nW )
    METHOD find( cBytes, lNext )
    METHOD askFind()
    METHOD askGoTo()
    METHOD statusText()
    METHOD inTextColumn()           INLINE ::FlText
    METHOD handleKey( nKey )
    METHOD paintEvent( event )
    METHOD keyEvent( keyEvent )
    METHOD mouseEvent( eventMouse )

    PROPERTY onCursor READWRITE

ENDCLASS

METHOD new( parent ) CLASS HTHexView
    ::super:new( parent )
    ::setFocusPolicy( HT_FOCUS_STRONG )
    ::FisVisible := .T.
RETURN self

METHOD PROCEDURE destroy() CLASS HTHexView
    ::closeFile()
    ::super:destroy()
RETURN

METHOD PROCEDURE closeFile() CLASS HTHexView
    IF ::FhFile != NIL
        hb_vfClose( ::FhFile )
        ::FhFile := NIL
    ENDIF
    ::FcBlock := ""
    ::FnBlock := -1
RETURN

METHOD PROCEDURE setData( c ) CLASS HTHexView
    ::closeFile()
    ::Ffile := ""
    ::Fdata := hb_defaultValue( c, "" )
    ::Fsize := hb_BLen( ::Fdata )
    ::Fpos := 0
    ::FtopRow := 0
    ::repaintSelf()
RETURN

/* a file, read as it is shown; .F. when it cannot be opened */
METHOD FUNCTION loadFile( cFile ) CLASS HTHexView

    LOCAL h := hb_vfOpen( cFile, FO_READ + FO_SHARED )

    IF h == NIL
        RETURN .F.
    ENDIF
    ::closeFile()
    ::Fdata := NIL
    ::FhFile := h
    ::Ffile := cFile
    ::Fsize := hb_vfSize( h )
    ::Fpos := 0
    ::FtopRow := 0
    ::repaintSelf()

RETURN .T.

/* nLen bytes from nOffset (0-based), fewer at the end */
METHOD FUNCTION bytes( nOffset, nLen ) CLASS HTHexView

    LOCAL c := "", nB, nTake, cBuf

    IF nOffset < 0 .OR. nOffset >= ::Fsize .OR. nLen <= 0
        RETURN ""
    ENDIF
    nLen := Min( nLen, ::Fsize - nOffset )
    IF ::Fdata != NIL
        RETURN hb_BSubStr( ::Fdata, nOffset + 1, nLen )
    ENDIF
    DO WHILE nLen > 0
        nB := Int( nOffset / _HV_BLOCK ) * _HV_BLOCK
        IF nB != ::FnBlock
            hb_vfSeek( ::FhFile, nB, FS_SET )
            cBuf := hb_vfReadLen( ::FhFile, _HV_BLOCK )
            ::FcBlock := IIF( HB_ISSTRING( cBuf ), cBuf, "" )
            ::FnBlock := nB
        ENDIF
        nTake := Min( nLen, nB + hb_BLen( ::FcBlock ) - nOffset )
        IF nTake <= 0
            EXIT
        ENDIF
        c += hb_BSubStr( ::FcBlock, nOffset - nB + 1, nTake )
        nOffset += nTake
        nLen -= nTake
    ENDDO

RETURN c

/* the byte at an offset (0..255), -1 outside */
METHOD FUNCTION byteAt( nOffset ) CLASS HTHexView

    LOCAL c := ::bytes( nOffset, 1 )

RETURN IIF( hb_BLen( c ) == 1, hb_BCode( c ), -1 )

METHOD PROCEDURE setPosition( n ) CLASS HTHexView

    LOCAL nPer := ::bytesPerRow()

    ::Fpos := Max( 0, Min( n, ::Fsize - 1 ) )
    IF Int( ::Fpos / nPer ) < ::FtopRow
        ::FtopRow := Int( ::Fpos / nPer )
    ELSEIF Int( ::Fpos / nPer ) >= ::FtopRow + ::rows()
        ::FtopRow := Int( ::Fpos / nPer ) - ::rows() + 1
    ENDIF
    IF ::FonCursor != NIL
        Eval( ::FonCursor, ::Fpos )
    ENDIF
    ::repaintSelf()

RETURN

/* 16 bytes a row when 76 columns fit, else 8 */
METHOD FUNCTION bytesPerRow( nW ) CLASS HTHexView
RETURN IIF( hb_defaultValue( nW, ::Fwidth ) >= 76 .OR. hb_defaultValue( nW, ::Fwidth ) <= 0, 16, 8 )

/* a row: the offset, the bytes in hex, the bytes as text */
METHOD FUNCTION rowText( nRow, nW ) CLASS HTHexView

    LOCAL nPer := ::bytesPerRow( nW ), nOff := nRow * nPer, c := ::bytes( nOff, nPer ), i, n
    LOCAL cHex := "", cTxt := ""

    IF hb_BLen( c ) == 0
        RETURN ""
    ENDIF
    FOR i := 1 TO nPer
        IF i <= hb_BLen( c )
            n := hb_BCode( hb_BSubStr( c, i, 1 ) )
            cHex += hb_NumToHex( n, 2 ) + " "
            cTxt += IIF( n >= 32 .AND. n < 127, Chr( n ), "." )
        ELSE
            cHex += "   "
        ENDIF
        IF i == nPer / 2
            cHex += " "
        ENDIF
    NEXT

RETURN hb_NumToHex( nOff, 8 ) + "  " + cHex + " " + cTxt

/* the next place of cBytes from the cursor (lNext: after it); -1 = none */
METHOD FUNCTION find( cBytes, lNext ) CLASS HTHexView

    LOCAL nFrom := ::Fpos + IIF( hb_defaultValue( lNext, .T. ), 1, 0 ), nLen := hb_BLen( cBytes ), c, n
    LOCAL nChunk := 1048576

    IF nLen == 0
        RETURN -1
    ENDIF
    ::FcFindIn := cBytes
    DO WHILE nFrom < ::Fsize
        c := ::bytes( nFrom, nChunk + nLen - 1 )
        n := hb_BAt( cBytes, c )
        IF n > 0
            ::setPosition( nFrom + n - 1 )
            RETURN nFrom + n - 1
        ENDIF
        nFrom += nChunk
    ENDDO

RETURN -1

/* F7: text, or hex bytes */
METHOD PROCEDURE askFind() CLASS HTHexView

    LOCAL c := ht_hexAsk( "Find", "Text, or hex bytes (4D 5A):", ::Ffind ), cBytes

    IF c == NIL .OR. Empty( c )
        RETURN
    ENDIF
    ::Ffind := c
    cBytes := ht_hexParse( c )
    IF cBytes == NIL
        cBytes := c                     /* the text as it is (UTF-8) */
    ENDIF
    IF ::find( cBytes, .F. ) < 0
        HTToast():show( "Not found: " + c, 1500, HT_CLR_TOAST_INFO )
    ENDIF

RETURN

/* F5: an offset */
METHOD PROCEDURE askGoTo() CLASS HTHexView

    LOCAL c := ht_hexAsk( "Go to", "Offset (0x1A0, 1A0h or 416):", "" ), n

    IF c == NIL .OR. Empty( c )
        RETURN
    ENDIF
    c := Upper( AllTrim( c ) )
    DO CASE
    CASE Left( c, 2 ) == "0X" ; n := hb_HexToNum( SubStr( c, 3 ) )
    CASE Right( c, 1 ) == "H" ; n := hb_HexToNum( Left( c, Len( c ) - 1 ) )
    OTHERWISE                 ; n := Val( c )
    ENDCASE
    ::setPosition( n )

RETURN

METHOD FUNCTION statusText() CLASS HTHexView

    LOCAL n := ::byteAt( ::Fpos )

    IF ::Fsize == 0
        RETURN "empty"
    ENDIF

RETURN "Offset " + hb_NumToHex( ::Fpos, 8 ) + "h (" + hb_ntos( ::Fpos ) + ")   byte " + hb_NumToHex( n, 2 ) + "h = " + ;
       hb_ntos( n ) + "   size " + hb_ntos( ::Fsize )

METHOD FUNCTION handleKey( nKey ) CLASS HTHexView

    LOCAL nPer := ::bytesPerRow()

    SWITCH nKey
    CASE K_LEFT      ; ::setPosition( ::Fpos - 1 ) ; EXIT
    CASE K_RIGHT     ; ::setPosition( ::Fpos + 1 ) ; EXIT
    CASE K_UP        ; IIF( ::Fpos >= nPer, ::setPosition( ::Fpos - nPer ), NIL ) ; EXIT
    CASE K_DOWN      ; IIF( ::Fpos + nPer < ::Fsize, ::setPosition( ::Fpos + nPer ), NIL ) ; EXIT
    CASE K_PGUP      ; ::FtopRow := Max( 0, ::FtopRow - ::rows() ) ; ::setPosition( Max( ::Fpos % nPer, ::Fpos - nPer * ::rows() ) ) ; EXIT
    CASE K_PGDN
        IF ::Fpos + nPer < ::Fsize
            ::FtopRow += ::rows()
            ::setPosition( Min( ::Fpos + nPer * ::rows(), ::Fsize - 1 ) )
        ENDIF
        EXIT
    CASE K_HOME      ; ::setPosition( ::Fpos - ::Fpos % nPer ) ; EXIT
    CASE K_END       ; ::setPosition( ::Fpos - ::Fpos % nPer + nPer - 1 ) ; EXIT
    CASE K_CTRL_PGUP ; ::setPosition( 0 ) ; EXIT
    CASE K_CTRL_PGDN ; ::setPosition( ::Fsize - 1 ) ; EXIT
    CASE K_TAB       ; ::FlText := ! ::FlText ; ::repaintSelf() ; EXIT
    CASE K_F7        ; ::askFind() ; EXIT
    CASE K_SH_F7
        IF ! Empty( ::FcFindIn ) .AND. ::find( ::FcFindIn, .T. ) < 0
            HTToast():show( "No more", 1200, HT_CLR_TOAST_INFO )
        ENDIF
        EXIT
    CASE K_F5        ; ::askGoTo() ; EXIT
    OTHERWISE
        RETURN .F.
    ENDSWITCH

RETURN .T.

METHOD PROCEDURE keyEvent( keyEvent ) CLASS HTHexView
    IF ::handleKey( keyEvent:key )
        keyEvent:accept()
    ENDIF
RETURN

/* a click on a byte (in the hex or the text column) */
METHOD PROCEDURE mouseEvent( eventMouse ) CLASS HTHexView

    LOCAL nPer := ::bytesPerRow(), nCol := eventMouse:mouseCol, nByte := -1, nTxt := 10 + nPer * 3 + 2

    DO CASE
    CASE eventMouse:nKey == K_MWFORWARD
        ::handleKey( K_UP ) ; ::handleKey( K_UP ) ; ::handleKey( K_UP )
    CASE eventMouse:nKey == K_MWBACKWARD
        ::handleKey( K_DOWN ) ; ::handleKey( K_DOWN ) ; ::handleKey( K_DOWN )
    CASE eventMouse:nKey == K_LBUTTONDOWN
        IF nCol >= nTxt .AND. nCol < nTxt + nPer
            nByte := nCol - nTxt
            ::FlText := .T.
        ELSEIF nCol >= 10 .AND. nCol < nTxt - 1
            nCol -= 10
            IF nCol >= nPer / 2 * 3
                nCol--
            ENDIF
            nByte := Int( nCol / 3 )
            ::FlText := .F.
        ENDIF
        IF nByte >= 0 .AND. nByte < nPer
            ::setPosition( ( ::FtopRow + eventMouse:mouseRow ) * nPer + nByte )
        ENDIF
    ENDCASE

RETURN

METHOD PROCEDURE paintEvent( event ) CLASS HTHexView

    LOCAL nRows := MaxRow() + 1, nW := MaxCol() + 1, nPer := ::bytesPerRow( nW ), r, nRow, nCur, nCol
    LOCAL cNorm := HTTheme():getColor( HT_CLR_LIST_NORMAL ), cOff := HTTheme():getColor( HT_CLR_GET_READONLY )
    LOCAL cSel := HTTheme():getColor( HT_CLR_LIST_SELECTED ), cDim := HTTheme():getColor( HT_CLR_LIST_SEL_UNFOC ), c, n

    HB_SYMBOL_UNUSED( event )
    FOR r := 0 TO nRows - 1
        nRow := ::FtopRow + r
        c := ::rowText( nRow, nW )
        DispOutAt( r, 0, PadR( Left( c, nW ), nW ), cNorm )
        IF ! Empty( c )
            DispOutAt( r, 0, Left( c, 8 ), cOff )
        ENDIF
    NEXT
    IF ::Fsize > 0                                   /* the cursor: in both columns */
        nCur := Int( ::Fpos / nPer ) - ::FtopRow
        IF nCur >= 0 .AND. nCur < nRows
            n := ::Fpos % nPer
            nCol := 10 + n * 3 + IIF( n >= nPer / 2, 1, 0 )
            c := ::byteAt( ::Fpos )
            IF nCol + 1 < nW
                DispOutAt( nCur, nCol, hb_NumToHex( c, 2 ), IIF( ::FlText .OR. ! ::hasFocus(), cDim, cSel ) )
            ENDIF
            nCol := 10 + nPer * 3 + 2 + n
            IF nCol < nW
                DispOutAt( nCur, nCol, IIF( c >= 32 .AND. c < 127, Chr( c ), "." ), IIF( ::FlText .AND. ::hasFocus(), cSel, cDim ) )
            ENDIF
        ENDIF
    ENDIF

RETURN

METHOD PROCEDURE repaintSelf() CLASS HTHexView

    LOCAL parent := ::parent()

    IF parent != NIL .AND. parent:isDerivedFrom( "HTWidget" ) .AND. ::FisVisible
        parent:repaintChild( self )
    ENDIF

RETURN

/* "4D 5A", "4d5a", "0x4D5A" -> the bytes; NIL when it is not hex */
FUNCTION ht_hexParse( c )

    LOCAL cOut := "", i

    c := Upper( StrTran( StrTran( AllTrim( c ), " ", "" ), ",", "" ) )
    IF Left( c, 2 ) == "0X"
        c := SubStr( c, 3 )
    ENDIF
    IF Empty( c ) .OR. Len( c ) % 2 != 0
        RETURN NIL
    ENDIF
    FOR i := 1 TO Len( c )
        IF ! SubStr( c, i, 1 ) $ "0123456789ABCDEF"
            RETURN NIL
        ENDIF
    NEXT
    FOR i := 1 TO Len( c ) STEP 2
        cOut += hb_BChar( hb_HexToNum( SubStr( c, i, 2 ) ) )
    NEXT

RETURN cOut

/* a line of text in a small dialog; NIL = cancelled */
STATIC FUNCTION ht_hexAsk( cTitle, cLabel, cInit )

    LOCAL dlg := HTDialog():new( NIL, cTitle ), oEdit, oLbl

    dlg:resize( 50, 7 )
    dlg:setTitleButtons( .F., .F., .F. )
    oLbl := HTLabel():new( cLabel, dlg )
    oLbl:setGeometry( 1, 0, 46, 1 )
    oEdit := HTLineEdit():new( dlg )
    oEdit:setGeometry( 1, 1, 46, 1 )
    oEdit:setText( cInit )
    dlg:addButtonBar( "OK", "Cancel" )
    dlg:onKey( K_ENTER, {|| dlg:accept() } )
    dlg:setFocusChild( oEdit )

RETURN IIF( dlg:exec() == HT_DIALOG_ACCEPTED, oEdit:text, NIL )
