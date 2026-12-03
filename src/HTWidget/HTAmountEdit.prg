/** @class HTAmountEdit
 * A field for an amount: right aligned, thousands grouped ("1.234.567,89"),
 * a fixed number of decimals. Typing a digit right after the field got the
 * focus replaces the amount; "," or "." starts the decimals; "-" changes
 * the sign; Backspace takes the last digit; Del / Ctrl-Y clears; Enter
 * commits (and moves on); Esc brings the old amount back.
 * F4, Alt-Down or "=" open a calculator under the field with the amount;
 * "+", "*" or "/" open it with that operation already pressed ("100+50" in
 * the field). Enter in the calculator gives the result to the field.
 *
 *   setValue( n )  value()  setDecimals( n )  setRange( nMin, nMax )
 *   setSeparators( cThousands, cDecimal )  (default ht_amountSeparators())
 *   onChanged {| nValue |}  onEnter {|| }
 * @extends HTWidget
 *
 * HTCalculator: the calculator dialog (also on its own: ht_calculator()),
 * an adding machine with a tape: 7 8 9 / C, 4 5 6 * Backspace, 1 2 3 - %,
 * 0 , ± + =. Keys: digits, "," ".", + - * / %; Enter computes and takes the
 * result, "=" only computes (a second "=" takes it); Backspace, Del or C
 * clears, N changes the sign, Esc cancels.
 * HTCalcEngine is its arithmetic (no screen: tests use it).
 */

#include "hbtui.ch"
#include "inkey.ch"

#define _CALC_W     30
#define _CALC_H     13
#define _CALC_TAPE  4
#define _CALC_MAXD  15

STATIC s_cThou := "."
STATIC s_cDec := ","

/* the separators new amount fields and calculators use; returns the old ones */
FUNCTION ht_amountSeparators( cThousands, cDecimal )

    LOCAL aOld := { s_cThou, s_cDec }

    IF HB_ISSTRING( cThousands )
        s_cThou := cThousands
    ENDIF
    IF HB_ISSTRING( cDecimal ) .AND. ! Empty( cDecimal )
        s_cDec := cDecimal
    ENDIF

RETURN aOld

/* an amount as text: 1234567.891, 2 -> "1.234.567,89" */
FUNCTION ht_amountText( nValue, nDec, cThou, cDec )

    LOCAL c, cInt, cFrac := "", n, cOut

    nDec := hb_defaultValue( nDec, 2 )
    cThou := hb_defaultValue( cThou, s_cThou )
    cDec := hb_defaultValue( cDec, s_cDec )
    IF ! HB_ISNUMERIC( nValue )
        nValue := 0
    ENDIF
    c := LTrim( Str( Abs( Round( nValue, nDec ) ), 40, nDec ) )
    IF ( n := At( ".", c ) ) > 0
        cInt := Left( c, n - 1 )
        cFrac := SubStr( c, n + 1 )
    ELSE
        cInt := c
    ENDIF
    cOut := ht_amountGroup( cInt, cThou )

RETURN IIF( Round( nValue, nDec ) < 0, "-", "" ) + cOut + IIF( nDec > 0, cDec + cFrac, "" )

/* "1234567" -> "1.234.567" */
FUNCTION ht_amountGroup( cDigits, cThou )

    LOCAL cOut := "", n := Len( cDigits )

    DO WHILE n > 3
        cOut := cThou + SubStr( cDigits, n - 2, 3 ) + cOut
        n -= 3
    ENDDO

RETURN Left( cDigits, n ) + cOut

/* "1.234,50" -> 1234.5 (the separators of the field) */
FUNCTION ht_amountParse( cText, cThou, cDec )

    cThou := hb_defaultValue( cThou, s_cThou )
    cDec := hb_defaultValue( cDec, s_cDec )
    cText := AllTrim( cText )
    IF ! Empty( cThou )
        cText := StrTran( cText, cThou, "" )
    ENDIF
    cText := StrTran( cText, cDec, "." )

RETURN Val( StrTran( cText, " ", "" ) )

/* a calculator value: as many decimals as it has (at most 10) */
FUNCTION ht_calcText( nValue, cThou, cDec )

    LOCAL c := LTrim( Str( Abs( Round( nValue, 10 ) ), 40, 10 ) ), nDec

    c := SubStr( c, At( ".", c ) + 1 )
    nDec := Len( RTrim( StrTran( c, "0", " " ) ) )

RETURN ht_amountText( nValue, nDec, cThou, cDec )

/*================================================================ HTAmountEdit */

CLASS HTAmountEdit FROM HTWidget

PROTECTED:

    DATA Fvalue     INIT 0
    DATA Fdec       INIT 2
    DATA Fthou
    DATA FdecSep
    DATA Fbuf       INIT ""         /* the typed amount, "." for the decimals */
    DATA Fediting   INIT .F.
    DATA Ffresh     INIT .T.        /* the next digit replaces the amount */
    DATA Fmin
    DATA Fmax
    DATA FreadOnly  INIT .F.

    METHOD canonical( n )
    METHOD editText()
    METHOD topWindow()
    METHOD moveOn()
    METHOD repaintSelf()

PUBLIC:

    METHOD new( parent )
    METHOD paintEvent( event )
    METHOD keyEvent( keyEvent )
    METHOD mouseEvent( eventMouse )
    METHOD focusInEvent( eventFocus )
    METHOD focusOutEvent( eventFocus )
    METHOD cursorPos()
    METHOD handleKey( nKey )

    METHOD value()                  INLINE ::Fvalue
    METHOD getValue()               INLINE ::Fvalue
    METHOD setValue( n )
    METHOD text()
    METHOD decimals()               INLINE ::Fdec
    METHOD setDecimals( n )
    METHOD setRange( nMin, nMax )
    METHOD setSeparators( cThou, cDec )
    METHOD isEditing()              INLINE ::Fediting
    METHOD buffer()                 INLINE ::Fbuf
    METHOD commit()
    METHOD calculator( cOp )
    METHOD readOnly()               INLINE ::FreadOnly
    METHOD _readOnly( l )           INLINE ::FreadOnly := l

    PROPERTY onChanged READWRITE
    PROPERTY onEnter READWRITE
    PROPERTY advanceOnEnter READWRITE INIT .T.

ENDCLASS

METHOD new( parent ) CLASS HTAmountEdit
    ::super:new( parent )
    ::setFocusPolicy( HT_FOCUS_STRONG )
    ::FisVisible := .T.
    ::Fheight := 1
    ::Fwidth := 16
    ::Fthou := s_cThou
    ::FdecSep := s_cDec
    ::Fbuf := ::canonical( 0 )
RETURN self

METHOD PROCEDURE setValue( n ) CLASS HTAmountEdit
    IF HB_ISNUMERIC( n )
        ::Fvalue := Round( n, ::Fdec )
        ::Fbuf := ::canonical( ::Fvalue )
        ::Fediting := .F.
        ::Ffresh := .T.
        ::repaintSelf()
    ENDIF
RETURN

METHOD PROCEDURE setDecimals( n ) CLASS HTAmountEdit
    ::Fdec := Max( 0, Min( 10, n ) )
    ::setValue( ::Fvalue )
RETURN

METHOD PROCEDURE setRange( nMin, nMax ) CLASS HTAmountEdit
    ::Fmin := nMin
    ::Fmax := nMax
RETURN

METHOD PROCEDURE setSeparators( cThou, cDec ) CLASS HTAmountEdit
    IF HB_ISSTRING( cThou )
        ::Fthou := cThou
    ENDIF
    IF HB_ISSTRING( cDec ) .AND. ! Empty( cDec )
        ::FdecSep := cDec
    ENDIF
RETURN

/* what the field shows */
METHOD FUNCTION text() CLASS HTAmountEdit
RETURN IIF( ::Fediting, ::editText(), ht_amountText( ::Fvalue, ::Fdec, ::Fthou, ::FdecSep ) )

/* the amount as the buffer holds it: -1234.50 */
METHOD FUNCTION canonical( n ) CLASS HTAmountEdit
RETURN LTrim( Str( n, 40, ::Fdec ) )

/* the buffer grouped: -1.234,5 */
METHOD FUNCTION editText() CLASS HTAmountEdit

    LOCAL c := ::Fbuf, lNeg := Left( c, 1 ) == "-", n, cInt, cFrac := NIL

    IF lNeg
        c := SubStr( c, 2 )
    ENDIF
    IF ( n := At( ".", c ) ) > 0
        cInt := Left( c, n - 1 )
        cFrac := SubStr( c, n + 1 )
    ELSE
        cInt := c
    ENDIF
    IF Empty( cInt )
        cInt := "0"
    ENDIF

RETURN IIF( lNeg, "-", "" ) + ht_amountGroup( cInt, ::Fthou ) + IIF( cFrac == NIL, "", ::FdecSep + cFrac )

/* the buffer becomes the value (rounded, within the range) */
METHOD PROCEDURE commit() CLASS HTAmountEdit

    LOCAL nOld := ::Fvalue, n := Round( Val( ::Fbuf ), ::Fdec )

    IF ::Fmin != NIL
        n := Max( ::Fmin, n )
    ENDIF
    IF ::Fmax != NIL
        n := Min( ::Fmax, n )
    ENDIF
    ::Fvalue := n
    ::Fbuf := ::canonical( n )
    ::Fediting := .F.
    ::Ffresh := .T.
    IF n != nOld .AND. ::FonChanged != NIL
        Eval( ::FonChanged, n )
    ENDIF
    ::repaintSelf()

RETURN

/* .T. when the key was used */
METHOD FUNCTION handleKey( nKey ) CLASS HTAmountEdit

    LOCAL cChar, nDot, c

    IF ::FreadOnly
        RETURN .F.
    ENDIF

    SWITCH nKey
    CASE K_F4
    CASE K_ALT_DOWN
        ::calculator()
        RETURN .T.
    CASE K_ENTER
        ::commit()
        IF ::FonEnter != NIL
            Eval( ::FonEnter )
        ENDIF
        IF ::FadvanceOnEnter
            ::moveOn()
        ENDIF
        RETURN .T.
    CASE K_ESC
        IF ::Fediting .AND. ! ( ::Fbuf == ::canonical( ::Fvalue ) )
            ::Fbuf := ::canonical( ::Fvalue )
            ::Fediting := .F.
            ::Ffresh := .T.
            ::repaintSelf()
            RETURN .T.
        ENDIF
        RETURN .F.
    CASE K_BS
        ::Fediting := .T.
        ::Ffresh := .F.
        ::Fbuf := Left( ::Fbuf, Len( ::Fbuf ) - 1 )
        IF ::Fbuf == "-"
            ::Fbuf := ""
        ENDIF
        ::repaintSelf()
        RETURN .T.
    CASE K_DEL
    CASE K_CTRL_Y
        ::Fediting := .T.
        ::Ffresh := .F.
        ::Fbuf := ""
        ::repaintSelf()
        RETURN .T.
    ENDSWITCH

    cChar := ht_keyText( nKey )
    DO CASE
    CASE Len( cChar ) != 1
        RETURN .F.
    CASE IsDigit( cChar )
        IF ::Ffresh
            ::Fbuf := IIF( Left( ::Fbuf, 1 ) == "-" .AND. ::Fediting, "-", "" )
            ::Ffresh := .F.
        ENDIF
        nDot := At( ".", ::Fbuf )
        c := StrTran( StrTran( ::Fbuf, "-", "" ), ".", "" )
        IF nDot > 0 .AND. Len( ::Fbuf ) - nDot >= ::Fdec
            RETURN .T.                              /* all the decimals are there */
        ENDIF
        IF nDot == 0 .AND. Len( c ) >= _CALC_MAXD
            RETURN .T.
        ENDIF
        IF nDot == 0 .AND. ( StrTran( ::Fbuf, "-", "" ) == "0" )
            ::Fbuf := StrTran( ::Fbuf, "0", "" )     /* no leading zero */
        ENDIF
        ::Fbuf += cChar
    CASE cChar == "," .OR. cChar == "."
        IF ::Fdec == 0
            RETURN .T.
        ENDIF
        IF ::Ffresh
            ::Fbuf := ""
            ::Ffresh := .F.
        ENDIF
        IF ! "." $ ::Fbuf
            ::Fbuf += IIF( Empty( StrTran( ::Fbuf, "-", "" ) ), "0.", "." )
        ENDIF
    CASE cChar == "-"
        ::Ffresh := .F.
        ::Fbuf := IIF( Left( ::Fbuf, 1 ) == "-", SubStr( ::Fbuf, 2 ), "-" + ::Fbuf )
    CASE cChar == "="
        ::calculator()
        RETURN .T.
    CASE cChar $ "+*/"
        ::calculator( cChar )
        RETURN .T.
    OTHERWISE
        RETURN .F.
    ENDCASE
    ::Fediting := .T.
    ::repaintSelf()

RETURN .T.

/* the calculator under the field, with the amount (and an operation) */
METHOD PROCEDURE calculator( cOp ) CLASS HTAmountEdit

    LOCAL oWin := ::topWindow(), aOff := ::windowOffset(), nTop := NIL, nLeft := NIL, xResult

    ::Fediting := .T.
    ::commit()
    IF oWin != NIL .AND. aOff != NIL .AND. oWin:windowId != NIL
        cui_wSelect( oWin:windowId, .F. )
        nTop := cui_wRow() + aOff[ 1 ] + 1
        nLeft := cui_wCol() + aOff[ 2 ] + ::Fwidth - _CALC_W
    ENDIF
    xResult := ht_calculator( ::Fvalue, nTop, nLeft, cOp, ::Fthou, ::FdecSep )
    IF oWin != NIL .AND. oWin:windowId != NIL
        cui_wSelect( oWin:windowId, .F. )
    ENDIF
    IF xResult != NIL
        ::Fbuf := LTrim( Str( Round( xResult, ::Fdec ), 40, ::Fdec ) )
        ::Fediting := .T.
        ::commit()
    ENDIF
    ::repaintSelf()

RETURN

METHOD PROCEDURE keyEvent( keyEvent ) CLASS HTAmountEdit
    IF ::handleKey( keyEvent:key )
        keyEvent:accept()
    ENDIF
RETURN

METHOD PROCEDURE mouseEvent( eventMouse ) CLASS HTAmountEdit
    IF eventMouse:nKey == K_LDBLCLK .AND. ! ::FreadOnly
        ::calculator()
    ENDIF
RETURN

METHOD PROCEDURE focusInEvent( eventFocus ) CLASS HTAmountEdit
    ::Ffresh := .T.
    ::Fbuf := ::canonical( ::Fvalue )
    ::super:focusInEvent( eventFocus )
RETURN

METHOD PROCEDURE focusOutEvent( eventFocus ) CLASS HTAmountEdit
    IF ::Fediting
        ::commit()
    ENDIF
    ::super:focusOutEvent( eventFocus )
RETURN

METHOD FUNCTION cursorPos() CLASS HTAmountEdit
RETURN IIF( ::hasFocus(), { 0, Max( 0, ::Fwidth - 1 ) }, NIL )

METHOD PROCEDURE paintEvent( event ) CLASS HTAmountEdit

    LOCAL nW := MaxCol() + 1, cColor, c

    HB_SYMBOL_UNUSED( event )
    DO CASE
    CASE ::FreadOnly
        cColor := HTTheme():getColor( HT_CLR_GET_READONLY )
    CASE ::hasFocus()
        cColor := HTTheme():getColor( HT_CLR_LINEEDIT_FOCUSED )
    OTHERWISE
        cColor := HTTheme():getColor( HT_CLR_LINEEDIT_NORMAL )
    ENDCASE
    c := ::text()
    IF Len( c ) > nW - 1
        c := Replicate( "#", nW - 1 )               /* does not fit */
    ENDIF
    DispOutAt( 0, 0, PadL( c, nW - 1 ) + " ", cColor )
    IF ::hasFocus()
        SetPos( 0, nW - 1 )
    ENDIF

RETURN

METHOD FUNCTION topWindow() CLASS HTAmountEdit

    LOCAL o := ::parent()

    DO WHILE o != NIL .AND. o:isDerivedFrom( "HTWidget" )
        IF o:hasOwnWindow()
            RETURN o
        ENDIF
        o := o:parent()
    ENDDO

RETURN NIL

METHOD PROCEDURE moveOn() CLASS HTAmountEdit

    LOCAL oWin := ::topWindow()

    IF oWin != NIL
        oWin:focusNextChild()
    ENDIF

RETURN

METHOD PROCEDURE repaintSelf() CLASS HTAmountEdit

    LOCAL parent := ::parent()

    IF parent != NIL .AND. parent:isDerivedFrom( "HTWidget" )
        parent:repaintChild( self )
    ENDIF

RETURN

/*================================================================ the calculator */

/* the calculator dialog at nTop, nLeft (NIL: centered) with nValue; cOp: an
   operation already pressed. The result, NIL = cancelled */
FUNCTION ht_calculator( nValue, nTop, nLeft, cOp, cThou, cDec )

    LOCAL dlg := HTCalculator():new( nValue, cThou, cDec )

    IF HB_ISSTRING( cOp ) .AND. ! Empty( cOp )
        dlg:engine():key( cOp )
    ENDIF
    IF nTop != NIL .AND. nLeft != NIL
        nTop := Max( 0, Min( nTop, ht_ScreenMaxRow() + 1 - _CALC_H ) )
        nLeft := Max( 0, Min( nLeft, ht_ScreenMaxCol() + 1 - _CALC_W ) )
        dlg:move( nLeft, nTop )
    ENDIF

RETURN IIF( dlg:exec() == HT_DIALOG_ACCEPTED, dlg:value(), NIL )

CLASS HTCalculator FROM HTDialog

PROTECTED:
    DATA oPad

PUBLIC:
    METHOD new( nValue, cThou, cDec )
    METHOD engine()         INLINE ::oPad:oEngine
    METHOD value()          INLINE ::oPad:oEngine:value()

ENDCLASS

METHOD new( nValue, cThou, cDec ) CLASS HTCalculator
    ::super:new( NIL, "Calculator" )
    ::resize( _CALC_W, _CALC_H )
    ::setTitleButtons( .F., .F., .F. )
    ::oPad := HTCalcPad():new( self )
    ::oPad:setGeometry( 1, 0, _CALC_W - 4, _CALC_H - 2 )
    ::oPad:oEngine := HTCalcEngine():new( hb_defaultValue( nValue, 0 ), cThou, cDec )
    ::oPad:bTake := {|| ::accept() }
    ::setFocusChild( ::oPad )
RETURN self

/* the tape, the display, the keys */
CLASS HTCalcPad FROM HTWidget

    DATA oEngine
    DATA bTake

    METHOD new( parent )
    METHOD paintEvent( event )
    METHOD keyEvent( keyEvent )
    METHOD mouseEvent( eventMouse )
    METHOD press( cKey )
    METHOD keyAt( nRow, nCol )

ENDCLASS

METHOD new( parent ) CLASS HTCalcPad
    ::super:new( parent )
    ::setFocusPolicy( HT_FOCUS_STRONG )
    ::FisVisible := .T.
RETURN self

METHOD PROCEDURE press( cKey ) CLASS HTCalcPad
    IF cKey == "T"                                  /* Enter: compute and take */
        ::oEngine:key( "=" )
        IF ::oEngine:lError
            ::parent():repaintChild( self )
            RETURN
        ENDIF
        cKey := "="
    ENDIF
    IF ::oEngine:key( cKey ) .AND. ::bTake != NIL
        Eval( ::bTake )
        RETURN
    ENDIF
    ::parent():repaintChild( self )
RETURN

METHOD PROCEDURE keyEvent( keyEvent ) CLASS HTCalcPad

    LOCAL nKey := keyEvent:key, c := ht_keyText( nKey )

    DO CASE
    CASE nKey == K_ENTER       ; c := "T"
    CASE nKey == K_BS          ; c := "<"
    CASE nKey == K_DEL         ; c := "C"
    CASE Upper( c ) == "C"     ; c := "C"
    CASE Upper( c ) == "N"     ; c := "~"
    CASE c == "."              ; c := ","
    CASE Len( c ) == 1 .AND. ( IsDigit( c ) .OR. c $ ",+-*/%=" )
    OTHERWISE
        RETURN
    ENDCASE
    keyEvent:accept()
    ::press( c )

RETURN

/* the keys: 5 on a row, 5 cells each, from row 6 */
STATIC FUNCTION ht_calcKeys()
RETURN { { "7", "8", "9", "/", "C" }, { "4", "5", "6", "*", "<" }, ;
         { "1", "2", "3", "-", "%" }, { "0", ",", "~", "+", "=" } }

METHOD FUNCTION keyAt( nRow, nCol ) CLASS HTCalcPad

    LOCAL aK := ht_calcKeys(), r := nRow - _CALC_TAPE - 2 + 1, k := Int( nCol / 5 ) + 1

    IF r >= 1 .AND. r <= Len( aK ) .AND. k >= 1 .AND. k <= 5 .AND. nCol % 5 != 4
        RETURN aK[ r ][ k ]
    ENDIF

RETURN ""

METHOD PROCEDURE mouseEvent( eventMouse ) CLASS HTCalcPad

    LOCAL c

    IF eventMouse:nKey == K_LBUTTONDOWN .OR. eventMouse:nKey == K_LDBLCLK
        c := ::keyAt( eventMouse:mouseRow, eventMouse:mouseCol )
        IF ! Empty( c )
            ::press( c )
        ENDIF
    ENDIF

RETURN

METHOD PROCEDURE paintEvent( event ) CLASS HTCalcPad

    LOCAL nW := MaxCol() + 1, aTape := ::oEngine:tape(), i, n, aK := ht_calcKeys(), r, k, cKey
    LOCAL cWin := HTTheme():getColor( HT_CLR_WINDOW ), cDisp := HTTheme():getColor( HT_CLR_LINEEDIT_FOCUSED )
    LOCAL cBtn := HTTheme():getColor( HT_CLR_BUTTON_NORMAL ), cOp := HTTheme():getColor( HT_CLR_BUTTON_FOCUSED )
    LOCAL cTape := HTTheme():getColor( HT_CLR_LABEL )

    HB_SYMBOL_UNUSED( event )
    FOR i := 1 TO _CALC_TAPE                         /* the last lines of the tape */
        n := Len( aTape ) - _CALC_TAPE + i
        DispOutAt( i - 1, 0, PadL( IIF( n >= 1, aTape[ n ], "" ), nW ), cTape )
    NEXT
    DispOutAt( _CALC_TAPE, 0, PadR( " " + ::oEngine:pendingOp(), 3 ) + PadL( ::oEngine:display(), nW - 4 ) + " ", cDisp )
    DispOutAt( _CALC_TAPE + 1, 0, Space( nW ), cWin )
    FOR r := 1 TO Len( aK )
        DispOutAt( _CALC_TAPE + 1 + r, 0, Space( nW ), cWin )
        FOR k := 1 TO 5
            cKey := aK[ r ][ k ]
            DO CASE
            CASE cKey == "~" ; cKey := ht_glyph( 0xB1, "+-" )
            CASE cKey == "<" ; cKey := ht_glyph( 0x2190, "<-" )
            CASE cKey == "," ; cKey := ::oEngine:decSep()
            ENDCASE
            DispOutAt( _CALC_TAPE + 1 + r, ( k - 1 ) * 5, ht_cellPadC( cKey, 4 ), ;
                       IIF( k >= 4 .OR. aK[ r ][ k ] $ "~,", cOp, cBtn ) )
        NEXT
    NEXT
    DispOutAt( _CALC_TAPE + 6, 0, PadR( " Enter take   Esc cancel", nW ), cTape )

RETURN

/*================================================================ HTCalcEngine */

/* an adding machine: the accumulator, the pending operation, the entry
   being typed and a tape of what was done */
CLASS HTCalcEngine

    DATA nAcc       INIT 0
    DATA cOp        INIT ""
    DATA cEntry     INIT ""
    DATA lError     INIT .F.
    DATA lResult    INIT .T.     /* the display shows a result: Enter takes it */
    DATA aTape      INIT {}
    DATA cThou
    DATA cDec

    METHOD new( nValue, cThou, cDec )
    METHOD key( cKey )
    METHOD value()
    METHOD display()
    METHOD pendingOp()      INLINE ::cOp
    METHOD tape()           INLINE ::aTape
    METHOD decSep()         INLINE ::cDec
    METHOD apply( nA, cOp, nB )
    METHOD addTape( c )
    METHOD text( n )        INLINE ht_calcText( n, ::cThou, ::cDec )

ENDCLASS

METHOD new( nValue, cThou, cDec ) CLASS HTCalcEngine
    ::nAcc := hb_defaultValue( nValue, 0 )
    ::cThou := hb_defaultValue( cThou, s_cThou )
    ::cDec := hb_defaultValue( cDec, s_cDec )
RETURN self

METHOD FUNCTION value() CLASS HTCalcEngine
RETURN IIF( Empty( ::cEntry ), ::nAcc, Val( ::cEntry ) )

METHOD FUNCTION display() CLASS HTCalcEngine

    LOCAL c, n, cInt, cFrac := NIL, lNeg

    IF ::lError
        RETURN "Error"
    ENDIF
    IF Empty( ::cEntry )
        RETURN ::text( ::nAcc )
    ENDIF
    c := ::cEntry                                   /* as typed: 12.30 stays 12,30 */
    lNeg := Left( c, 1 ) == "-"
    IF lNeg
        c := SubStr( c, 2 )
    ENDIF
    IF ( n := At( ".", c ) ) > 0
        cInt := Left( c, n - 1 )
        cFrac := SubStr( c, n + 1 )
    ELSE
        cInt := c
    ENDIF

RETURN IIF( lNeg, "-", "" ) + ht_amountGroup( IIF( Empty( cInt ), "0", cInt ), ::cThou ) + IIF( cFrac == NIL, "", ::cDec + cFrac )

METHOD PROCEDURE addTape( c ) CLASS HTCalcEngine
    AAdd( ::aTape, c )
    IF Len( ::aTape ) > 100
        hb_ADel( ::aTape, 1, .T. )
    ENDIF
RETURN

METHOD FUNCTION apply( nA, cOp, nB ) CLASS HTCalcEngine
    DO CASE
    CASE cOp == "+" ; RETURN nA + nB
    CASE cOp == "-" ; RETURN nA - nB
    CASE cOp == "*" ; RETURN nA * nB
    CASE cOp == "/"
        IF nB == 0
            ::lError := .T.
            RETURN nA
        ENDIF
        RETURN nA / nB
    ENDCASE
RETURN nB

/* one key: 0-9 , + - * / % = C < (backspace) ~ (sign). .T. = take the
   result (= with nothing to compute) */
METHOD FUNCTION key( cKey ) CLASS HTCalcEngine

    LOCAL n, cDigits

    IF ::lError                                     /* any key after an error starts again */
        ::lError := .F.
        ::nAcc := 0
        ::cOp := ""
        ::cEntry := ""
        IF cKey == "="
            RETURN .F.
        ENDIF
    ENDIF

    DO CASE
    CASE IsDigit( cKey )
        IF ::lResult .AND. Empty( ::cOp )
            ::cEntry := ""                          /* a new number after a result */
        ENDIF
        cDigits := StrTran( StrTran( ::cEntry, "-", "" ), ".", "" )
        IF Len( cDigits ) < _CALC_MAXD
            IF ::cEntry == "0" .OR. ::cEntry == "-0"
                ::cEntry := StrTran( ::cEntry, "0", "" )
            ENDIF
            ::cEntry += cKey
        ENDIF
        ::lResult := .F.
    CASE cKey == ","
        IF ::lResult .AND. Empty( ::cOp )
            ::cEntry := ""
        ENDIF
        IF ! "." $ ::cEntry
            ::cEntry += IIF( Empty( StrTran( ::cEntry, "-", "" ) ), "0.", "." )
        ENDIF
        ::lResult := .F.
    CASE cKey $ "+-*/"
        IF Empty( ::cOp )
            IF ! Empty( ::cEntry )
                ::nAcc := Val( ::cEntry )
            ENDIF
            ::addTape( ::text( ::nAcc ) )
        ELSEIF ! Empty( ::cEntry )
            n := Val( ::cEntry )
            ::addTape( ::cOp + " " + ::text( n ) )
            ::nAcc := Round( ::apply( ::nAcc, ::cOp, n ), 10 )
        ENDIF
        ::cOp := cKey
        ::cEntry := ""
        ::lResult := .F.
    CASE cKey == "%"
        IF ! Empty( ::cOp ) .AND. ! Empty( ::cEntry )
            n := Val( ::cEntry )
            n := IIF( ::cOp $ "+-", ::nAcc * n / 100, n / 100 )
            ::cEntry := LTrim( Str( Round( n, 10 ), 40, 10 ) )
            ::cEntry := ht_calcTrim( ::cEntry )
        ENDIF
    CASE cKey == "="
        IF Empty( ::cOp )
            IF ! Empty( ::cEntry )
                ::nAcc := Val( ::cEntry )
                ::cEntry := ""
            ENDIF
            ::lResult := .T.
            RETURN .T.                              /* nothing to compute: take it */
        ENDIF
        n := IIF( Empty( ::cEntry ), ::nAcc, Val( ::cEntry ) )
        ::addTape( ::cOp + " " + ::text( n ) )
        ::nAcc := Round( ::apply( ::nAcc, ::cOp, n ), 10 )
        IF ! ::lError
            ::addTape( "= " + ::text( ::nAcc ) )
        ENDIF
        ::cOp := ""
        ::cEntry := ""
        ::lResult := .T.
    CASE cKey == "C"
        ::nAcc := 0
        ::cOp := ""
        ::cEntry := ""
        ::lResult := .T.
    CASE cKey == "<"
        IF ! Empty( ::cEntry )
            ::cEntry := Left( ::cEntry, Len( ::cEntry ) - 1 )
            IF ::cEntry == "-"
                ::cEntry := ""
            ENDIF
        ENDIF
    CASE cKey == "~"
        IF Empty( ::cEntry )
            ::nAcc := -::nAcc
        ELSE
            ::cEntry := IIF( Left( ::cEntry, 1 ) == "-", SubStr( ::cEntry, 2 ), "-" + ::cEntry )
        ENDIF
    ENDCASE

RETURN .F.

/* "12.5000000000" -> "12.5" */
STATIC FUNCTION ht_calcTrim( c )
    IF "." $ c
        c := RTrim( StrTran( c, "0", " " ) )
        c := StrTran( c, " ", "0" )
        IF Right( c, 1 ) == "."
            c := Left( c, Len( c ) - 1 )
        ENDIF
    ENDIF
RETURN c
