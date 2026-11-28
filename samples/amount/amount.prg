/** @file amount.prg
 * HTAmountEdit demo - amount fields of an invoice and the calculator
 *
 * Demonstrates:
 *   - typing 1234567,5 shows 1.234.567,5 (thousands grouped as you type);
 *     the first digit replaces the amount, "-" changes the sign, Esc goes back
 *   - F4 / Alt-Down / "=" / a double click open the calculator under the field;
 *     "+", "*", "/" open it with that operation ("100+50" right in the field);
 *     Enter in the calculator puts the result into the field
 *   - Quantity has no decimals; Discount % is limited to 0..100
 *   - the total follows the fields (onChanged)
 *   - F2 opens the calculator on its own (ht_calculator())
 *
 * Keyboard:
 *   Tab / Shift+Tab - next / previous field   Enter - next field
 *   Alt-X           - quit
 */

#include "hbtui.ch"
#include "inkey.ch"

STATIC s_oQty, s_oPrice, s_oDisc, s_oTotal, s_oStatus

PROCEDURE Main()

    LOCAL oApp, oWin

    oApp := HTApplication():new()
    ht_cuiSetupDisplay( oApp:rows(), oApp:cols() )

    oWin := HTMainWindow():new()
    oWin:setWindowTitle( "HTAmountEdit" )
    oWin:show()

    s_oQty := AmountField( oWin, "Quantity:", 2, 0 )
    s_oQty:setValue( 3 )
    s_oPrice := AmountField( oWin, "Price:", 4, 2 )
    s_oPrice:setValue( 12500 )
    s_oDisc := AmountField( oWin, "Discount %:", 6, 2 )
    s_oDisc:setRange( 0, 100 )
    s_oTotal := AmountField( oWin, "Total:", 9, 2 )
    s_oTotal:readOnly := .T.
    s_oTotal:setFocusPolicy( HT_FOCUS_NONE )
    Recalc()

    s_oStatus := HTStatusBar():new( oWin )
    s_oStatus:setGeometry( 0, oWin:height - 2, oWin:width, 1 )
    s_oStatus:addSection( " Type an amount   F4 / = calculator   + * / start an operation   F2 calculator   Alt-X quit" )

    oWin:onKey( K_F2, {|| ShowResult( ht_calculator( 0 ) ) } )
    oWin:onKey( K_ALT_X, {|| HTApplication():quit() } )
    oWin:setFocusChild( s_oQty )
    oApp:exec()

RETURN

STATIC FUNCTION AmountField( oWin, cLabel, nRow, nDec )

    LOCAL oLbl := HTLabel():new( cLabel, oWin ), o

    oLbl:setGeometry( 2, nRow, 14, 1 )
    o := HTAmountEdit():new( oWin )
    o:setGeometry( 16, nRow, 20, 1 )
    o:setDecimals( nDec )
    o:onChanged := {|| Recalc() }

RETURN o

STATIC PROCEDURE Recalc()

    s_oTotal:setValue( s_oQty:value() * s_oPrice:value() * ( 100 - s_oDisc:value() ) / 100 )

RETURN

STATIC PROCEDURE ShowResult( nValue )

    IF nValue != NIL
        s_oStatus:setSection( 1, " Calculator: " + ht_calcText( nValue ) )
        s_oStatus:parent():repaintChild( s_oStatus )
    ENDIF

RETURN
