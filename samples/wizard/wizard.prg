/** @file wizard.prg
 * HTWizard demo - an invoice in three steps
 *
 * Demonstrates:
 *   - HTWizard: the steps on top (HTStepper), one page at a time,
 *     < Back / Next > / Finish / Cancel; Alt-N / Alt-B
 *   - setValid(): Next only when the page is right (a customer, an amount)
 *   - onPageChanged: the summary page is filled when it is shown
 *   - a click on a step already reached goes back to it
 *
 * Keyboard:
 *   F2 - the wizard again     Alt-X - quit
 */

#include "hbtui.ch"
#include "inkey.ch"

STATIC s_oResult

PROCEDURE Main()

    LOCAL oApp, oWin

    oApp := HTApplication():new()
    ht_cuiSetupDisplay( oApp:rows(), oApp:cols() )

    oWin := HTMainWindow():new()
    oWin:setWindowTitle( "HTWizard" )
    oWin:show()
    s_oResult := HTLabel():new( "F2 opens the wizard", oWin )
    s_oResult:setGeometry( 2, 2, oWin:width - 4, 1 )

    oWin:onKey( K_F2, {|| Invoice() } )
    oWin:onKey( K_ALT_X, {|| HTApplication():quit() } )
    HTEventLoop():schedule( {|| Invoice() }, 100 )
    oApp:exec()

RETURN

STATIC PROCEDURE Invoice()

    LOCAL wiz := HTWizard():new( "New invoice", 60, 17 ), p, oCust, oDate, oAmount, oVat, aSum := {}, i

    p := wiz:addPage( "Customer" )
    HTLabel():new( "Customer:", p ):setGeometry( 0, 0, 10, 1 )
    oCust := HTComboBox():new( p )
    AEval( { "", "Digi d.o.o.", "Harbour Ltd", "Acme Corp." }, {| c | oCust:addItem( c ) } )
    oCust:setGeometry( 11, 0, 30, 1 )
    HTLabel():new( "Date:", p ):setGeometry( 0, 2, 10, 1 )
    oDate := HTDatePicker():new( p )
    oDate:setGeometry( 11, 2, 13, 1 )
    oDate:setValue( Date() )
    wiz:setValid( 1, {|| IIF( Empty( oCust:currentText() ), ;
        ( HTToast():show( "Choose a customer", 1500, HT_CLR_TOAST_WARNING ), .F. ), .T. ) } )

    p := wiz:addPage( "Amount" )
    HTLabel():new( "Amount:", p ):setGeometry( 0, 0, 10, 1 )
    oAmount := HTAmountEdit():new( p )
    oAmount:setGeometry( 11, 0, 18, 1 )
    HTLabel():new( "VAT %:", p ):setGeometry( 0, 2, 10, 1 )
    oVat := HTAmountEdit():new( p )
    oVat:setGeometry( 11, 2, 8, 1 )
    oVat:setDecimals( 0 )
    oVat:setValue( 20 )
    wiz:setValid( 2, {|| IIF( oAmount:value() <= 0, ;
        ( HTToast():show( "The amount", 1500, HT_CLR_TOAST_WARNING ), .F. ), .T. ) } )

    p := wiz:addPage( "Summary" )
    FOR i := 1 TO 4
        AAdd( aSum, HTLabel():new( "", p ) )
        ATail( aSum ):setGeometry( 0, i - 1, wiz:pageWidth(), 1 )
    NEXT
    wiz:onPageChanged := {| n | IIF( n == 3, ( ;
        aSum[ 1 ]:setText( "Customer:  " + oCust:currentText() ), ;
        aSum[ 2 ]:setText( "Date:      " + ht_dateText( oDate:getValue() ) ), ;
        aSum[ 3 ]:setText( "Amount:    " + ht_amountText( oAmount:value() ) ), ;
        aSum[ 4 ]:setText( "With VAT:  " + ht_amountText( oAmount:value() * ( 100 + oVat:value() ) / 100 ) ) ), NIL ) }

    IF wiz:exec() == HT_DIALOG_ACCEPTED
        s_oResult:setText( "Invoice: " + oCust:currentText() + ", " + ht_amountText( oAmount:value() * ( 100 + oVat:value() ) / 100 ) + "   (F2 again)" )
    ELSE
        s_oResult:setText( "Cancelled   (F2 again)" )
    ENDIF
    s_oResult:parent():repaintChild( s_oResult )

RETURN
