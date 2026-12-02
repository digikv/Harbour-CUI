/** @file plot.prg
 * HTImage: a chart of hbplot (https://github.com/digikv/hbplot) as a real
 * picture inside a Harbour-CUI window - gtwvt (Windows) and gtxwc (Linux).
 *
 * The chart is drawn for exactly the pixels of the widget's cells
 * (HP_RGB( oChart, nW, nH )), so it follows the font and window size.
 * In a terminal (gttrm) the widget shows its fallback text.
 *
 * Keys:
 *   1 - sales and margin (bars + a line on a second axis, a target line)
 *   2 - from revenue to profit (waterfall)
 *   3 - sales by group (doughnut)
 *   4 - KPI cards
 *   R - new figures
 *   ESC - quit
 *
 * plot 2 starts with chart 2.
 *
 * Build: hbmk2 plot.prg hbmk.hbm  (hbplot cloned next to Harbour-CUI)
 */

#include "hbtui.ch"
#include "inkey.ch"

STATIC s_oImg, s_oStatus
STATIC s_nChart := 1
STATIC s_aSales, s_aMargin

PROCEDURE Main( cChart )

    LOCAL app, win

    IF HB_ISSTRING( cChart ) .AND. Val( cChart ) >= 1 .AND. Val( cChart ) <= 4
        s_nChart := Int( Val( cChart ) )    /* plot 2 = starts with the waterfall */
    ENDIF

    SetMode( 32, 100 )

    app := HTApplication():new()

    win := HTMainWindow():new()
    win:setWindowTitle( " hbplot in Harbour-CUI - HTImage " )
    win:move( 1, 1 )
    win:resize( 96, 29 )

    HTLabel():new( "1 sales + margin   2 waterfall   3 groups   4 KPI   R new figures   ESC quit", win ):move( 2, 1 )

    NewData()
    s_oImg := HTImage():new( win )
    s_oImg:move( 2, 3 )
    s_oImg:resize( 90, 22 )
    s_oImg:fallbackText := "[ a picture needs gtwvt or gtxwc ]"
    s_oImg:setSource( {| nW, nH | HP_RGB( MakeChart(), nW, nH ) } )

    s_oStatus := HTStatusBar():new( win )
    s_oStatus:move( 1, 26 )
    s_oStatus:addSection( "" )
    HTEventLoop():schedule( {|| ShowStatus() }, 300 )   /* the GT window exists once exec() runs */

    win:onKey( Asc( "1" ), {|| Choose( 1 ) } )
    win:onKey( Asc( "2" ), {|| Choose( 2 ) } )
    win:onKey( Asc( "3" ), {|| Choose( 3 ) } )
    win:onKey( Asc( "4" ), {|| Choose( 4 ) } )
    win:onKey( Asc( "r" ), {|| NewData(), s_oImg:refresh() } )
    win:onKey( Asc( "R" ), {|| NewData(), s_oImg:refresh() } )

    win:show()
    app:exec()

RETURN

STATIC PROCEDURE Choose( n )

    s_nChart := n
    s_oImg:refresh()
    ShowStatus()

RETURN

STATIC PROCEDURE ShowStatus()

    LOCAL aCell := ht_cellSize()

    s_oStatus:setSection( 1, IIF( ht_imageAvailable(), ;
        "Picture " + hb_ntos( s_oImg:width * aCell[ 1 ] ) + " x " + hb_ntos( s_oImg:height * aCell[ 2 ] ) + ;
        " pixels, cell " + hb_ntos( aCell[ 1 ] ) + " x " + hb_ntos( aCell[ 2 ] ), ;
        "No GT window: fallback text" ) )

RETURN

STATIC PROCEDURE NewData()

    LOCAL i

    s_aSales := {}
    s_aMargin := {}
    FOR i := 1 TO 12
        AAdd( s_aSales, hb_RandomInt( 1200, 2600 ) * 1000 )
        AAdd( s_aMargin, hb_RandomInt( 90, 180 ) / 10 )
    NEXT

RETURN

/* a new chart object each time: HP_RGB() sets its size to the widget's pixels */
STATIC FUNCTION MakeChart()

    LOCAL aMon := { "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec" }
    LOCAL o

    SWITCH s_nChart
    CASE 2
        o := HPChart():New( "From revenue to profit", "waterfall", ;
             { "Revenue", "Purchases", "Salaries", "Rent", "Other income", "Tax" }, ;
             { s_aSales[ 1 ] * 12, -s_aSales[ 2 ] * 5, -s_aSales[ 3 ] * 3, -900000, 350000, -420000 } )
        o:cTotal := "Profit"
        o:lValues := .T.
        EXIT
    CASE 3
        o := HPChart():New( "Sales by group", "doughnut", { "Fuel", "Oils", "Greases", "Filters", "Additives" }, ;
             { s_aSales[ 1 ] * 5, s_aSales[ 2 ], s_aSales[ 3 ] / 2, s_aSales[ 4 ] / 3, s_aSales[ 5 ] / 5 } )
        EXIT
    CASE 4
        o := HPChart():New( "", "kpi", { "Sales", "Invoices", "Average invoice", "Margin %" }, ;
             { { "2026", { s_aSales[ 1 ] * 12, 833, s_aSales[ 1 ] * 12 / 833, s_aMargin[ 1 ] } }, ;
               { "2025", { s_aSales[ 2 ] * 12, 786, s_aSales[ 2 ] * 12 / 786, s_aMargin[ 2 ] } } } )
        EXIT
    OTHERWISE
        o := HPChart():New( "Sales and margin", "bar", aMon, ;
             { { "Sales", s_aSales }, { "Margin", s_aMargin, NIL, "line", 2 } } )
        o:cUnit2 := "%"
        o:cValTitle2 := "margin"
        o:AddLine( 2000000, "plan" )
    ENDSWITCH

RETURN o
