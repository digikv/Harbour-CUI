/** @class HTWizard
 * A dialog in steps: the steps on top (HTStepper), one page at a time,
 * < Back / Next > (Finish on the last page) / Cancel.
 *
 *   wiz := HTWizard():new( "New project", 60, 18 )
 *   oPage := wiz:addPage( "Kind" )          an HTWizardPage: put the fields on it
 *   wiz:setValid( 1, {|| ! Empty( cName ) } )  Next / Finish only when .T.
 *   wiz:onPageChanged := {| nNew, nOld | ... }  (fill a summary page ...)
 *   IF wiz:exec() == HT_DIALOG_ACCEPTED ...
 *
 * Keys: Alt-N next, Alt-B back, Esc cancels; a click on a
 * step that was reached goes back to it.
 * pageCount(), currentPage(), setPage( n ), next(), back(), page( n ),
 * pageWidth(), pageHeight() (the room on a page), prepare() (builds the
 * buttons without exec: tests).
 * @extends HTDialog
 *
 * HTStepper: the steps in a row, "1 Kind > 2 Name > 3 Options": the
 * current one marked, the done ones with a tick; narrow: "Step 2/4: Name".
 * setSteps( a ), setCurrent( n ), current(), reached(), text(),
 * onClicked {| n |} (a step that was reached).
 */

#include "hbtui.ch"
#include "inkey.ch"

/*================================================================ HTStepper */

CLASS HTStepper FROM HTWidget

PROTECTED:
    DATA FaSteps    INIT {}
    DATA Fcur       INIT 1
    DATA Freached   INIT 1
    DATA FaPos      INIT {}         /* { nFrom, nTo } of each step as painted */

PUBLIC:
    METHOD new( parent )
    METHOD setSteps( aSteps )
    METHOD steps()                  INLINE ::FaSteps
    METHOD setCurrent( n )
    METHOD current()                INLINE ::Fcur
    METHOD reached()                INLINE ::Freached
    METHOD stepLabel( n )
    METHOD text( nWidth )
    METHOD stepAt( nCol )
    METHOD paintEvent( event )
    METHOD mouseEvent( eventMouse )

    PROPERTY onClicked READWRITE

ENDCLASS

METHOD new( parent ) CLASS HTStepper
    ::super:new( parent )
    ::setFocusPolicy( HT_FOCUS_NONE )
    ::FisVisible := .T.
    ::Fheight := 1
RETURN self

METHOD PROCEDURE setSteps( aSteps ) CLASS HTStepper
    ::FaSteps := AClone( aSteps )
    ::Fcur := Min( Max( 1, ::Fcur ), Max( 1, Len( aSteps ) ) )
RETURN

METHOD PROCEDURE setCurrent( n ) CLASS HTStepper
    IF n >= 1 .AND. n <= Len( ::FaSteps )
        ::Fcur := n
        ::Freached := Max( ::Freached, n )
        IF ::parent() != NIL .AND. ::parent():isDerivedFrom( "HTWidget" )
            ::parent():repaintChild( self )
        ENDIF
    ENDIF
RETURN

/* "2 Name", a tick for a done step */
METHOD FUNCTION stepLabel( n ) CLASS HTStepper
RETURN IIF( n < ::Fcur, ht_glyph( 0x221A, "*" ), hb_ntos( n ) ) + " " + ::FaSteps[ n ]

/* what is painted at a width: all the steps, else the current one only */
METHOD FUNCTION text( nWidth ) CLASS HTStepper

    LOCAL c := "", i, cSep := " " + ht_glyph( 0x203A, ">" ) + " "

    ::FaPos := {}
    FOR i := 1 TO Len( ::FaSteps )
        IF i > 1
            c += cSep
        ENDIF
        AAdd( ::FaPos, { ht_strWidth( c ), ht_strWidth( c ) + ht_strWidth( ::stepLabel( i ) ) - 1 } )
        c += ::stepLabel( i )
    NEXT
    IF nWidth != NIL .AND. ht_strWidth( c ) > nWidth .AND. Len( ::FaSteps ) > 0
        ::FaPos := {}
        c := "Step " + hb_ntos( ::Fcur ) + "/" + hb_ntos( Len( ::FaSteps ) ) + ": " + ::FaSteps[ ::Fcur ]
    ENDIF

RETURN c

/* the step painted at a column, 0 = none */
METHOD FUNCTION stepAt( nCol ) CLASS HTStepper
RETURN AScan( ::FaPos, {| a | nCol >= a[ 1 ] .AND. nCol <= a[ 2 ] } )

METHOD PROCEDURE paintEvent( event ) CLASS HTStepper

    LOCAL nW := MaxCol() + 1, c := ::text( nW ), i, cWin := HTTheme():getColor( HT_CLR_WINDOW )

    HB_SYMBOL_UNUSED( event )
    DispOutAt( 0, 0, ht_cellPadR( ht_cellLeft( c, nW ), nW ), cWin )
    IF Len( ::FaPos ) == 0                               /* the narrow form */
        DispOutAt( 0, 0, ht_cellLeft( c, nW ), HTTheme():getColor( HT_CLR_LIST_SELECTED ) )
        RETURN
    ENDIF
    FOR i := 1 TO Len( ::FaPos )
        DispOutAt( 0, ::FaPos[ i ][ 1 ], ::stepLabel( i ), ;
                   HTTheme():getColor( IIF( i == ::Fcur, HT_CLR_LIST_SELECTED, ;
                                       IIF( i <= ::Freached, HT_CLR_LABEL, HT_CLR_GET_READONLY ) ) ) )
    NEXT

RETURN

METHOD PROCEDURE mouseEvent( eventMouse ) CLASS HTStepper

    LOCAL n

    IF eventMouse:nKey == K_LBUTTONDOWN
        n := ::stepAt( eventMouse:mouseCol )
        IF n > 0 .AND. n <= ::Freached .AND. n != ::Fcur .AND. ::FonClicked != NIL
            Eval( ::FonClicked, n )
        ENDIF
    ENDIF

RETURN

/*================================================================ HTWizardPage */

/* a page: a container for the fields of one step */
CLASS HTWizardPage FROM HTWidget
    DATA cTitle     INIT ""
    DATA bValid
    METHOD new( parent, cTitle )
    METHOD setShown( l )            INLINE ::FisVisible := l
    METHOD fields()                 INLINE ::focusableChildren()
ENDCLASS

METHOD new( parent, cTitle ) CLASS HTWizardPage
    ::super:new( parent )
    ::cTitle := hb_defaultValue( cTitle, "" )
    ::FisVisible := .F.
RETURN self

/*================================================================ HTWizard */

CLASS HTWizard FROM HTDialog

PROTECTED:
    DATA FaPages    INIT {}
    DATA Fcur       INIT 0
    DATA oStepper
    DATA aButtons
    DATA Fbuilt     INIT .F.

    METHOD showPage( n )

PUBLIC:
    METHOD new( cTitle, nWidth, nHeight )
    METHOD addPage( cTitle )
    METHOD page( n )                INLINE IIF( n >= 1 .AND. n <= Len( ::FaPages ), ::FaPages[ n ], NIL )
    METHOD pageCount()              INLINE Len( ::FaPages )
    METHOD currentPage()            INLINE ::Fcur
    METHOD pageWidth()              INLINE ::Fwidth - 4
    METHOD pageHeight()             INLINE ::Fheight - 7
    METHOD setValid( nPage, bValid )
    METHOD setPage( n )
    METHOD next()
    METHOD back()
    METHOD prepare()
    METHOD exec()
    METHOD keyEvent( keyEvent )
    METHOD stepper()                INLINE ::oStepper
    METHOD nextButton()             INLINE IIF( ::aButtons == NIL, NIL, ::aButtons[ 2 ] )

    PROPERTY onPageChanged READWRITE    /* {| nNew, nOld | } */

ENDCLASS

METHOD new( cTitle, nWidth, nHeight ) CLASS HTWizard
    ::super:new( NIL, cTitle )
    ::resize( hb_defaultValue( nWidth, 60 ), hb_defaultValue( nHeight, 18 ) )
    ::oStepper := HTStepper():new( self )
    ::oStepper:setGeometry( 1, 0, ::Fwidth - 4, 1 )
    ::oStepper:onClicked := {| n | IIF( n < ::Fcur, ::setPage( n ), NIL ) }
RETURN self

/* a new page (the next step): put its fields on it, at 0,0 .. pageWidth(), pageHeight() */
METHOD FUNCTION addPage( cTitle ) CLASS HTWizard

    LOCAL o := HTWizardPage():new( self, cTitle ), aSteps := {}, x

    o:setGeometry( 1, 2, ::pageWidth(), ::pageHeight() )
    AAdd( ::FaPages, o )
    FOR EACH x IN ::FaPages
        AAdd( aSteps, x:cTitle )
    NEXT
    ::oStepper:setSteps( aSteps )

RETURN o

METHOD PROCEDURE setValid( nPage, bValid ) CLASS HTWizard
    IF nPage >= 1 .AND. nPage <= Len( ::FaPages )
        ::FaPages[ nPage ]:bValid := bValid
    ENDIF
RETURN

/* the buttons (once); the first page */
METHOD PROCEDURE prepare() CLASS HTWizard
    IF ! ::Fbuilt
        ::Fbuilt := .T.
        ::aButtons := ::addButtonBar( "< Back", "Next >", "Cancel" )
        ::aButtons[ 1 ]:onClicked := {|| ::back() }
        ::aButtons[ 2 ]:onClicked := {|| ::next() }
    ENDIF
    IF ::Fcur == 0 .AND. Len( ::FaPages ) > 0
        ::showPage( 1 )
    ENDIF
RETURN

METHOD FUNCTION exec() CLASS HTWizard
    ::prepare()
RETURN ::super:exec()

/* page n without checking the current one */
METHOD PROCEDURE setPage( n ) CLASS HTWizard
    IF n >= 1 .AND. n <= Len( ::FaPages ) .AND. n != ::Fcur
        ::showPage( n )
    ENDIF
RETURN

METHOD PROCEDURE showPage( n ) CLASS HTWizard

    LOCAL nOld := ::Fcur, o, a

    FOR EACH o IN ::FaPages
        o:setShown( o:__enumIndex() == n )
    NEXT
    ::Fcur := n
    ::oStepper:setCurrent( n )
    IF ::aButtons != NIL
        ::aButtons[ 2 ]:setText( IIF( n == Len( ::FaPages ), "Finish", "Next >" ) )
    ENDIF
    IF ::FonPageChanged != NIL
        Eval( ::FonPageChanged, n, nOld )
    ENDIF
    a := ::FaPages[ n ]:fields()
    IF Len( a ) > 0
        ::setFocusChild( a[ 1 ] )
    ELSEIF ::aButtons != NIL
        ::setFocusChild( ::aButtons[ 2 ] )
    ENDIF
    IF ::windowId != NIL
        ::repaint()
    ENDIF

RETURN

/* Next: the page must be valid; on the last page Finish accepts. .T. = moved on */
METHOD FUNCTION next() CLASS HTWizard

    LOCAL o := ::page( ::Fcur ), oF

    IF o == NIL
        RETURN .F.
    ENDIF
    /* the field being edited takes what was typed (an amount, a date commit on leaving) */
    oF := ::focusWidget()
    IF oF != NIL .AND. ! oF == self
        oF:focusOutEvent( HTFocusEvent():new( HT_EVENT_TYPE_FOCUSOUT ) )
        oF:focusInEvent( HTFocusEvent():new( HT_EVENT_TYPE_FOCUSIN ) )
    ENDIF
    IF o:bValid != NIL .AND. ! Eval( o:bValid )
        RETURN .F.
    ENDIF
    IF ::Fcur == Len( ::FaPages )
        ::accept()
    ELSE
        ::showPage( ::Fcur + 1 )
    ENDIF

RETURN .T.

METHOD FUNCTION back() CLASS HTWizard
    IF ::Fcur > 1
        ::showPage( ::Fcur - 1 )
        RETURN .T.
    ENDIF
RETURN .F.

METHOD PROCEDURE keyEvent( keyEvent ) CLASS HTWizard
    SWITCH keyEvent:key
    CASE K_ALT_N
        ::next()
        keyEvent:accept()
        RETURN
    CASE K_ALT_B
        ::back()
        keyEvent:accept()
        RETURN
    ENDSWITCH
    ::super:keyEvent( keyEvent )
RETURN
