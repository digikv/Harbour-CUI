/** @class HTLogView
 * A view of output that grows: build messages, the output of a command,
 * a log. Each line has a kind (HT_LOG_TEXT, _INFO, _OK, _WARN, _ERROR,
 * _CMD, _TITLE: its color) and optional data (a file and a line ...).
 *
 * It follows the end while the cursor is on the last line; scrolled up it
 * stays where it is and shows how many lines came since ("12 new"); End
 * follows again.
 *
 *   addLine( cText, [nKind], [xData] )  a line (several with LF); without
 *       a kind classify (default ht_logKind(): error / warning) decides
 *   append( cText )  output in pieces: an unfinished last line stays open
 *   runProcess( cCmd, [cDir], [bDone] )  runs a command (the shell) and
 *       shows its output while it runs; bDone( nExit ) when it ends;
 *       isRunning(), kill(), exitCode()
 *   clear(), lineCount(), lineText( n ), lineKind( n ), lineData( n ),
 *   currentLine(), setCurrentLine( n ), text(), selectedText(),
 *   find( cText, [lForward], [lNext] ), nextOfKind( aKinds, [lForward] )
 *
 * Keys: arrows, PgUp/PgDn, Home/End, Left/Right scroll sideways; Shift +
 * Up/Down/PgUp/PgDn marks lines, Ctrl-C / Ctrl-Ins copies them (the
 * current line when nothing is marked); F7 finds, Shift-F7 finds again;
 * F8 / Shift-F8 the next / previous error or warning; Enter / double
 * click runs onActivated( nLine, xData, cText ).
 * @extends HTWidget
 */

#include "hbtui.ch"
#include "inkey.ch"
#include "hbgtinfo.ch"

#define LL_TEXT  1
#define LL_KIND  2
#define LL_DATA  3

/* the kind of an output line by its words */
FUNCTION ht_logKind( cLine )

    LOCAL cL := Lower( cLine )

    IF "error" $ cL .OR. "fatal" $ cL .OR. "undefined reference" $ cL .OR. "cannot find" $ cL .OR. ;
       "unresolved external" $ cL .OR. "failed" $ cL .OR. "cannot access" $ cL .OR. ;
       "no such file" $ cL .OR. "permission denied" $ cL .OR. "not recognized" $ cL
        RETURN HT_LOG_ERROR
    ENDIF
    IF "warning" $ cL
        RETURN HT_LOG_WARN
    ENDIF

RETURN HT_LOG_TEXT

CLASS HTLogView FROM HTWidget

PROTECTED:

    DATA FaLines    INIT {}
    DATA Ftop       INIT 1
    DATA Fcur       INIT 0
    DATA Fleft      INIT 0          /* columns scrolled to the left */
    DATA Fanchor    INIT 0          /* the other end of the marked lines, 0 = none */
    DATA Fnew       INIT 0          /* lines added while not following */
    DATA FlPartial  INIT .F.        /* the last line is not finished yet */
    DATA FmaxLines  INIT 10000
    DATA Ffind      INIT ""
    DATA FnProc     INIT 0
    DATA FnTask
    DATA FnExit     INIT -1
    DATA FbDone

    METHOD addOne( cText, nKind, xData )
    METHOD trim()
    METHOD moveTo( n, lShift )
    METHOD pageRows()
    METHOD poll()
    METHOD finish()
    METHOD repaintSelf()

PUBLIC:

    METHOD new( parent )
    METHOD destroy()
    METHOD paintEvent( event )
    METHOD keyEvent( keyEvent )
    METHOD mouseEvent( eventMouse )
    METHOD handleKey( nKey, lShift, lCtrl )

    METHOD addLine( cText, nKind, xData )
    METHOD append( cText )
    METHOD flush()
    METHOD clear()
    METHOD lineCount()              INLINE Len( ::FaLines )
    METHOD lineText( n )            INLINE IIF( n >= 1 .AND. n <= Len( ::FaLines ), ::FaLines[ n ][ LL_TEXT ], "" )
    METHOD lineKind( n )            INLINE IIF( n >= 1 .AND. n <= Len( ::FaLines ), ::FaLines[ n ][ LL_KIND ], HT_LOG_TEXT )
    METHOD lineData( n )            INLINE IIF( n >= 1 .AND. n <= Len( ::FaLines ), ::FaLines[ n ][ LL_DATA ], NIL )
    METHOD currentLine()            INLINE ::Fcur
    METHOD setCurrentLine( n )
    METHOD isFollowing()            INLINE ::Fcur >= Len( ::FaLines )
    METHOD newLines()               INLINE ::Fnew
    METHOD text()
    METHOD selectedText()
    METHOD markedRange()
    METHOD setMarked( nFrom, nTo )
    METHOD copy()
    METHOD find( cText, lForward, lNext )
    METHOD askFind()
    METHOD nextOfKind( aKinds, lForward )
    METHOD maxLines()               INLINE ::FmaxLines
    METHOD setMaxLines( n )         INLINE ::FmaxLines := Max( 100, n )

    METHOD runProcess( cCmd, cDir, bDone )
    METHOD isRunning()              INLINE ::FnProc > 0
    METHOD kill()
    METHOD exitCode()               INLINE ::FnExit
    METHOD waitProcess( nTimeoutMs )

    PROPERTY classify READWRITE     /* {| cLine | nKind }, NIL = ht_logKind() */
    PROPERTY onActivated READWRITE  /* {| nLine, xData, cText | } */
    PROPERTY onLine READWRITE       /* {| cLine | } a finished line of runProcess() */

ENDCLASS

METHOD new( parent ) CLASS HTLogView
    ::super:new( parent )
    ::setFocusPolicy( HT_FOCUS_STRONG )
    ::FisVisible := .T.
    ::FaLines := {}
RETURN self

METHOD PROCEDURE destroy() CLASS HTLogView
    ::kill()
    ::super:destroy()
RETURN

/*----------------------------------------------------------- lines */

METHOD PROCEDURE addLine( cText, nKind, xData ) CLASS HTLogView

    LOCAL c

    ::flush()
    FOR EACH c IN hb_ATokens( StrTran( hb_CStr( cText ), Chr( 13 ), "" ), Chr( 10 ) )
        ::addOne( c, nKind, xData )
    NEXT
    ::trim()
    ::repaintSelf()

RETURN

/* one line; the cursor goes with it when it was on the last line */
METHOD PROCEDURE addOne( cText, nKind, xData ) CLASS HTLogView

    LOCAL lFollow := ::isFollowing()

    cText := StrTran( cText, Chr( 9 ), "    " )
    IF nKind == NIL
        nKind := IIF( ::Fclassify != NIL, Eval( ::Fclassify, cText ), ht_logKind( cText ) )
    ENDIF
    AAdd( ::FaLines, { cText, nKind, xData } )
    IF lFollow
        ::Fcur := Len( ::FaLines )
    ELSE
        ::Fnew++
    ENDIF

RETURN

/* output in pieces: the lines it finishes, the rest stays as an open last line */
METHOD PROCEDURE append( cText ) CLASS HTLogView

    LOCAL a, i, cOpen := "", lFollow

    IF Empty( cText )
        RETURN
    ENDIF
    IF ::FlPartial                              /* the open line goes on */
        cOpen := ATail( ::FaLines )[ LL_TEXT ]
        lFollow := ::isFollowing() .OR. ::Fcur == Len( ::FaLines ) - 1
        ASize( ::FaLines, Len( ::FaLines ) - 1 )
        ::Fcur := Min( ::Fcur, Len( ::FaLines ) )
        IF lFollow
            ::Fcur := Len( ::FaLines )
        ENDIF
        ::FlPartial := .F.
    ENDIF
    a := hb_ATokens( StrTran( cOpen + cText, Chr( 13 ), "" ), Chr( 10 ) )
    FOR i := 1 TO Len( a )
        IF i == Len( a )
            IF ! Empty( a[ i ] )
                ::addOne( a[ i ], HT_LOG_TEXT )
                ::FlPartial := .T.
            ENDIF
        ELSE
            ::addOne( a[ i ] )
            IF ::FonLine != NIL
                Eval( ::FonLine, a[ i ] )
            ENDIF
        ENDIF
    NEXT
    ::trim()
    ::repaintSelf()

RETURN

/* the open last line is finished (classified) */
METHOD PROCEDURE flush() CLASS HTLogView

    LOCAL a

    IF ::FlPartial
        ::FlPartial := .F.
        a := ATail( ::FaLines )
        a[ LL_KIND ] := IIF( ::Fclassify != NIL, Eval( ::Fclassify, a[ LL_TEXT ] ), ht_logKind( a[ LL_TEXT ] ) )
        IF ::FonLine != NIL
            Eval( ::FonLine, a[ LL_TEXT ] )
        ENDIF
    ENDIF

RETURN

/* at most maxLines: the first ones go */
METHOD PROCEDURE trim() CLASS HTLogView

    LOCAL n := Len( ::FaLines ) - ::FmaxLines

    IF n > 0
        ::FaLines := ht_logDropFirst( ::FaLines, n )
        ::Fcur := Max( IIF( Len( ::FaLines ) > 0, 1, 0 ), ::Fcur - n )
        ::Ftop := Max( 1, ::Ftop - n )
        IF ::Fanchor > 0
            ::Fanchor := Max( 1, ::Fanchor - n )
        ENDIF
    ENDIF

RETURN

METHOD PROCEDURE clear() CLASS HTLogView
    ::FaLines := {}
    ::Ftop := 1
    ::Fcur := 0
    ::Fleft := 0
    ::Fanchor := 0
    ::Fnew := 0
    ::FlPartial := .F.
    ::repaintSelf()
RETURN

METHOD PROCEDURE setCurrentLine( n ) CLASS HTLogView
    ::moveTo( n, .F. )
    ::repaintSelf()
RETURN

/* the cursor to line n; with Shift the marked lines grow */
METHOD PROCEDURE moveTo( n, lShift ) CLASS HTLogView

    IF Len( ::FaLines ) == 0
        RETURN
    ENDIF
    n := Max( 1, Min( n, Len( ::FaLines ) ) )
    IF lShift
        IF ::Fanchor == 0
            ::Fanchor := Max( 1, ::Fcur )
        ENDIF
    ELSE
        ::Fanchor := 0
    ENDIF
    ::Fcur := n
    IF ::isFollowing()
        ::Fnew := 0
    ENDIF

RETURN

METHOD FUNCTION text() CLASS HTLogView

    LOCAL c := "", a

    FOR EACH a IN ::FaLines
        c += a[ LL_TEXT ] + hb_eol()
    NEXT

RETURN c

/* { nFrom, nTo } of the marked lines, else of the current line; {} when empty */
METHOD FUNCTION markedRange() CLASS HTLogView
    IF ::Fcur == 0
        RETURN {}
    ENDIF
    IF ::Fanchor == 0
        RETURN { ::Fcur, ::Fcur }
    ENDIF
RETURN { Min( ::Fanchor, ::Fcur ), Max( ::Fanchor, ::Fcur ) }

METHOD PROCEDURE setMarked( nFrom, nTo ) CLASS HTLogView
    ::moveTo( nFrom, .F. )
    ::moveTo( nTo, .T. )
    ::repaintSelf()
RETURN

METHOD FUNCTION selectedText() CLASS HTLogView

    LOCAL a := ::markedRange(), c := "", i

    IF Len( a ) == 2
        FOR i := a[ 1 ] TO a[ 2 ]
            c += ::FaLines[ i ][ LL_TEXT ] + IIF( i < a[ 2 ], hb_eol(), "" )
        NEXT
    ENDIF

RETURN c

METHOD PROCEDURE copy() CLASS HTLogView
    IF ::Fcur > 0
        hb_gtInfo( HB_GTI_CLIPBOARDDATA, ::selectedText() )
    ENDIF
RETURN

/* the next line holding cText (case-insensitive) from the current one; lNext: not the
   current one itself. @return the line, 0 = none (the cursor stays) */
METHOD FUNCTION find( cText, lForward, lNext ) CLASS HTLogView

    LOCAL n := Len( ::FaLines ), i, nStep, cL

    hb_default( @lForward, .T. )
    hb_default( @lNext, .T. )
    IF Empty( cText ) .OR. n == 0
        RETURN 0
    ENDIF
    ::Ffind := cText
    cL := Lower( cText )
    nStep := IIF( lForward, 1, -1 )
    i := Max( 1, ::Fcur ) + IIF( lNext, nStep, 0 )
    DO WHILE i >= 1 .AND. i <= n
        IF cL $ Lower( ::FaLines[ i ][ LL_TEXT ] )
            ::moveTo( i, .F. )
            ::repaintSelf()
            RETURN i
        ENDIF
        i += nStep
    ENDDO

RETURN 0

/* F7: asks what to find */
METHOD PROCEDURE askFind() CLASS HTLogView

    LOCAL dlg := HTDialog():new( NIL, "Find" ), oEdit, oLbl, lOk

    dlg:resize( 46, 6 )
    dlg:setTitleButtons( .F., .F., .F. )
    oLbl := HTLabel():new( "Text:", dlg )
    oLbl:setGeometry( 1, 1, 6, 1 )
    oEdit := HTLineEdit():new( dlg )
    oEdit:setGeometry( 7, 1, 36, 1 )
    oEdit:setText( ::Ffind )
    dlg:addButtonBar( "Find", "Cancel" )
    dlg:onKey( K_ENTER, {|| dlg:accept() } )
    dlg:setFocusChild( oEdit )
    lOk := dlg:exec() == HT_DIALOG_ACCEPTED
    IF lOk .AND. ! Empty( oEdit:text )
        IF ::find( oEdit:text, .T., .F. ) == 0 .AND. ::find( oEdit:text, .T., .T. ) == 0
            HTToast():show( "Not found: " + oEdit:text, 1500, HT_CLR_TOAST_INFO )
        ENDIF
    ENDIF
    ::repaintSelf()

RETURN

/* the next (previous) line of one of the kinds; 0 = none */
METHOD FUNCTION nextOfKind( aKinds, lForward ) CLASS HTLogView

    LOCAL i, nStep := IIF( hb_defaultValue( lForward, .T. ), 1, -1 )

    hb_default( @aKinds, { HT_LOG_ERROR, HT_LOG_WARN } )
    i := ::Fcur + nStep
    DO WHILE i >= 1 .AND. i <= Len( ::FaLines )
        IF hb_AScan( aKinds, ::FaLines[ i ][ LL_KIND ] ) > 0
            ::moveTo( i, .F. )
            ::repaintSelf()
            RETURN i
        ENDIF
        i += nStep
    ENDDO

RETURN 0

/*----------------------------------------------------------- a process */

/* runs cCmd in cDir (through the shell) and shows what it writes while it runs */
METHOD FUNCTION runProcess( cCmd, cDir, bDone ) CLASS HTLogView

    IF ::FnProc > 0
        RETURN .F.
    ENDIF
    ::FnProc := ht_procStart( cCmd, hb_defaultValue( cDir, "" ) )
    IF ::FnProc == 0
        ::addLine( "Cannot run: " + cCmd, HT_LOG_ERROR )
        RETURN .F.
    ENDIF
    ::FnExit := -1
    ::FbDone := bDone
    ::FnTask := HTEventLoop():scheduleRepeat( {|| ::poll() }, 50 )

RETURN .T.

/* what the process wrote since; its end */
METHOD PROCEDURE poll() CLASS HTLogView

    LOCAL c, nExit

    IF ::FnProc == 0
        RETURN
    ENDIF
    nExit := ht_procExit( ::FnProc )          /* before the read: nothing is lost */
    c := ht_procRead( ::FnProc )
    IF ! Empty( c )
        ::append( IIF( hb_StrIsUTF8( c ), c, ht_oemToUtf8( c ) ) )
    ENDIF
    IF nExit >= 0
        c := ht_procRead( ::FnProc )
        IF ! Empty( c )
            ::append( IIF( hb_StrIsUTF8( c ), c, ht_oemToUtf8( c ) ) )
        ENDIF
        ::FnExit := nExit
        ::finish()
    ENDIF

RETURN

METHOD PROCEDURE finish() CLASS HTLogView

    LOCAL bDone := ::FbDone

    IF ::FnTask != NIL
        HTEventLoop():cancelTask( ::FnTask )
        ::FnTask := NIL
    ENDIF
    ht_procClose( ::FnProc )
    ::FnProc := 0
    ::FbDone := NIL
    ::flush()
    ::repaintSelf()
    IF bDone != NIL
        Eval( bDone, ::FnExit )
    ENDIF

RETURN

/* ends the running command */
METHOD PROCEDURE kill() CLASS HTLogView
    IF ::FnProc > 0
        ht_procKill( ::FnProc )
        ::FnExit := -2
        ::finish()
    ENDIF
RETURN

/* waits for the command (without the event loop: tests, a program without a
   window); .F. = still running after nTimeoutMs */
METHOD FUNCTION waitProcess( nTimeoutMs ) CLASS HTLogView

    LOCAL nEnd := hb_MilliSeconds() + hb_defaultValue( nTimeoutMs, 10000 )

    DO WHILE ::FnProc > 0
        ::poll()
        IF ::FnProc > 0
            IF hb_MilliSeconds() > nEnd
                RETURN .F.
            ENDIF
            hb_idleSleep( 0.02 )
        ENDIF
    ENDDO

RETURN .T.

/*----------------------------------------------------------- keys, mouse */

METHOD FUNCTION pageRows() CLASS HTLogView
RETURN Max( 1, ::Fheight - 1 )

/* .T. when the key was used */
METHOD FUNCTION handleKey( nKey, lShift, lCtrl ) CLASS HTLogView

    hb_default( @lShift, .F. )
    hb_default( @lCtrl, .F. )

    /* Ctrl-C is PgDn (3), Ctrl-Ins is Ins: copy only with Ctrl held */
    IF lCtrl .AND. ( nKey == K_CTRL_C .OR. nKey == K_INS )
        ::copy()
        RETURN .T.
    ENDIF
    SWITCH nKey
    CASE K_UP       ; ::moveTo( ::Fcur - 1, lShift ) ; EXIT
    CASE K_DOWN     ; ::moveTo( ::Fcur + 1, lShift ) ; EXIT
    CASE K_PGUP     ; ::moveTo( ::Fcur - ::pageRows(), lShift ) ; EXIT
    CASE K_PGDN     ; ::moveTo( ::Fcur + ::pageRows(), lShift ) ; EXIT
    CASE K_HOME
    CASE K_CTRL_PGUP ; ::moveTo( 1, lShift ) ; EXIT
    CASE K_END
    CASE K_CTRL_PGDN ; ::moveTo( Len( ::FaLines ), lShift ) ; EXIT
    CASE K_LEFT     ; ::Fleft := Max( 0, ::Fleft - 8 ) ; EXIT
    CASE K_RIGHT    ; ::Fleft += 8 ; EXIT
    CASE K_F7       ; ::askFind() ; RETURN .T.
    CASE K_SH_F7
        IF ::find( ::Ffind, .T., .T. ) == 0 .AND. ! Empty( ::Ffind )
            HTToast():show( "No more: " + ::Ffind, 1200, HT_CLR_TOAST_INFO )
        ENDIF
        RETURN .T.
    CASE K_F8       ; ::nextOfKind( NIL, .T. ) ; RETURN .T.
    CASE K_SH_F8    ; ::nextOfKind( NIL, .F. ) ; RETURN .T.
    CASE K_ENTER
        IF ::Fcur > 0 .AND. ::FonActivated != NIL
            Eval( ::FonActivated, ::Fcur, ::FaLines[ ::Fcur ][ LL_DATA ], ::FaLines[ ::Fcur ][ LL_TEXT ] )
        ENDIF
        RETURN .T.
    OTHERWISE
        RETURN .F.
    ENDSWITCH
    ::repaintSelf()

RETURN .T.

METHOD PROCEDURE keyEvent( keyEvent ) CLASS HTLogView

    LOCAL nShifts := hb_gtInfo( HB_GTI_KBDSHIFTS )

    IF ! HB_ISNUMERIC( nShifts )
        nShifts := 0
    ENDIF
    IF ::handleKey( keyEvent:key, hb_bitAnd( nShifts, HB_GTI_KBD_SHIFT ) != 0, hb_bitAnd( nShifts, HB_GTI_KBD_CTRL ) != 0 )
        keyEvent:accept()
    ENDIF

RETURN

METHOD PROCEDURE mouseEvent( eventMouse ) CLASS HTLogView

    LOCAL n

    SWITCH eventMouse:nKey
    CASE K_LBUTTONDOWN
        n := ::Ftop + eventMouse:mouseRow
        IF eventMouse:mouseRow >= 0 .AND. n <= Len( ::FaLines )
            ::moveTo( n, .F. )
            ::repaintSelf()
        ENDIF
        EXIT
    CASE K_LDBLCLK
        ::handleKey( K_ENTER )
        EXIT
    CASE K_MWFORWARD
        ::Ftop := Max( 1, ::Ftop - 3 )
        ::Fcur := Max( Min( 1, Len( ::FaLines ) ), Min( ::Fcur, ::Ftop + ::Fheight - 1 ) )
        ::repaintSelf()
        EXIT
    CASE K_MWBACKWARD
        ::Ftop := Max( 1, Min( ::Ftop + 3, Len( ::FaLines ) - ::Fheight + 1 ) )
        IF ::Fcur < ::Ftop
            ::Fcur := Min( ::Ftop, Len( ::FaLines ) )
        ENDIF
        IF ::isFollowing()
            ::Fnew := 0
        ENDIF
        ::repaintSelf()
        EXIT
    ENDSWITCH

RETURN

/*----------------------------------------------------------- paint */

METHOD PROCEDURE paintEvent( event ) CLASS HTLogView

    LOCAL nRows := MaxRow() + 1, nW := MaxCol() + 1, i, nRow := 0, cClr, lFoc := ::hasFocus()
    LOCAL cNorm := HTTheme():getColor( HT_CLR_LIST_NORMAL ), nCount := Len( ::FaLines ), a := ::markedRange()
    LOCAL cMark := HTTheme():getColor( HT_CLR_LIST_SEL_UNFOC ), c

    HB_SYMBOL_UNUSED( event )
    IF ::Fcur > 0                                       /* the cursor stays in sight */
        IF ::Fcur < ::Ftop
            ::Ftop := ::Fcur
        ENDIF
        IF ::Fcur >= ::Ftop + nRows
            ::Ftop := ::Fcur - nRows + 1
        ENDIF
    ENDIF
    ::Ftop := Max( 1, Min( ::Ftop, nCount - nRows + 1 ) )
    FOR i := ::Ftop TO Min( ::Ftop + nRows - 1, nCount )
        DO CASE
        CASE i == ::Fcur .AND. lFoc
            cClr := HTTheme():getColor( HT_CLR_LIST_SELECTED )
        CASE Len( a ) == 2 .AND. ::Fanchor > 0 .AND. i >= a[ 1 ] .AND. i <= a[ 2 ]
            cClr := cMark
        OTHERWISE
            cClr := ht_logColor( ::FaLines[ i ][ LL_KIND ], cNorm )
        ENDCASE
        c := ::FaLines[ i ][ LL_TEXT ]
        IF ::Fleft > 0
            c := SubStr( c, ::Fleft + 1 )
        ENDIF
        DispOutAt( nRow, 0, ht_cellPadR( ht_cellLeft( c, nW ), nW ), cClr )
        nRow++
    NEXT
    DO WHILE nRow < nRows
        DispOutAt( nRow, 0, Space( nW ), cNorm )
        nRow++
    ENDDO
    IF ::Fnew > 0 .AND. nW > 14                          /* scrolled up: what came since */
        c := " " + ht_glyph( 0x2193, "v" ) + " " + hb_ntos( ::Fnew ) + " new "
        DispOutAt( nRows - 1, nW - Len( c ), c, HTTheme():getColor( HT_CLR_TOAST_INFO ) )
    ENDIF

RETURN

METHOD PROCEDURE repaintSelf() CLASS HTLogView

    LOCAL parent := ::parent()

    IF parent != NIL .AND. parent:isDerivedFrom( "HTWidget" ) .AND. ::FisVisible
        parent:repaintChild( self )
    ENDIF

RETURN

/* the color of a kind of line */
FUNCTION ht_logColor( nKind, cNorm )

    SWITCH nKind
    CASE HT_LOG_ERROR ; RETURN HTTheme():getColor( HT_CLR_TOAST_ERROR )
    CASE HT_LOG_WARN  ; RETURN HTTheme():getColor( HT_CLR_TOAST_WARNING )
    CASE HT_LOG_OK    ; RETURN HTTheme():getColor( HT_CLR_TOAST_SUCCESS )
    CASE HT_LOG_INFO  ; RETURN HTTheme():getColor( HT_CLR_TOAST_INFO )
    CASE HT_LOG_TITLE ; RETURN HTTheme():getColor( HT_CLR_LIST_SEL_UNFOC )
    CASE HT_LOG_CMD   ; RETURN HTTheme():getColor( HT_CLR_GET_READONLY )
    ENDSWITCH

RETURN hb_defaultValue( cNorm, HTTheme():getColor( HT_CLR_LIST_NORMAL ) )

/* the array without its first n elements */
STATIC FUNCTION ht_logDropFirst( a, n )
    IF n <= 0
        RETURN a
    ENDIF
RETURN ASize( ACopy( a, a, n + 1 ), Len( a ) - n )
