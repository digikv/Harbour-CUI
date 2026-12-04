/** @class HTEventLoop
 * Unified event loop singleton. Provides shared event polling and dispatch
 * for all modal contexts (main window, dialogs, dropdown menus).
 *
 * Phase 1: poll() + run() — unified input handling with mouse movement.
 * Phase 2: schedule()/scheduleRepeat() — task queue for deferred execution.
 *
 * @example
 *   /* Main application */
 *   HTEventLoop():run( mainWindow, {|| app:isRunning() } )
 *
 *   /* Modal dialog */
 *   HTEventLoop():run( dialog, {|| dialog:isRunning() } )
 *
 *   /* Schedule a task (Phase 2) */
 *   hTask := HTEventLoop():schedule( {|| RefreshData() }, 5000 )
 *   hTask:cancel()
 *
 *   /* Work in a thread (a program linked with -mt), the result in the UI thread */
 *   HTEventLoop():runInThread( {|| Download() }, {| x, oErr | Show( x, oErr ) } )
 */

#include "hbtui.ch"
#include "inkey.ch"
#include "hbthread.ch"

SINGLETON CLASS HTEventLoop

PROTECTED:

    DATA FmouseRow INIT -1
    DATA FmouseCol INIT -1
    DATA FaTasks   INIT {}    /* Phase 2: { { nRunAtSec, bTask, lRepeat, nIntervalSec, nId }, ... } */
    DATA FnNextId  INIT 0

PUBLIC:

    CONSTRUCTOR new()

    METHOD poll( nTimeout )
    METHOD run( oTarget, bCondition )
    METHOD runPendingTasks()

    /* Phase 2: task scheduling */
    METHOD schedule( bTask, nDelayMs )
    METHOD scheduleRepeat( bTask, nIntervalMs )
    METHOD cancelTask( nTaskId )
    METHOD runInThread( bWork, bDone, nPollMs )

    METHOD handleResize()

ENDCLASS

/** Creates the singleton instance. */
METHOD new() CLASS HTEventLoop
RETURN self

/** Polls for one input event (keyboard, mouse click, or mouse movement).
 * Also checks for toast expiration and runs pending tasks.
 * @param nTimeout Inkey timeout in seconds (default 0.05)
 * @return HTEvent instance, or NIL if no event
 */
METHOD FUNCTION poll( nTimeout ) CLASS HTEventLoop

    LOCAL nKey
    LOCAL nRow, nCol
    LOCAL nNext

    DEFAULT nTimeout := 0.05

    /* check toast expiration */
    HTToast():checkExpired()

    /* run pending scheduled tasks */
    ::runPendingTasks()

#ifdef __PLATFORM__WINDOWS
    /*
     * Win32/gtwvt path: drain coalesced mouse queue first.
     * During Inkey() the subclassed WndProc fills the queue; MOVE is
     * coalesced so drag does not flood the event loop.
     * Not compiled on Linux/macOS: there the Inkey path below handles the
     * mouse (gtxwc / gttrm report clicks and moves through Inkey).
     */
    IF ht_WinMouseActive()
        nRow := 0
        nCol := 0
        nKey := ht_WinMouseNext( @nRow, @nCol )
        IF nKey != 0
            ::FmouseRow := nRow
            ::FmouseCol := nCol
            RETURN HTMouseEvent():new( nKey, nRow, nCol )
        ENDIF

        nKey := Inkey( nTimeout )

        /* discard GT mouse keys — already handled via WndProc queue */
        IF nKey >= K_MINMOUSE .AND. nKey <= K_MAXMOUSE
            /* another message may have been queued during Inkey */
            nRow := 0
            nCol := 0
            nKey := ht_WinMouseNext( @nRow, @nCol )
            IF nKey != 0
                ::FmouseRow := nRow
                ::FmouseCol := nCol
                RETURN HTMouseEvent():new( nKey, nRow, nCol )
            ENDIF
            RETURN NIL
        ENDIF

        IF nKey = 0
            RETURN NIL
        ENDIF

        IF nKey = HB_K_RESIZE
            ::handleResize()
            RETURN NIL
        ENDIF

        RETURN HTKeyEvent():new( nKey )
    ENDIF
#endif

    /* Portable path (gtxwc / gttrm on Linux, gtnul, or Windows GTs without
       the WndProc bridge): Inkey + coalesce MOVE */
    nKey := Inkey( nTimeout )
    nRow := mRow( .T. )
    nCol := mCol( .T. )

    IF nKey == K_MOUSEMOVE
        /*
         * gtxwc queues every MotionNotify. Drain the flood and keep the
         * last cell position — same idea as ht_winmouse.c s_fHaveMove.
         * If a click/key arrives while draining, prefer it (clicks first).
         * Inkey() without a timeout returns at once (0 = queue empty);
         * Inkey( 0 ) would block until the next event and freeze the app
         * (no repaint, toasts or scheduled tasks) after every mouse move.
         */
        DO WHILE .T.
            nNext := Inkey()
            IF nNext == K_MOUSEMOVE
                nRow := mRow( .T. )
                nCol := mCol( .T. )
            ELSEIF nNext != 0
                nKey := nNext
                nRow := mRow( .T. )
                nCol := mCol( .T. )
                EXIT
            ELSE
                EXIT
            ENDIF
        ENDDO

        IF nKey == K_MOUSEMOVE
            IF ::FmouseRow == nRow .AND. ::FmouseCol == nCol
                RETURN NIL
            ENDIF
            ::FmouseRow := nRow
            ::FmouseCol := nCol
            RETURN HTMouseEvent():new( K_MOUSEMOVE, nRow, nCol )
        ENDIF
        /* nKey is now a button/key that superseded the move flood */
    ENDIF

    IF nKey = 0
        /* some GTs update position without a MOVE key — synthesize one */
        IF ::FmouseRow >= 0 .AND. ( nRow != ::FmouseRow .OR. nCol != ::FmouseCol )
            ::FmouseRow := nRow
            ::FmouseCol := nCol
            RETURN HTMouseEvent():new( K_MOUSEMOVE, nRow, nCol )
        ENDIF
        ::FmouseRow := nRow
        ::FmouseCol := nCol
        RETURN NIL
    ENDIF

    IF nKey >= K_MINMOUSE .AND. nKey <= K_MAXMOUSE
        ::FmouseRow := nRow
        ::FmouseCol := nCol
        RETURN HTMouseEvent():new( nKey, nRow, nCol )
    ENDIF

    /* GT events (only with HB_INKEY_GTEVENT in the mask, set on non-Windows) */
    SWITCH nKey
    CASE HB_K_RESIZE
        /* gtxwc: the window was resized/maximized and the grid followed */
        ::handleResize()
        RETURN NIL
    CASE HB_K_CLOSE
    CASE HB_K_TERMINATE
        /* window close button / system shutdown request */
        HTApplication():quit()
        RETURN NIL
    CASE HB_K_GOTFOCUS
    CASE HB_K_LOSTFOCUS
    CASE HB_K_CONNECT
    CASE HB_K_DISCONNECT
    CASE HB_K_MENU
        /* not keys: never dispatch them to widgets */
        RETURN NIL
    ENDSWITCH

RETURN HTKeyEvent():new( nKey )

/** Core event loop. Polls for events, dispatches to the target widget,
 * and repeats until the condition block returns .F.
 * @param oTarget HTWidget to receive events
 * @param bCondition Code block returning .T. to continue, .F. to stop
 */
METHOD PROCEDURE run( oTarget, bCondition ) CLASS HTEventLoop

    LOCAL event

    DO WHILE Eval( bCondition )

        event := ::poll()

        IF event != NIL
            /* the Win32 mouse queue reports screen-absolute cells: the
               target hit-tests in its own window's coordinates (as in
               HTApplication:exec) */
            IF event:className() == "HTMOUSEEVENT" .AND. oTarget:windowId != NIL
                cui_wSelect( oTarget:windowId, .F. )
                event:mouseRow := event:mouseAbsRow - cui_wRow()
                event:mouseCol := event:mouseAbsCol - cui_wCol()
            ENDIF
            event:setWidget( oTarget )
            oTarget:event( event )
            /* keep the hardware cursor on the focused editor */
            HTApplication():syncCursor()
        ENDIF

    ENDDO

RETURN

/** Runs any pending scheduled tasks whose execution time has arrived. */
METHOD PROCEDURE runPendingTasks() CLASS HTEventLoop

    LOCAL i, nNow, task

    IF Len( ::FaTasks ) = 0
        RETURN
    ENDIF

    nNow := Seconds()

    FOR i := Len( ::FaTasks ) TO 1 STEP -1
        IF i > Len( ::FaTasks )       /* a task removed / ran others meanwhile */
            LOOP
        ENDIF
        task := ::FaTasks[ i ]
        IF nNow >= task[ 1 ]
            /* reschedule / remove BEFORE running it: a task that opens a modal
               dialog polls events (and so pending tasks) in its own loop - it
               must not run again from there */
            IF task[ 3 ]
                task[ 1 ] := nNow + task[ 4 ]
            ELSE
                hb_ADel( ::FaTasks, i, .T. )
            ENDIF
            Eval( task[ 2 ] )
        ENDIF
    NEXT

RETURN

/** Schedules a one-shot task to run after a delay.
 * @param bTask Code block to execute
 * @param nDelayMs Delay in milliseconds
 * @return Numeric task ID (use cancelTask() to cancel)
 */
METHOD FUNCTION schedule( bTask, nDelayMs ) CLASS HTEventLoop

    LOCAL nId

    DEFAULT nDelayMs := 0

    ::FnNextId++
    nId := ::FnNextId

    AAdd( ::FaTasks, { Seconds() + nDelayMs / 1000, bTask, .F., 0, nId } )

RETURN nId

/** Schedules a repeating task at a fixed interval.
 * @param bTask Code block to execute
 * @param nIntervalMs Interval in milliseconds
 * @return Numeric task ID (use cancelTask() to cancel)
 */
METHOD FUNCTION scheduleRepeat( bTask, nIntervalMs ) CLASS HTEventLoop

    LOCAL nId

    DEFAULT nIntervalMs := 1000

    ::FnNextId++
    nId := ::FnNextId

    AAdd( ::FaTasks, { Seconds() + nIntervalMs / 1000, bTask, .T., nIntervalMs / 1000, nId } )

RETURN nId

/** Cancels a scheduled task by its ID.
 * @param nTaskId Task ID returned by schedule() or scheduleRepeat()
 */
METHOD PROCEDURE cancelTask( nTaskId ) CLASS HTEventLoop

    LOCAL i

    FOR i := Len( ::FaTasks ) TO 1 STEP -1
        IF ::FaTasks[ i ][ 5 ] == nTaskId
            ADel( ::FaTasks, i )
            ASize( ::FaTasks, Len( ::FaTasks ) - 1 )
            EXIT
        ENDIF
    NEXT

RETURN

/** Runs bWork in a thread of its own and, when it ends, bDone( xResult, oError )
 * in this (the UI) thread, from the task queue - so while a dialog's loop runs too.
 * The thread must not paint nor touch widgets: only the UI thread does. It sees the
 * PUBLIC variables (HB_THREAD_INHERIT_PUBLIC) and starts with copies of the SETs,
 * with its own work areas (open the tables again there). A runtime error ends the
 * work: it comes to bDone as oError (xResult NIL).
 * Without the MT VM (a program built without -mt) or when no thread can be made,
 * bWork runs at once and bDone right after it - the same result, only blocking.
 * @param bWork   the work, its return value is xResult
 * @param bDone   {| xResult, oError | ... } (optional)
 * @param nPollMs how often the end is checked (default 100)
 * @return .T. when the work runs in a thread
 */
METHOD FUNCTION runInThread( bWork, bDone, nPollMs ) CLASS HTEventLoop

    LOCAL pThread := NIL, aTask, aRes

    DEFAULT nPollMs := 100

    IF hb_mtvm()
        pThread := hb_threadStart( HB_THREAD_INHERIT_PUBLIC, {|| ht_threadBody( bWork ) } )
    ENDIF
    IF pThread == NIL
        aRes := ht_threadBody( bWork )
        IF bDone != NIL
            Eval( bDone, aRes[ 1 ], aRes[ 2 ] )
        ENDIF
        RETURN .F.
    ENDIF
    aTask := { 0 }
    aTask[ 1 ] := ::scheduleRepeat( {|| ht_threadPoll( Self, pThread, bDone, aTask ) }, nPollMs )

RETURN .T.

/* the task that waits for the thread: bDone once it ended */
STATIC PROCEDURE ht_threadPoll( oLoop, pThread, bDone, aTask )

    LOCAL aRet := NIL

    IF hb_threadWait( pThread, 0 ) > 0
        oLoop:cancelTask( aTask[ 1 ] )
        hb_threadJoin( pThread, @aRet )
        IF ! HB_ISARRAY( aRet )
            aRet := { NIL, NIL }
        ENDIF
        IF bDone != NIL
            Eval( bDone, aRet[ 1 ], aRet[ 2 ] )
        ENDIF
    ENDIF

RETURN

/* the thread's body: { xResult, oError } */
STATIC FUNCTION ht_threadBody( bWork )

    LOCAL xResult := NIL, oError := NIL

    BEGIN SEQUENCE WITH {| e | Break( e ) }
        xResult := Eval( bWork )
    RECOVER USING oError
        xResult := NIL
    END SEQUENCE

RETURN { xResult, oError }

/** Handles terminal resize (HB_K_RESIZE).
 * Updates the desktop dimensions, resets the window board, and repaints
 * all top-level windows so they render correctly in the new grid.
 */
METHOD PROCEDURE handleResize() CLASS HTEventLoop

    LOCAL app, desktop, window, key
    LOCAL nOldWin

    app := HTApplication()
    IF app = NIL
        RETURN
    ENDIF

    nOldWin := cui_wSelect()
    DispBegin()

    /* update desktop to new screen dimensions */
    desktop := app:desktop
    IF desktop != NIL
        desktop:setGeometry( 0, 0, ht_ScreenMaxCol() + 1, ht_ScreenMaxRow() + 1 )
        cui_wSelect( 0 )
        cui_wBoard()
        desktop:paintEvent( HTPaintEvent():new() )
        /* the desktop fill wiped the screen: lay the windows back from their
           layers, so the repaints below (which snapshot windows above the
           one they paint) start from a consistent stack */
        ht_winCompose( 0 )
    ENDIF

    /* repaint all top-level windows; the fullscreen shell (HTMainWindow)
       first follows the new grid — on gtxwc a window resize changes the
       grid (it has no font-scaling mode), on gtwvt the grid stays */
    FOR EACH key IN hb_hKeys( app:topLevelWindows )
        window := app:topLevelWindows[ key ]
        IF key != 0 .AND. window != NIL .AND. window:isDerivedFrom( "HTWidget" )
            IF window:isDerivedFrom( "HTMainWindow" )
                window:screenResized()
            ENDIF
            window:repaint()
        ENDIF
    NEXT

    DispEnd()

    /* repaints select their own window: give the keyboard back */
    cui_wSelect( nOldWin, .F. )

    /* reset mouse tracking (grid changed) */
    ::FmouseRow := -1
    ::FmouseCol := -1

RETURN
