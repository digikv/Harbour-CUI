/** @class HTFileDialog
 * Choosing a file or a folder: a tree of the folders on the left and the
 * files of the current folder on the right (the panes of an HTSplitter),
 * the recent folders on the top, the name and the type (filters) below.
 *
 *   ht_getOpenFileName( cTitle, cStart, xFilters )   -> cFile or ""
 *   ht_getOpenFileNames( cTitle, cStart, xFilters )  -> { cFile, ... } or {}
 *   ht_getSaveFileName( cTitle, cStart, xFilters )   -> cFile or "" (asks to replace)
 *   ht_getExistingDirectory( cTitle, cStart )        -> cDir (with separator) or ""
 *
 * or the object: HTFileDialog():new( cTitle, HT_FILE_OPEN / SAVE / FOLDER ),
 * setDirectory(), setFileName(), setFilters(), setMultiSelect(), setDirBlock()
 * (another source of files, e.g. a LetoDB server), exec(), selectedFiles().
 *
 * xFilters: "*.prg;*.ch", or { { "Harbour", "*.prg;*.ch" }, "Tables (*.dbf)" };
 * "All files" is added when no filter shows every file.
 *
 * Keys in the list: Enter opens a folder / takes a file, Backspace goes up,
 * typing finds a name, Space / Ins mark files (multi select), * inverts,
 * Ctrl-F3 / F4 / F5 / F6 sort by name / extension / date / size (again:
 * reversed), a click on a column title sorts by it. In the dialog: Alt-H
 * shows the hidden files, F5 reads the folder again, Ctrl-PgUp goes up.
 * The name may be a file, a folder (goes there), a path, or a mask
 * ("*.txt" filters the list).
 * @extends HTDialog
 */

#include "hbtui.ch"
#include "inkey.ch"

/* an entry of the list */
#define FE_NAME     1
#define FE_SIZE     2
#define FE_DATE     3
#define FE_TIME     4
#define FE_ATTR     5
#define FE_DIR      6

#define _FD_RECENT_MAX  12

STATIC s_aRecent := {}

CLASS HTFileDialog FROM HTDialog

PROTECTED:

    DATA Fmode          INIT HT_FILE_OPEN
    DATA Fdir           INIT ""
    DATA FfileName      INIT ""
    DATA Ffilters       INIT {}
    DATA Ffilter        INIT 1
    DATA Fmulti         INIT .F.
    DATA FmustExist     INIT .T.
    DATA Foverwrite     INIT .T.
    DATA Fsuffix        INIT ""
    DATA Fhidden        INIT .F.
    DATA FdirBlock      INIT NIL
    DATA Fsep           INIT NIL
    DATA Froots         INIT NIL
    DATA FallMask       INIT NIL
    DATA FcaseSens      INIT NIL
    DATA Fresult        INIT {}
    DATA Fbuilt         INIT .F.
    DATA Fsync          INIT .F.
    DATA FlastError     INIT ""

    DATA oPath
    DATA oCrumb
    DATA oSplit
    DATA oTree
    DATA oList
    DATA oName
    DATA oType
    DATA oInfo
    DATA aButtons

    METHOD build()
    METHOD readEntries( cDir )
    METHOD treeKids( oNode )
    METHOD syncTree()
    METHOD syncPath()
    METHOD showInfo()
    METHOD listChanged( aEntry )
    METHOD listActivated( aEntry )
    METHOD warn( cText )
    METHOD rootOf( cPath )
    METHOD isLocal()            INLINE ::FdirBlock == NIL
    METHOD same( c1, c2 )
    METHOD suffix()
    METHOD finish( aFiles )
    METHOD repaintWidget( o )

PUBLIC:

    METHOD new( cTitle, nMode )
    METHOD exec()
    METHOD keyEvent( keyEvent )

    METHOD mode()               INLINE ::Fmode
    METHOD setMode( n )         INLINE ::Fmode := n
    METHOD directory()          INLINE ::Fdir
    METHOD setDirectory( cDir )
    METHOD setFileName( cName )
    METHOD fileName()           INLINE IIF( ::oName == NIL, ::FfileName, AllTrim( ::oName:text ) )
    METHOD setFilters( xFilters )
    METHOD filters()            INLINE AClone( ::Ffilters )
    METHOD setFilter( n )
    METHOD currentFilter()      INLINE ::Ffilter
    METHOD setMultiSelect( l )  INLINE ::Fmulti := l
    METHOD setMustExist( l )    INLINE ::FmustExist := l
    METHOD setConfirmOverwrite( l ) INLINE ::Foverwrite := l
    METHOD setDefaultSuffix( c ) INLINE ::Fsuffix := c
    METHOD setShowHidden( l )
    METHOD setDirBlock( bDir, cSep, aRoots, cAllMask )
    METHOD setRoots( aRoots )   INLINE ::Froots := aRoots
    METHOD roots()
    METHOD separator()          INLINE ::Fsep
    METHOD selectedFiles()      INLINE AClone( ::Fresult )
    METHOD selectedFile()       INLINE IIF( Len( ::Fresult ) > 0, ::Fresult[ 1 ], "" )
    METHOD lastError()          INLINE ::FlastError
    METHOD fileList()           INLINE ( ::prepare(), ::oList )
    METHOD folderTree()         INLINE ( ::prepare(), ::oTree )

    METHOD prepare()
    METHOD goTo( cDir, cSelect, lTree )
    METHOD goUp()
    METHOD tryAccept()
    METHOD matches( cName )
    METHOD resolve( cText )
    METHOD normalize( cPath )
    METHOD isAbsolute( cPath )
    METHOD isRoot( cDir )
    METHOD parentOf( cDir )
    METHOD dirSep( cDir )
    METHOD dirExists( cPath )
    METHOD fileExists( cPath )

ENDCLASS

METHOD new( cTitle, nMode ) CLASS HTFileDialog

    ::super:new( NIL, hb_defaultValue( cTitle, "" ) )
    ::Fmode := hb_defaultValue( nMode, HT_FILE_OPEN )
    ::Fsep := hb_ps()
    ::FallMask := hb_osFileMask()
#ifdef __PLATFORM__WINDOWS
    ::FcaseSens := .F.
#else
    ::FcaseSens := .T.
#endif
    ::Fdir := ::dirSep( hb_cwd() )
    ::setFilters( NIL )

RETURN self

/* builds the widgets and reads the folder: exec() calls it, a program may
   call it before (to look at the list without showing the dialog) */
METHOD PROCEDURE prepare() CLASS HTFileDialog
    IF ! ::Fbuilt
        ::Fbuilt := .T.
        ::build()
        IF ! ::goTo( ::Fdir, ::FfileName )
            ::goTo( ::dirSep( hb_cwd() ) )
        ENDIF
    ENDIF
RETURN

METHOD PROCEDURE build() CLASS HTFileDialog

    LOCAL nW := Max( 44, Min( 100, ht_ScreenMaxCol() - 1 ) )
    LOCAL nH := Max( 16, Min( 34, ht_ScreenMaxRow() - 1 ) )
    LOCAL nIW := nW - 4, nListH := nH - 7, nTree, nType, cOk

    ::resize( nW, nH )

    HTLabel():new( "Folder:", self ):setGeometry( 1, 0, 8, 1 )
    ::oPath := HTComboBox():new( self )
    ::oPath:setGeometry( 9, 0, nIW - 8, 1 )
    ::oPath:onChanged := {| n | IIF( ::Fsync .OR. n < 1, NIL, ::goTo( ::oPath:currentData() ) ) }

    /* the folder as parts to click (the mouse; Backspace in the list goes up) */
    ::oCrumb := HTBreadcrumb():new( self )
    ::oCrumb:setFocusPolicy( HT_FOCUS_NONE )
    ::oCrumb:setGeometry( 9, 1, nIW - 8, 1 )
    ::oCrumb:onSelected := {| c | IIF( ::Fsync, NIL, ::goTo( c ) ) }

    /* the folders | the files: drag the bar (the mouse only, Tab moves the focus) */
    ::oSplit := HTSplitter():new( HT_SPLIT_VERTICAL, self )
    ::oSplit:setFocusPolicy( HT_FOCUS_NONE )
    ::oSplit:setGeometry( 1, 2, nIW, nListH - 1 )
    ::oTree := HTTreeView():new( ::oSplit )
    ::oTree:onLoad := {| o | ::treeKids( o ) }
    ::oTree:onChanged := {| o | IIF( ::Fsync, NIL, ::goTo( o:userData, NIL, .F. ) ) }
    ::oTree:onActivated := {|| ::setFocusChild( ::oList ), ::repaintWidget( ::oTree ), ::repaintWidget( ::oList ) }
    ::oList := HTFileList():new( ::oSplit )
    ::oList:setMultiSelect( ::Fmulti .AND. ::Fmode == HT_FILE_OPEN )
    ::oList:setCaseSensitive( ::FcaseSens )
    ::oList:setSeparator( ::Fsep )
    ::oList:onChanged := {| a | ::listChanged( a ) }
    ::oList:onActivated := {| a | ::listActivated( a ) }
    ::oList:onParent := {|| ::goUp() }
    ::oSplit:addWidget( ::oTree )
    ::oSplit:addWidget( ::oList )
    ::oSplit:setMinimum( 10 )
    nTree := Max( 14, Int( nIW * 0.3 ) )
    ::oSplit:setSizes( { nTree, nIW - nTree - 1 } )
    ::roots()
    AEval( ::Froots, {| c | ::oTree:addNode( c, NIL, c, .T. ) } )

    HTLabel():new( IIF( ::Fmode == HT_FILE_FOLDER, "Path:", "Name:" ), self ):setGeometry( 1, nH - 6, 8, 1 )
    ::oName := HTFileNameEdit():new( self )
    ::oName:setGeometry( 9, nH - 6, nIW - 8, 1 )
    ::oName:bEnter := {|| ::tryAccept() }
    ::oName:bDown := {|| ::setFocusChild( ::oList ), ::repaintWidget( ::oName ), ::repaintWidget( ::oList ) }
    ::oName:setText( ::FfileName )

    nType := Max( 16, Int( ( nIW - 8 ) * 0.55 ) )
    IF ::Fmode != HT_FILE_FOLDER
        HTLabel():new( "Type:", self ):setGeometry( 1, nH - 5, 8, 1 )
        ::oType := HTComboBox():new( self )
        ::oType:setGeometry( 9, nH - 5, nType, 1 )
        AEval( ::Ffilters, {| a | ::oType:addItem( ht_fdFilterLabel( a ), a ) } )
        ::oType:setCurrentIndex( ::Ffilter )
        ::oType:onChanged := {| n | ::setFilter( n ) }
    ENDIF
    ::oInfo := HTLabel():new( "", self )
    ::oInfo:setGeometry( 10 + nType, nH - 5, Max( 1, nIW - nType - 9 ), 1 )

    DO CASE
    CASE ::Fmode == HT_FILE_SAVE   ; cOk := "Save"
    CASE ::Fmode == HT_FILE_FOLDER ; cOk := "Choose"
    OTHERWISE                      ; cOk := "Open"
    ENDCASE
    ::aButtons := ::addButtonBar( cOk, "Cancel" )
    ::aButtons[ 1 ]:onClicked := {|| ::tryAccept() }

    ::setFocusChild( IIF( ::Fmode == HT_FILE_SAVE, ::oName, ::oList ) )

RETURN

METHOD FUNCTION exec() CLASS HTFileDialog

    LOCAL nResult, c

    ::prepare()
    ::Fresult := {}
    nResult := ::super:exec()
    IF nResult == HT_DIALOG_ACCEPTED .AND. Len( ::Fresult ) > 0 .AND. ::isLocal()
        c := IIF( ::Fmode == HT_FILE_FOLDER, ::Fresult[ 1 ], hb_FNameDir( ::Fresult[ 1 ] ) )
        ht_fileDialogAddRecent( c )
    ENDIF

RETURN nResult

METHOD PROCEDURE keyEvent( keyEvent ) CLASS HTFileDialog

    SWITCH keyEvent:key
    CASE K_ALT_H
        keyEvent:accept()
        ::setShowHidden( ! ::Fhidden )
        RETURN
    CASE K_F5
        keyEvent:accept()
        ::goTo( ::Fdir, IIF( ::oList:current() == NIL, NIL, ::oList:current()[ FE_NAME ] ) )
        RETURN
    CASE K_CTRL_PGUP
        keyEvent:accept()
        ::goUp()
        RETURN
    ENDSWITCH
    ::super:keyEvent( keyEvent )

RETURN

/*---------------------------------------------------------------- settings */

METHOD PROCEDURE setDirectory( cDir ) CLASS HTFileDialog
    IF HB_ISSTRING( cDir ) .AND. ! Empty( cDir )
        cDir := ::dirSep( IIF( ::isLocal(), hb_DirSepToOS( cDir ), cDir ) )
        IF ::Fbuilt
            ::goTo( cDir )
        ELSE
            ::Fdir := cDir
        ENDIF
    ENDIF
RETURN

/* a name, or a path: its folder becomes the current one */
METHOD PROCEDURE setFileName( cName ) CLASS HTFileDialog

    LOCAL cDir

    IF ! HB_ISSTRING( cName )
        RETURN
    ENDIF
    IF ::isLocal()
        cName := hb_DirSepToOS( cName )
    ENDIF
    IF ::Fsep $ cName
        cDir := Left( cName, RAt( ::Fsep, cName ) )
        cName := SubStr( cName, RAt( ::Fsep, cName ) + 1 )
        ::setDirectory( IIF( ::isAbsolute( cDir ), cDir, ::Fdir + cDir ) )
    ENDIF
    ::FfileName := cName
    IF ::oName != NIL
        ::oName:setText( cName )
        ::repaintWidget( ::oName )
    ENDIF

RETURN

METHOD PROCEDURE setFilters( xFilters ) CLASS HTFileDialog
    ::Ffilters := ht_fdFilters( xFilters )
    ::Ffilter := 1
RETURN

METHOD PROCEDURE setFilter( n ) CLASS HTFileDialog
    IF n >= 1 .AND. n <= Len( ::Ffilters )
        ::Ffilter := n
        IF ::oType != NIL
            ::oType:setCurrentIndex( n )
        ENDIF
        IF ::Fbuilt
            ::goTo( ::Fdir )
        ENDIF
    ENDIF
RETURN

METHOD PROCEDURE setShowHidden( l ) CLASS HTFileDialog
    ::Fhidden := l
    IF ::Fbuilt
        ::goTo( ::Fdir )
    ENDIF
RETURN

/* another source of files: bDir {| cDir, cMask | aDirectory } returns what
   Directory() returns ("D" in the attributes for a folder); cSep the separator
   of its paths, aRoots the top folders (e.g. { "//server:2812/" }) */
METHOD PROCEDURE setDirBlock( bDir, cSep, aRoots, cAllMask ) CLASS HTFileDialog
    ::FdirBlock := bDir
    ::Fsep := hb_defaultValue( cSep, "/" )
    ::FallMask := hb_defaultValue( cAllMask, "*.*" )
    IF HB_ISARRAY( aRoots )
        ::Froots := aRoots
    ENDIF
    IF HB_ISARRAY( ::Froots ) .AND. Len( ::Froots ) > 0 .AND. ! Left( ::Fdir, Len( ::Froots[ 1 ] ) ) == ::Froots[ 1 ]
        ::Fdir := ::Froots[ 1 ]
    ENDIF
RETURN

/* the top folders of the tree: the drives (Windows), / and the home folder */
METHOD FUNCTION roots() CLASS HTFileDialog

    LOCAL a := {}, c

    IF HB_ISARRAY( ::Froots )
        RETURN ::Froots
    ENDIF
#ifdef __PLATFORM__WINDOWS
    FOR EACH c IN "CDEFGHIJKLMNOPQRSTUVWXYZ"
        IF hb_DirExists( c + ":\" )
            AAdd( a, c + ":\" )
        ENDIF
    NEXT
    IF ! Left( ::Fdir, 2 ) == "\\" .AND. ! ( SubStr( ::Fdir, 2, 1 ) == ":" .AND. ;
       hb_AScan( a, Upper( Left( ::Fdir, 3 ) ),,, .T. ) > 0 )
        IF ! Empty( ::rootOf( ::Fdir ) )
            AAdd( a, ::rootOf( ::Fdir ) )
        ENDIF
    ENDIF
#elif defined( __PLATFORM__ANDROID )
    /* Download, the shared storage, the app's own folder (set by Harbour-GUI's
       activity), then / (most of it cannot be read) */
    FOR EACH c IN { GetEnv( "HG_DOWNLOAD" ), GetEnv( "HG_STORAGE" ), GetEnv( "HG_FILES" ) }
        IF ! Empty( c ) .AND. hb_DirExists( c )
            AAdd( a, ::dirSep( c ) )
        ENDIF
    NEXT
    AAdd( a, "/" )
#else
    AAdd( a, "/" )
    c := GetEnv( "HOME" )
    IF ! Empty( c ) .AND. ! c == "/"
        AAdd( a, ::dirSep( c ) )
    ENDIF
#endif
    ::Froots := a

RETURN a

/*---------------------------------------------------------------- reading */

/* the entries of a folder (no . and ..), NIL when it cannot be read */
METHOD FUNCTION readEntries( cDir ) CLASS HTFileDialog

    LOCAL aRaw, a, aOut := {}

    IF ::isLocal()
        IF ! hb_DirExists( cDir )
            RETURN NIL
        ENDIF
        aRaw := Directory( cDir + ::FallMask, IIF( ::Fhidden, "DHS", "D" ) )
    ELSE
        BEGIN SEQUENCE WITH {| e | Break( e ) }
            aRaw := Eval( ::FdirBlock, cDir, ::FallMask )
        RECOVER
            aRaw := NIL
        END SEQUENCE
        IF ! HB_ISARRAY( aRaw )
            RETURN NIL
        ENDIF
    ENDIF
    FOR EACH a IN aRaw
        IF HB_ISARRAY( a ) .AND. Len( a ) >= 5 .AND. ! a[ 1 ] == "." .AND. ! a[ 1 ] == ".."
            IF ! ::Fhidden .AND. ( "H" $ a[ 5 ] .OR. ( ! ::isLocal() .AND. Left( a[ 1 ], 1 ) == "." ) )
                LOOP
            ENDIF
            AAdd( aOut, { a[ 1 ], a[ 2 ], a[ 3 ], a[ 4 ], a[ 5 ], "D" $ a[ 5 ] } )
        ENDIF
    NEXT

RETURN aOut

/* the subfolders of a tree node (lazy: each may have its own) */
METHOD PROCEDURE treeKids( oNode ) CLASS HTFileDialog

    LOCAL aE := ::readEntries( oNode:userData ), a, aDirs := {}

    IF aE == NIL
        RETURN
    ENDIF
    FOR EACH a IN aE
        IF a[ FE_DIR ]
            AAdd( aDirs, a[ FE_NAME ] )
        ENDIF
    NEXT
    ASort( aDirs,,, {| x, y | Lower( x ) < Lower( y ) } )
    FOR EACH a IN aDirs
        ::oTree:addNode( a, oNode, oNode:userData + a + ::Fsep, .T. )
    NEXT

RETURN

/* reads a folder into the list; cSelect: the name to put the cursor on;
   lTree .F.: the tree moved there itself */
METHOD FUNCTION goTo( cDir, cSelect, lTree ) CLASS HTFileDialog

    LOCAL aE, a, aList := {}

    IF ! HB_ISSTRING( cDir ) .OR. Empty( cDir )
        RETURN .F.
    ENDIF
    cDir := ::normalize( ::dirSep( cDir ) )
    IF ! ::Fbuilt
        ::Fdir := cDir
        RETURN .T.
    ENDIF
    aE := ::readEntries( cDir )
    IF aE == NIL
        ::warn( "Cannot read the folder " + cDir )
        RETURN .F.
    ENDIF
    ::Fdir := cDir
    IF ! ::isRoot( cDir )
        AAdd( aList, { "..", 0, CToD( "" ), "", "D", .T. } )
    ENDIF
    FOR EACH a IN aE
        IF a[ FE_DIR ] .OR. ( ::Fmode != HT_FILE_FOLDER .AND. ::matches( a[ FE_NAME ] ) )
            AAdd( aList, a )
        ENDIF
    NEXT
    ::oList:setEntries( aList, cSelect )
    ::syncPath()
    IF hb_defaultValue( lTree, .T. )
        ::syncTree()
    ENDIF
    ::showInfo()
    ::repaintWidget( ::oPath )
    ::repaintWidget( ::oCrumb )
    ::repaintWidget( ::oTree )
    ::repaintWidget( ::oList )

RETURN .T.

METHOD PROCEDURE goUp() CLASS HTFileDialog

    LOCAL cOld

    IF ::isRoot( ::Fdir )
        RETURN
    ENDIF
    cOld := Left( ::Fdir, Len( ::Fdir ) - 1 )
    cOld := SubStr( cOld, RAt( ::Fsep, cOld ) + 1 )
    ::goTo( ::parentOf( ::Fdir ), cOld )

RETURN

/* the tree shows the current folder: the way down to it is read and opened */
METHOD PROCEDURE syncTree() CLASS HTFileDialog

    LOCAL o, oBest, nBest := 0, c, oKid, cRest

    FOR EACH c IN ::Froots
        IF Len( c ) > nBest .AND. ::same( Left( ::Fdir, Len( c ) ), c )
            nBest := Len( c )
            oBest := ::oTree:findChild( NIL, c, ::FcaseSens )
        ENDIF
    NEXT
    IF oBest == NIL
        RETURN
    ENDIF
    ::Fsync := .T.
    o := oBest
    cRest := SubStr( ::Fdir, nBest + 1 )
    FOR EACH c IN hb_ATokens( cRest, ::Fsep )
        IF Empty( c )
            LOOP
        ENDIF
        IF ! o:isExpanded()
            ::oTree:expand( o )
        ENDIF
        oKid := ::oTree:findChild( o, c, ::FcaseSens )
        IF oKid == NIL
            EXIT
        ENDIF
        o := oKid
    NEXT
    ::oTree:setCurrentNode( o )
    ::Fsync := .F.

RETURN

/* the folder combo box: the current folder, then the recent ones */
METHOD PROCEDURE syncPath() CLASS HTFileDialog

    LOCAL c

    ::Fsync := .T.
    ::oPath:clear()
    ::oPath:addItem( ::Fdir, ::Fdir )
    IF ::isLocal()
        FOR EACH c IN s_aRecent
            IF ! ::same( c, ::Fdir )
                ::oPath:addItem( c, c )
            ENDIF
        NEXT
    ENDIF
    ::oPath:setCurrentIndex( 1 )
    ::oCrumb:setPath( ::Fdir, ::Fsep )
    ::Fsync := .F.

RETURN

METHOD PROCEDURE showInfo() CLASS HTFileDialog

    LOCAL nDirs := 0, nFiles := 0, a, nMarked := Len( ::oList:markedNames() ), c

    FOR EACH a IN ::oList:entries()
        IF a[ FE_DIR ]
            IF ! a[ FE_NAME ] == ".."
                nDirs++
            ENDIF
        ELSE
            nFiles++
        ENDIF
    NEXT
    IF nMarked > 0
        c := hb_ntos( nMarked ) + " marked"
    ELSE
        c := hb_ntos( nDirs ) + IIF( nDirs == 1, " folder", " folders" )
        IF ::Fmode != HT_FILE_FOLDER
            c += ", " + hb_ntos( nFiles ) + IIF( nFiles == 1, " file", " files" )
        ENDIF
        IF ::Fhidden
            c += " (hidden too)"
        ENDIF
    ENDIF
    ::oInfo:setText( ht_cellPadR( c, ::oInfo:width ) )   /* a shorter text covers the old one */
    ::repaintWidget( ::oInfo )

RETURN

METHOD PROCEDURE listChanged( aEntry ) CLASS HTFileDialog
    IF Len( ::oList:markedNames() ) > 0             /* marked files: they are the choice */
        IF ! Empty( ::oName:text )
            ::oName:setText( "" )
            ::repaintWidget( ::oName )
        ENDIF
    ELSEIF HB_ISARRAY( aEntry ) .AND. ! aEntry[ FE_DIR ] .AND. ::Fmode != HT_FILE_FOLDER
        ::oName:setText( aEntry[ FE_NAME ] )
        ::repaintWidget( ::oName )
    ENDIF
    ::showInfo()
RETURN

METHOD PROCEDURE listActivated( aEntry ) CLASS HTFileDialog
    IF ! HB_ISARRAY( aEntry )
        RETURN
    ENDIF
    IF aEntry[ FE_DIR ]
        IF aEntry[ FE_NAME ] == ".."
            ::goUp()
        ELSE
            ::goTo( ::Fdir + aEntry[ FE_NAME ] + ::Fsep )
        ENDIF
        RETURN
    ENDIF
    ::oName:setText( aEntry[ FE_NAME ] )
    ::tryAccept()
RETURN

/*---------------------------------------------------------------- accepting */

/* OK, Enter in the name or on a file: the choice is checked, then the dialog
   closes. .F.: it stays (a folder was opened, a mask applied, an error shown) */
METHOD FUNCTION tryAccept() CLASS HTFileDialog

    LOCAL cText, cPath, aMarked, a, c

    ::prepare()
    ::FlastError := ""
    cText := AllTrim( ::oName:text )
    aMarked := ::oList:markedNames()

    /* marked files are the choice, unless another name was typed */
    IF Len( aMarked ) > 0 .AND. ( Empty( cText ) .OR. hb_AScan( aMarked, cText,,, .T. ) > 0 .OR. ;
       ( ::oList:current() != NIL .AND. ::oList:current()[ FE_NAME ] == cText ) )
        a := {}
        FOR EACH c IN aMarked
            AAdd( a, ::Fdir + c )
        NEXT
        RETURN ::finish( a )
    ENDIF

    IF ::Fmode == HT_FILE_FOLDER
        IF Empty( cText )
            RETURN ::finish( { ::Fdir } )
        ENDIF
        cPath := ::resolve( cText )
        IF ::dirExists( cPath )
            RETURN ::finish( { ::normalize( ::dirSep( cPath ) ) } )
        ENDIF
        ::warn( "Not a folder: " + cPath )
        RETURN .F.
    ENDIF

    IF Empty( cText )
        a := ::oList:current()
        IF HB_ISARRAY( a )
            IF a[ FE_DIR ]
                ::listActivated( a )
                RETURN .F.
            ENDIF
            cText := a[ FE_NAME ]
        ELSE
            RETURN .F.
        ENDIF
    ENDIF

    /* a mask: the list shows those files */
    IF "*" $ cText .OR. "?" $ cText
        a := { cText, cText }
        c := hb_AScan( ::Ffilters, {| x | x[ 2 ] == cText } )
        IF c == 0
            AAdd( ::Ffilters, a )
            c := Len( ::Ffilters )
            IF ::oType != NIL
                ::oType:addItem( cText, a )
            ENDIF
        ENDIF
        ::oName:setText( "" )
        ::repaintWidget( ::oName )
        ::setFilter( c )
        ::repaintWidget( ::oType )
        RETURN .F.
    ENDIF

    cPath := ::resolve( cText )
    IF ::dirExists( cPath )
        ::oName:setText( "" )
        ::repaintWidget( ::oName )
        ::goTo( cPath )
        RETURN .F.
    ENDIF
    IF ! ::dirExists( Left( cPath, RAt( ::Fsep, cPath ) ) )
        ::warn( "The folder does not exist: " + Left( cPath, RAt( ::Fsep, cPath ) ) )
        RETURN .F.
    ENDIF

    IF ::Fmode == HT_FILE_SAVE
        c := ::suffix()
        IF ! Empty( c ) .AND. ! "." $ SubStr( cPath, RAt( ::Fsep, cPath ) + 1 )
            cPath += "." + c
        ENDIF
        IF ::fileExists( cPath ) .AND. ::Foverwrite .AND. ::FwindowId != NIL
            IF HTMessageBox():choose( ::windowTitle(), SubStr( cPath, RAt( ::Fsep, cPath ) + 1 ) + ;
                  " already exists." + Chr( 10 ) + "Replace it?", { "&Replace", "&Cancel" }, HT_MSG_QUESTION ) != 1
                RETURN .F.
            ENDIF
        ENDIF
    ELSEIF ::FmustExist .AND. ! ::fileExists( cPath )
        ::warn( "Not found: " + cPath )
        RETURN .F.
    ENDIF

RETURN ::finish( { cPath } )

METHOD FUNCTION finish( aFiles ) CLASS HTFileDialog
    ::Fresult := aFiles
    ::accept()
RETURN .T.

/* the extension a saved name without one gets: setDefaultSuffix(), else that
   of the filter ("*.prg;*.ch" -> prg) */
METHOD FUNCTION suffix() CLASS HTFileDialog

    LOCAL c

    IF ! Empty( ::Fsuffix )
        RETURN ::Fsuffix
    ENDIF
    IF ::Ffilter >= 1 .AND. ::Ffilter <= Len( ::Ffilters )
        c := AllTrim( hb_ATokens( ::Ffilters[ ::Ffilter ][ 2 ], ";" )[ 1 ] )
        IF Left( c, 2 ) == "*." .AND. ! "*" $ SubStr( c, 3 ) .AND. ! "?" $ c
            RETURN SubStr( c, 3 )
        ENDIF
    ENDIF

RETURN ""

METHOD PROCEDURE warn( cText ) CLASS HTFileDialog
    ::FlastError := cText
    IF ::FwindowId != NIL
        HTToast():show( cText, 2000, HT_CLR_TOAST_WARNING )
    ENDIF
RETURN

METHOD PROCEDURE repaintWidget( o ) CLASS HTFileDialog
    IF o != NIL .AND. ::FwindowId != NIL
        ::repaintChild( o )
    ENDIF
RETURN

/*---------------------------------------------------------------- paths */

/* does a file name fit the masks of the current filter */
METHOD FUNCTION matches( cName ) CLASS HTFileDialog

    LOCAL cMask

    IF ::Ffilter < 1 .OR. ::Ffilter > Len( ::Ffilters )
        RETURN .T.
    ENDIF
    FOR EACH cMask IN hb_ATokens( ::Ffilters[ ::Ffilter ][ 2 ], ";" )
        cMask := AllTrim( cMask )
        IF cMask == "*" .OR. cMask == "*.*"
            RETURN .T.
        ENDIF
        IF IIF( ::FcaseSens, hb_WildMatch( cMask, cName, .T. ), hb_WildMatchI( cMask, cName, .T. ) )
            RETURN .T.
        ENDIF
    NEXT

RETURN .F.

/* a typed name as a full path (relative to the current folder) */
METHOD FUNCTION resolve( cText ) CLASS HTFileDialog

    LOCAL c

    cText := AllTrim( cText )
    IF ::isLocal()
        cText := hb_DirSepToOS( cText )
#ifndef __PLATFORM__WINDOWS
        IF Left( cText, 1 ) == "~" .AND. ( Len( cText ) == 1 .OR. SubStr( cText, 2, 1 ) == "/" )
            c := GetEnv( "HOME" )
            cText := c + SubStr( cText, 2 )
        ENDIF
#endif
    ENDIF
    c := IIF( ::isAbsolute( cText ), cText, ::Fdir + cText )

RETURN ::normalize( c )

/* . and .. taken out of a path */
METHOD FUNCTION normalize( cPath ) CLASS HTFileDialog

    LOCAL cRoot := ::rootOf( cPath ), aOut := {}, c, cOut, lDir

    IF Empty( cRoot )
        RETURN cPath
    ENDIF
    lDir := Right( cPath, 1 ) == ::Fsep
    FOR EACH c IN hb_ATokens( SubStr( cPath, Len( cRoot ) + 1 ), ::Fsep )
        DO CASE
        CASE Empty( c ) .OR. c == "."
        CASE c == ".."
            IF Len( aOut ) > 0
                ASize( aOut, Len( aOut ) - 1 )
            ENDIF
        OTHERWISE
            AAdd( aOut, c )
        ENDCASE
    NEXT
    cOut := cRoot
    FOR EACH c IN aOut
        cOut += c + IIF( c:__enumIsLast() .AND. ! lDir, "", ::Fsep )
    NEXT

RETURN cOut

/* the root a path begins with ("C:\", "\\server\share\", "/", a root of
   setDirBlock()), "" for a relative path */
METHOD FUNCTION rootOf( cPath ) CLASS HTFileDialog

    LOCAL c, cBest := ""
#ifdef __PLATFORM__WINDOWS
    LOCAL a
#endif

    IF ! ::isLocal()
        FOR EACH c IN hb_defaultValue( ::Froots, {} )
            IF Len( c ) > Len( cBest ) .AND. ::same( Left( cPath, Len( c ) ), c )
                cBest := c
            ENDIF
        NEXT
        RETURN cBest
    ENDIF
#ifdef __PLATFORM__WINDOWS
    IF Left( cPath, 2 ) == "\\"
        a := hb_ATokens( SubStr( cPath, 3 ), "\" )
        IF Len( a ) >= 2 .AND. ! Empty( a[ 2 ] )
            RETURN "\\" + a[ 1 ] + "\" + a[ 2 ] + "\"
        ENDIF
        RETURN ""
    ENDIF
    IF SubStr( cPath, 2, 1 ) == ":"
        RETURN Upper( Left( cPath, 1 ) ) + ":\"
    ENDIF
    IF Left( cPath, 1 ) == "\"
        RETURN Left( hb_cwd(), 3 )
    ENDIF
#else
    IF Left( cPath, 1 ) == "/"
        RETURN "/"
    ENDIF
#endif

RETURN ""

METHOD FUNCTION isAbsolute( cPath ) CLASS HTFileDialog
#ifdef __PLATFORM__WINDOWS
    IF ::isLocal() .AND. Left( cPath, 1 ) == "\" .AND. ! Left( cPath, 2 ) == "\\"
        RETURN .T.
    ENDIF
#endif
RETURN ! Empty( ::rootOf( cPath ) )

METHOD FUNCTION isRoot( cDir ) CLASS HTFileDialog
    cDir := ::dirSep( cDir )
RETURN ::same( cDir, ::rootOf( cDir ) )

METHOD FUNCTION parentOf( cDir ) CLASS HTFileDialog

    LOCAL c

    cDir := ::dirSep( cDir )
    IF ::isRoot( cDir )
        RETURN cDir
    ENDIF
    c := Left( cDir, Len( cDir ) - 1 )

RETURN Left( c, RAt( ::Fsep, c ) )

METHOD FUNCTION dirSep( cDir ) CLASS HTFileDialog
RETURN IIF( Right( cDir, 1 ) == ::Fsep .OR. ( ::isLocal() .AND. Right( cDir, 1 ) $ "\/" ), cDir, cDir + ::Fsep )

METHOD FUNCTION same( c1, c2 ) CLASS HTFileDialog
RETURN IIF( ::FcaseSens, c1 == c2, Lower( c1 ) == Lower( c2 ) )

/* a folder exists: local, or an entry of its parent from the dir block */
METHOD FUNCTION dirExists( cPath ) CLASS HTFileDialog

    LOCAL cName, aE

    IF Empty( cPath )
        RETURN .F.
    ENDIF
    IF ::isLocal()
        RETURN hb_DirExists( cPath )
    ENDIF
    IF ::isRoot( cPath )
        RETURN .T.
    ENDIF
    cPath := ::dirSep( cPath )
    cName := Left( cPath, Len( cPath ) - 1 )
    cName := SubStr( cName, RAt( ::Fsep, cName ) + 1 )
    aE := ::readEntries( ::parentOf( cPath ) )

RETURN aE != NIL .AND. AScan( aE, {| a | a[ FE_DIR ] .AND. ::same( a[ FE_NAME ], cName ) } ) > 0

METHOD FUNCTION fileExists( cPath ) CLASS HTFileDialog

    LOCAL cName, aE

    IF ::isLocal()
        RETURN hb_FileExists( cPath )
    ENDIF
    cName := SubStr( cPath, RAt( ::Fsep, cPath ) + 1 )
    aE := ::readEntries( Left( cPath, RAt( ::Fsep, cPath ) ) )

RETURN aE != NIL .AND. AScan( aE, {| a | ! a[ FE_DIR ] .AND. ::same( a[ FE_NAME ], cName ) } ) > 0

/*---------------------------------------------------------------- functions */

/* xFilters as { { cLabel, cMasks }, ... }, "All files" at the end */
FUNCTION ht_fdFilters( xFilters )

    LOCAL aOut := {}, x, c, n, lAll := .F.

    IF HB_ISSTRING( xFilters ) .AND. ! Empty( xFilters )
        xFilters := { xFilters }
    ENDIF
    IF HB_ISARRAY( xFilters )
        FOR EACH x IN xFilters
            IF HB_ISARRAY( x ) .AND. Len( x ) >= 2
                AAdd( aOut, { x[ 1 ], StrTran( x[ 2 ], " ", "" ) } )
            ELSEIF HB_ISSTRING( x ) .AND. ! Empty( x )
                IF ( n := At( "(", x ) ) > 0 .AND. Right( RTrim( x ), 1 ) == ")"
                    c := RTrim( x )
                    AAdd( aOut, { RTrim( Left( x, n - 1 ) ), StrTran( SubStr( c, n + 1, Len( c ) - n - 1 ), " ", "" ) } )
                ELSE
                    AAdd( aOut, { x, StrTran( x, " ", "" ) } )
                ENDIF
            ENDIF
        NEXT
    ENDIF
    FOR EACH x IN aOut
        FOR EACH c IN hb_ATokens( x[ 2 ], ";" )
            IF c == "*" .OR. c == "*.*"
                lAll := .T.
            ENDIF
        NEXT
    NEXT
    IF ! lAll
        AAdd( aOut, { "All files", "*" } )
    ENDIF

RETURN aOut

/* the text of a filter in the Type combo box */
FUNCTION ht_fdFilterLabel( a )
RETURN IIF( a[ 1 ] == a[ 2 ], a[ 1 ], a[ 1 ] + " (" + a[ 2 ] + ")" )

/* the recent folders (the Folder combo box); a program may keep them */
FUNCTION ht_fileDialogRecent()
RETURN AClone( s_aRecent )

PROCEDURE ht_fileDialogSetRecent( aDirs )
    IF HB_ISARRAY( aDirs )
        s_aRecent := {}
        AEval( aDirs, {| c | IIF( HB_ISSTRING( c ) .AND. ! Empty( c ), AAdd( s_aRecent, c ), NIL ) } )
        ASize( s_aRecent, Min( Len( s_aRecent ), _FD_RECENT_MAX ) )
    ENDIF
RETURN

PROCEDURE ht_fileDialogAddRecent( cDir )

    LOCAL n

    IF ! HB_ISSTRING( cDir ) .OR. Empty( cDir )
        RETURN
    ENDIF
#ifdef __PLATFORM__WINDOWS
    n := AScan( s_aRecent, {| c | Lower( c ) == Lower( cDir ) } )
#else
    n := AScan( s_aRecent, {| c | c == cDir } )
#endif
    IF n > 0
        hb_ADel( s_aRecent, n, .T. )
    ENDIF
    hb_AIns( s_aRecent, 1, cDir, .T. )
    ASize( s_aRecent, Min( Len( s_aRecent ), _FD_RECENT_MAX ) )

RETURN

/* the start of a dialog: a folder, a file in a folder, or a name */
STATIC PROCEDURE ht_fdStart( dlg, cStart )
    IF HB_ISSTRING( cStart ) .AND. ! Empty( cStart )
        IF hb_DirExists( cStart ) .OR. Right( cStart, 1 ) $ "\/"
            dlg:setDirectory( cStart )
        ELSE
            dlg:setFileName( cStart )
        ENDIF
    ENDIF
RETURN

FUNCTION ht_getOpenFileName( cTitle, cStart, xFilters )

    LOCAL dlg := HTFileDialog():new( hb_defaultValue( cTitle, "Open" ), HT_FILE_OPEN )

    dlg:setFilters( xFilters )
    ht_fdStart( dlg, cStart )

RETURN IIF( dlg:exec() == HT_DIALOG_ACCEPTED, dlg:selectedFile(), "" )

FUNCTION ht_getOpenFileNames( cTitle, cStart, xFilters )

    LOCAL dlg := HTFileDialog():new( hb_defaultValue( cTitle, "Open" ), HT_FILE_OPEN )

    dlg:setFilters( xFilters )
    dlg:setMultiSelect( .T. )
    ht_fdStart( dlg, cStart )

RETURN IIF( dlg:exec() == HT_DIALOG_ACCEPTED, dlg:selectedFiles(), {} )

FUNCTION ht_getSaveFileName( cTitle, cStart, xFilters )

    LOCAL dlg := HTFileDialog():new( hb_defaultValue( cTitle, "Save as" ), HT_FILE_SAVE )

    dlg:setFilters( xFilters )
    ht_fdStart( dlg, cStart )

RETURN IIF( dlg:exec() == HT_DIALOG_ACCEPTED, dlg:selectedFile(), "" )

FUNCTION ht_getExistingDirectory( cTitle, cStart )

    LOCAL dlg := HTFileDialog():new( hb_defaultValue( cTitle, "Choose a folder" ), HT_FILE_FOLDER )

    IF HB_ISSTRING( cStart ) .AND. ! Empty( cStart )
        dlg:setDirectory( cStart )
    ENDIF

RETURN IIF( dlg:exec() == HT_DIALOG_ACCEPTED, dlg:selectedFile(), "" )

/* a size in at most 9 cells: 123456789, 12.3M, 4.5G */
FUNCTION ht_fileSizeText( n )
    DO CASE
    CASE ! HB_ISNUMERIC( n )
        RETURN ""
    CASE n < 1000000000
        RETURN hb_ntos( n )
    CASE n < 1024 * 1024 * 1024 * 1000
        RETURN hb_ntos( Round( n / ( 1024 * 1024 * 1024 ), 1 ) ) + "G"
    ENDCASE
RETURN hb_ntos( Round( n / ( 1024 * 1024 * 1024 * 1024 ), 1 ) ) + "T"

/*================================================================ HTFileList */

/** @class HTFileList
 * The files of a folder in columns: Name, Size, Date (as many as fit), a
 * title row on the top. Entries as Directory() gives them + a 6th item, .T.
 * for a folder; folders first, ".." the very first.
 *   setEntries( aEntries, cSelect )  current()  markedNames()  sortBy( n, lDesc )
 *   onChanged {| aEntry |}  onActivated {| aEntry |}  onParent {|| }
 * @extends HTWidget
 */
CLASS HTFileList FROM HTWidget

PROTECTED:

    DATA Fentries   INIT {}
    DATA Fcur       INIT 0
    DATA Ftop       INIT 1
    DATA Fmarked    INIT {}
    DATA Fmulti     INIT .F.
    DATA Fsort      INIT HT_FSORT_NAME
    DATA Fdesc      INIT .F.
    DATA Fsearch    INIT ""
    DATA FsearchAt  INIT 0
    DATA FcaseSens  INIT .T.
    DATA Fsep       INIT "/"

    METHOD sortEntries()
    METHOD columns()
    METHOD pageRows()           INLINE Max( 1, ::Fheight - 1 )
    METHOD placeCurrent()
    METHOD fire()
    METHOD repaintSelf()
    METHOD search( cChar )

PUBLIC:

    METHOD new( parent )
    METHOD paintEvent( event )
    METHOD keyEvent( keyEvent )
    METHOD mouseEvent( eventMouse )
    METHOD handleKey( nKey )

    METHOD setEntries( aEntries, cSelect )
    METHOD entries()            INLINE ::Fentries
    METHOD count()              INLINE Len( ::Fentries )
    METHOD current()            INLINE IIF( ::Fcur >= 1 .AND. ::Fcur <= Len( ::Fentries ), ::Fentries[ ::Fcur ], NIL )
    METHOD currentIndex()       INLINE ::Fcur
    METHOD setCurrentIndex( n )
    METHOD setCurrentName( cName )
    METHOD indexOf( cName )
    METHOD sortBy( nSort, lDesc )
    METHOD sortOrder()          INLINE ::Fsort
    METHOD isDescending()       INLINE ::Fdesc
    METHOD setMultiSelect( l )  INLINE ::Fmulti := l
    METHOD isMultiSelect()      INLINE ::Fmulti
    METHOD setCaseSensitive( l ) INLINE ::FcaseSens := l
    METHOD setSeparator( c )    INLINE ::Fsep := c
    METHOD toggleMark( n )
    METHOD isMarked( n )
    METHOD markedNames()
    METHOD clearMarks()         INLINE ::Fmarked := {}
    METHOD invertMarks()
    METHOD rowText( n )
    METHOD headerText()

    PROPERTY onChanged READWRITE
    PROPERTY onActivated READWRITE
    PROPERTY onParent READWRITE

ENDCLASS

METHOD new( parent ) CLASS HTFileList
    ::super:new( parent )
    ::setFocusPolicy( HT_FOCUS_STRONG )
    ::FisVisible := .T.
    ::Fwidth := 40
    ::Fheight := 10
RETURN self

/* new entries; the cursor on cSelect (a name) or the first one */
METHOD PROCEDURE setEntries( aEntries, cSelect ) CLASS HTFileList
    ::Fentries := IIF( HB_ISARRAY( aEntries ), aEntries, {} )
    ::Fmarked := {}
    ::Fsearch := ""
    ::sortEntries()
    ::Fcur := IIF( Len( ::Fentries ) > 0, 1, 0 )
    ::Ftop := 1
    IF HB_ISSTRING( cSelect ) .AND. ! Empty( cSelect )
        ::setCurrentName( cSelect )
    ENDIF
    ::placeCurrent()
RETURN

METHOD PROCEDURE setCurrentIndex( n ) CLASS HTFileList
    IF n >= 1 .AND. n <= Len( ::Fentries )
        ::Fcur := n
        ::placeCurrent()
    ENDIF
RETURN

METHOD FUNCTION indexOf( cName ) CLASS HTFileList
    IF ::FcaseSens
        RETURN AScan( ::Fentries, {| a | a[ FE_NAME ] == cName } )
    ENDIF
RETURN AScan( ::Fentries, {| a | Lower( a[ FE_NAME ] ) == Lower( cName ) } )

METHOD FUNCTION setCurrentName( cName ) CLASS HTFileList

    LOCAL n := ::indexOf( cName )

    IF n > 0
        ::setCurrentIndex( n )
    ENDIF

RETURN n > 0

/* folders first (.. the very first), then by name / extension / date / size */
METHOD PROCEDURE sortEntries() CLASS HTFileList

    LOCAL nSort := ::Fsort, lDesc := ::Fdesc, cCur := IIF( ::current() == NIL, NIL, ::current()[ FE_NAME ] )

    ASort( ::Fentries,,, {| a, b | ht_fdLess( a, b, nSort, lDesc ) } )
    IF cCur != NIL
        ::Fcur := Max( 1, ::indexOf( cCur ) )
    ENDIF

RETURN

METHOD PROCEDURE sortBy( nSort, lDesc ) CLASS HTFileList
    IF lDesc == NIL
        lDesc := IIF( nSort == ::Fsort, ! ::Fdesc, .F. )
    ENDIF
    ::Fsort := nSort
    ::Fdesc := lDesc
    ::sortEntries()
    ::placeCurrent()
    ::repaintSelf()
RETURN

METHOD PROCEDURE toggleMark( n ) CLASS HTFileList

    LOCAL i

    IF ! ::Fmulti .OR. n < 1 .OR. n > Len( ::Fentries ) .OR. ::Fentries[ n ][ FE_DIR ]
        RETURN
    ENDIF
    i := hb_AScan( ::Fmarked, ::Fentries[ n ][ FE_NAME ],,, .T. )
    IF i > 0
        hb_ADel( ::Fmarked, i, .T. )
    ELSE
        AAdd( ::Fmarked, ::Fentries[ n ][ FE_NAME ] )
    ENDIF

RETURN

METHOD FUNCTION isMarked( n ) CLASS HTFileList
RETURN n >= 1 .AND. n <= Len( ::Fentries ) .AND. hb_AScan( ::Fmarked, ::Fentries[ n ][ FE_NAME ],,, .T. ) > 0

/* the marked names in the order of the list */
METHOD FUNCTION markedNames() CLASS HTFileList

    LOCAL a := {}, e

    FOR EACH e IN ::Fentries
        IF hb_AScan( ::Fmarked, e[ FE_NAME ],,, .T. ) > 0
            AAdd( a, e[ FE_NAME ] )
        ENDIF
    NEXT

RETURN a

METHOD PROCEDURE invertMarks() CLASS HTFileList

    LOCAL n

    IF ! ::Fmulti
        RETURN
    ENDIF
    FOR n := 1 TO Len( ::Fentries )
        ::toggleMark( n )
    NEXT

RETURN

/* the widths of the columns: { name, size, date } (0 = not shown) */
METHOD FUNCTION columns() CLASS HTFileList

    LOCAL nW := ::Fwidth - 1

    IF nW >= 46
        RETURN { nW - 10 - 17, 10, 17 }
    ELSEIF nW >= 26
        RETURN { nW - 10, 10, 0 }
    ENDIF

RETURN { nW, 0, 0 }

METHOD FUNCTION rowText( n ) CLASS HTFileList

    LOCAL a, aC := ::columns(), c, e

    IF n < 1 .OR. n > Len( ::Fentries )
        RETURN ""
    ENDIF
    e := ::Fentries[ n ]
    c := IIF( ::isMarked( n ), ht_glyph( 0x221A, "*" ), " " )
    a := e[ FE_NAME ] + IIF( e[ FE_DIR ] .AND. ! e[ FE_NAME ] == "..", ::Fsep, "" )
    c += ht_cellPadR( ht_cellLeft( a, aC[ 1 ] ), aC[ 1 ] )
    IF aC[ 2 ] > 0
        DO CASE
        CASE e[ FE_NAME ] == ".."
            a := "<UP>"
        CASE e[ FE_DIR ]
            a := "<DIR>"
        OTHERWISE
            a := ht_fileSizeText( e[ FE_SIZE ] )
        ENDCASE
        c += PadL( a, aC[ 2 ] - 1 ) + " "
    ENDIF
    IF aC[ 3 ] > 0
        c += IIF( Empty( e[ FE_DATE ] ), Space( 17 ), " " + PadR( DToC( e[ FE_DATE ] ), 10 ) + " " + PadR( Left( e[ FE_TIME ], 5 ), 5 ) )
    ENDIF

RETURN c

METHOD FUNCTION headerText() CLASS HTFileList

    LOCAL aC := ::columns(), c, cUp := IIF( ::Fdesc, ht_glyph( 0x2193, "v" ), ht_glyph( 0x2191, "^" ) )

    c := " " + ht_cellPadR( "Name" + IIF( ::Fsort == HT_FSORT_NAME, cUp, ;
                                IIF( ::Fsort == HT_FSORT_EXT, " (ext)" + cUp, "" ) ), aC[ 1 ] )
    IF aC[ 2 ] > 0
        c += ht_cellPadL( "Size" + IIF( ::Fsort == HT_FSORT_SIZE, cUp, "" ), aC[ 2 ] - 1 ) + " "
    ENDIF
    IF aC[ 3 ] > 0
        c += " " + ht_cellPadR( "Date" + IIF( ::Fsort == HT_FSORT_DATE, cUp, "" ), 16 )
    ENDIF

RETURN c

METHOD PROCEDURE paintEvent( event ) CLASS HTFileList

    LOCAL nRows := MaxRow(), nW := MaxCol() + 1, i, n, lFoc := ::hasFocus(), cClr
    LOCAL cNrm := HTTheme():getColor( HT_CLR_LIST_NORMAL )
    LOCAL cSel := HTTheme():getColor( IIF( lFoc, HT_CLR_LIST_SELECTED, HT_CLR_LIST_SEL_UNFOC ) )
    LOCAL cMark := HTTheme():getColor( HT_CLR_MENU_HOTKEY )

    HB_SYMBOL_UNUSED( event )
    ::placeCurrent()
    DispOutAt( 0, 0, ht_cellPadR( ::headerText(), nW ), HTTheme():getColor( HT_CLR_TAB_BAR ) )
    FOR i := 1 TO nRows
        n := ::Ftop + i - 1
        IF n <= Len( ::Fentries )
            cClr := IIF( n == ::Fcur, cSel, IIF( ::isMarked( n ), ht_fdMarkColor( cMark, cNrm ), cNrm ) )
            DispOutAt( i, 0, ht_cellPadR( ::rowText( n ), nW ), cClr )
        ELSE
            DispOutAt( i, 0, Space( nW ), cNrm )
        ENDIF
    NEXT

RETURN

METHOD PROCEDURE placeCurrent() CLASS HTFileList

    LOCAL nPage := ::pageRows()

    IF ::Fcur > 0
        IF ::Fcur < ::Ftop
            ::Ftop := ::Fcur
        ELSEIF ::Fcur >= ::Ftop + nPage
            ::Ftop := ::Fcur - nPage + 1
        ENDIF
    ENDIF
    ::Ftop := Max( 1, Min( ::Ftop, Len( ::Fentries ) - nPage + 1 ) )

RETURN

METHOD PROCEDURE keyEvent( keyEvent ) CLASS HTFileList
    IF ::handleKey( keyEvent:key )
        keyEvent:accept()
        ::repaintSelf()
    ENDIF
RETURN

/* .T. when the key was used */
METHOD FUNCTION handleKey( nKey ) CLASS HTFileList

    LOCAL nOld := ::Fcur, nLen := Len( ::Fentries ), cText

    SWITCH nKey
    CASE K_UP       ; ::Fcur := Max( Min( 1, nLen ), ::Fcur - 1 ) ; EXIT
    CASE K_DOWN     ; ::Fcur := Min( nLen, ::Fcur + 1 ) ; EXIT
    CASE K_PGUP     ; ::Fcur := Max( Min( 1, nLen ), ::Fcur - ::pageRows() ) ; EXIT
    CASE K_PGDN     ; ::Fcur := Min( nLen, ::Fcur + ::pageRows() ) ; EXIT
    CASE K_HOME     ; ::Fcur := Min( 1, nLen ) ; EXIT
    CASE K_END      ; ::Fcur := nLen ; EXIT
    CASE K_ENTER
        ::Fsearch := ""
        IF ::FonActivated != NIL .AND. ::current() != NIL
            Eval( ::FonActivated, ::current() )
        ENDIF
        RETURN .T.
    CASE K_BS
        IF ! Empty( ::Fsearch ) .AND. hb_MilliSeconds() - ::FsearchAt < 1500
            ::Fsearch := Left( ::Fsearch, Len( ::Fsearch ) - 1 )
            RETURN .T.
        ENDIF
        IF ::FonParent != NIL
            Eval( ::FonParent )
        ENDIF
        RETURN .T.
    CASE K_CTRL_F3  ; ::sortBy( HT_FSORT_NAME ) ; RETURN .T.
    CASE K_CTRL_F4  ; ::sortBy( HT_FSORT_EXT ) ; RETURN .T.
    CASE K_CTRL_F5  ; ::sortBy( HT_FSORT_DATE ) ; RETURN .T.
    CASE K_CTRL_F6  ; ::sortBy( HT_FSORT_SIZE ) ; RETURN .T.
    OTHERWISE
        cText := ht_keyText( nKey )
        IF ::Fmulti .AND. ( nKey == K_SPACE .OR. nKey == K_INS )
            ::toggleMark( ::Fcur )
            ::Fcur := Min( nLen, ::Fcur + 1 )
            ::fire()
            RETURN .T.
        ENDIF
        IF ::Fmulti .AND. cText == "*"
            ::invertMarks()
            ::fire()
            RETURN .T.
        ENDIF
        IF Len( cText ) > 0 .AND. ! cText == " "
            ::search( cText )
        ELSE
            RETURN .F.
        ENDIF
    ENDSWITCH
    IF ::Fcur != nOld
        ::placeCurrent()
        ::fire()
    ENDIF

RETURN .T.

/* typing finds a name: the letters typed within a second, else from the next one */
METHOD PROCEDURE search( cChar ) CLASS HTFileList

    LOCAL n, nLen := Len( ::Fentries ), cFind, i

    IF hb_MilliSeconds() - ::FsearchAt > 1000
        ::Fsearch := ""
    ENDIF
    ::FsearchAt := hb_MilliSeconds()
    ::Fsearch += cChar
    cFind := Lower( ::Fsearch )
    FOR i := 0 TO nLen - 1
        /* the same letter again: the next name with it */
        n := IIF( Len( ::Fsearch ) == 1, ( ::Fcur + i ) % nLen + 1, ( ::Fcur - 1 + i ) % nLen + 1 )
        IF ! ::Fentries[ n ][ FE_NAME ] == ".." .AND. Lower( Left( ::Fentries[ n ][ FE_NAME ], Len( cFind ) ) ) == cFind
            ::Fcur := n
            RETURN
        ENDIF
    NEXT

RETURN

METHOD PROCEDURE mouseEvent( eventMouse ) CLASS HTFileList

    LOCAL nRow := eventMouse:mouseRow, nCol := eventMouse:mouseCol, n, aC, nOld := ::Fcur

    SWITCH eventMouse:nKey
    CASE K_LBUTTONDOWN
        IF nRow == 0                        /* a column title: sort by it */
            aC := ::columns()
            DO CASE
            CASE nCol <= aC[ 1 ]
                ::sortBy( HT_FSORT_NAME )
            CASE aC[ 2 ] > 0 .AND. nCol <= aC[ 1 ] + aC[ 2 ]
                ::sortBy( HT_FSORT_SIZE )
            CASE aC[ 3 ] > 0
                ::sortBy( HT_FSORT_DATE )
            ENDCASE
            RETURN
        ENDIF
        n := ::Ftop + nRow - 1
        IF n >= 1 .AND. n <= Len( ::Fentries )
            ::Fcur := n
        ENDIF
        EXIT
    CASE K_LDBLCLK
        IF nRow > 0 .AND. ::Ftop + nRow - 1 == ::Fcur .AND. ::FonActivated != NIL .AND. ::current() != NIL
            Eval( ::FonActivated, ::current() )
        ENDIF
        RETURN
    CASE K_RBUTTONDOWN
        n := ::Ftop + nRow - 1
        IF nRow > 0 .AND. n >= 1 .AND. n <= Len( ::Fentries )
            ::Fcur := n
            ::toggleMark( n )
            ::fire()
            ::repaintSelf()
        ENDIF
        RETURN
    CASE K_MWFORWARD
        ::Fcur := Max( Min( 1, Len( ::Fentries ) ), ::Fcur - 1 )
        EXIT
    CASE K_MWBACKWARD
        ::Fcur := Min( Len( ::Fentries ), ::Fcur + 1 )
        EXIT
    OTHERWISE
        RETURN
    ENDSWITCH
    IF ::Fcur != nOld
        ::placeCurrent()
        ::fire()
    ENDIF
    ::repaintSelf()

RETURN

METHOD PROCEDURE fire() CLASS HTFileList
    IF ::FonChanged != NIL
        Eval( ::FonChanged, ::current() )
    ENDIF
RETURN

METHOD PROCEDURE repaintSelf() CLASS HTFileList

    LOCAL parent := ::parent()

    IF parent != NIL .AND. parent:isDerivedFrom( "HTWidget" )
        parent:repaintChild( self )
    ENDIF

RETURN

/* a < b in the list: folders first (.. first of all), then by the order */
FUNCTION ht_fdLess( a, b, nSort, lDesc )

    LOCAL x, y

    IF a[ FE_NAME ] == ".."
        RETURN ! b[ FE_NAME ] == ".."
    ELSEIF b[ FE_NAME ] == ".."
        RETURN .F.
    ENDIF
    IF a[ FE_DIR ] != b[ FE_DIR ]
        RETURN a[ FE_DIR ]
    ENDIF
    DO CASE
    CASE nSort == HT_FSORT_EXT .AND. ! a[ FE_DIR ]
        x := Lower( hb_FNameExt( a[ FE_NAME ] ) ) + Chr( 1 ) + Lower( a[ FE_NAME ] )
        y := Lower( hb_FNameExt( b[ FE_NAME ] ) ) + Chr( 1 ) + Lower( b[ FE_NAME ] )
    CASE nSort == HT_FSORT_DATE
        x := DToS( a[ FE_DATE ] ) + a[ FE_TIME ] + Lower( a[ FE_NAME ] )
        y := DToS( b[ FE_DATE ] ) + b[ FE_TIME ] + Lower( b[ FE_NAME ] )
    CASE nSort == HT_FSORT_SIZE .AND. ! a[ FE_DIR ]
        x := Str( a[ FE_SIZE ], 20 ) + Lower( a[ FE_NAME ] )
        y := Str( b[ FE_SIZE ], 20 ) + Lower( b[ FE_NAME ] )
    OTHERWISE
        x := Lower( a[ FE_NAME ] )
        y := Lower( b[ FE_NAME ] )
    ENDCASE
    IF x == y
        RETURN .F.
    ENDIF

RETURN IIF( lDesc, x > y, x < y )

/* a marked row: the hot key color on the list background */
STATIC FUNCTION ht_fdMarkColor( cMark, cNrm )

    LOCAL cFg := hb_ATokens( hb_ATokens( cMark, "," )[ 1 ], "/" )[ 1 ]
    LOCAL aN := hb_ATokens( hb_ATokens( cNrm, "," )[ 1 ], "/" )

RETURN cFg + "/" + IIF( Len( aN ) > 1, aN[ 2 ], "N" )

/*================================================================ HTFileNameEdit */

/* the name line: Enter runs bEnter (not the next field), Down goes to the list */
CLASS HTFileNameEdit FROM HTLineEdit
    DATA bEnter
    DATA bDown
    METHOD enterMovesFocus() INLINE .F.
    METHOD keyEvent( keyEvent )
ENDCLASS

METHOD PROCEDURE keyEvent( keyEvent ) CLASS HTFileNameEdit
    IF keyEvent:key == K_ENTER .AND. ::bEnter != NIL
        keyEvent:accept()
        Eval( ::bEnter )
        RETURN
    ENDIF
    IF keyEvent:key == K_DOWN .AND. ::bDown != NIL
        keyEvent:accept()
        Eval( ::bDown )
        RETURN
    ENDIF
    ::super:keyEvent( keyEvent )
RETURN
