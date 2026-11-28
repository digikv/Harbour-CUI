/*
 * ht_process.c - a command whose output is read while it runs
 *
 *   HT_PROCSTART( cCmd, [cDir] ) -> nHandle, 0 = not started
 *       through the shell (Windows: cmd /c, else /bin/sh -c); stdout and
 *       stderr come together through one pipe, stdin is empty.
 *       Windows: CREATE_NO_WINDOW (a window program opened a black console
 *       window for every command), the command line is UTF-8; the process
 *       is in a job object, so HT_PROCKILL ends what it started too.
 *   HT_PROCREAD( nHandle ) -> cData   what was written since, "" = nothing
 *       (never waits)
 *   HT_PROCEXIT( nHandle ) -> nExit   -1 = still running
 *   HT_PROCKILL( nHandle )            ends it (and its children)
 *   HT_PROCCLOSE( nHandle )           frees the handle (kills a running one)
 *   HT_OEMTOUTF8( c ) -> c            Windows: the OEM codepage (console
 *       programs) to UTF-8; elsewhere c as it is
 */

#include "hbapi.h"

#if defined( HB_OS_WIN )
#include <windows.h>
#else
#include <unistd.h>
#include <fcntl.h>
#include <signal.h>
#include <errno.h>
#include <sys/types.h>
#include <sys/wait.h>
#endif

#define HT_PROC_MAX  32

typedef struct
{
   int   used;
   int   exited;
   long  exitCode;
#if defined( HB_OS_WIN )
   HANDLE hProcess;
   HANDLE hRead;
   HANDLE hJob;
#else
   pid_t pid;
   int   fdRead;
#endif
} HT_PROC;

static HT_PROC s_procs[ HT_PROC_MAX ];

static HT_PROC * ht_procGet( int iParam )
{
   int n = hb_parni( iParam );

   if( n >= 1 && n <= HT_PROC_MAX && s_procs[ n - 1 ].used )
      return &s_procs[ n - 1 ];
   return NULL;
}

static int ht_procSlot( void )
{
   int i;

   for( i = 0; i < HT_PROC_MAX; i++ )
   {
      if( ! s_procs[ i ].used )
         return i;
   }
   return -1;
}

#if defined( HB_OS_WIN )

static LPWSTR ht_utf8ToWide( const char * s )
{
   int n = MultiByteToWideChar( CP_UTF8, 0, s, -1, NULL, 0 );
   LPWSTR w = ( LPWSTR ) hb_xgrab( ( n + 1 ) * sizeof( WCHAR ) );

   MultiByteToWideChar( CP_UTF8, 0, s, -1, w, n );
   w[ n ] = 0;
   return w;
}

HB_FUNC( HT_PROCSTART )
{
   const char * szCmd = hb_parc( 1 );
   const char * szDir = hb_parc( 2 );
   int iSlot = ht_procSlot();
   HANDLE hRead = NULL, hWrite = NULL, hNul;
   SECURITY_ATTRIBUTES sa;
   int iRet = 0;

   if( ! szCmd || iSlot < 0 )
   {
      hb_retni( 0 );
      return;
   }
   sa.nLength = sizeof( sa );
   sa.bInheritHandle = TRUE;
   sa.lpSecurityDescriptor = NULL;
   hNul = CreateFileW( L"NUL", GENERIC_READ, FILE_SHARE_READ | FILE_SHARE_WRITE, &sa, OPEN_EXISTING, 0, NULL );

   if( CreatePipe( &hRead, &hWrite, &sa, 0 ) )
   {
      char * szFull = ( char * ) hb_xgrab( strlen( szCmd ) + 16 );
      LPWSTR wCmd, wDir = NULL;
      STARTUPINFOW si;
      PROCESS_INFORMATION pi;
      HANDLE hJob = CreateJobObjectW( NULL, NULL );

      if( hJob )
      {
         JOBOBJECT_EXTENDED_LIMIT_INFORMATION li;

         memset( &li, 0, sizeof( li ) );
         li.BasicLimitInformation.LimitFlags = JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE;
         SetInformationJobObject( hJob, JobObjectExtendedLimitInformation, &li, sizeof( li ) );
      }
      strcpy( szFull, "cmd /c " );
      strcat( szFull, szCmd );
      wCmd = ht_utf8ToWide( szFull );
      if( szDir && *szDir )
         wDir = ht_utf8ToWide( szDir );
      SetHandleInformation( hRead, HANDLE_FLAG_INHERIT, 0 );
      memset( &si, 0, sizeof( si ) );
      memset( &pi, 0, sizeof( pi ) );
      si.cb = sizeof( si );
      si.dwFlags = STARTF_USESTDHANDLES;
      si.hStdInput = hNul;
      si.hStdOutput = hWrite;
      si.hStdError = hWrite;

      if( CreateProcessW( NULL, wCmd, NULL, NULL, TRUE, CREATE_NO_WINDOW | CREATE_SUSPENDED, NULL, wDir, &si, &pi ) )
      {
         HT_PROC * p = &s_procs[ iSlot ];

         if( hJob )
            AssignProcessToJobObject( hJob, pi.hProcess );
         ResumeThread( pi.hThread );
         CloseHandle( pi.hThread );
         memset( p, 0, sizeof( *p ) );
         p->used = 1;
         p->hProcess = pi.hProcess;
         p->hRead = hRead;
         p->hJob = hJob;
         hRead = NULL;
         hJob = NULL;
         iRet = iSlot + 1;
      }
      if( hJob )
         CloseHandle( hJob );
      hb_xfree( wCmd );
      if( wDir )
         hb_xfree( wDir );
      hb_xfree( szFull );
      CloseHandle( hWrite );       /* the pipe ends when the command (and its children) end */
      if( hRead )
         CloseHandle( hRead );
   }
   if( hNul != INVALID_HANDLE_VALUE )
      CloseHandle( hNul );
   hb_retni( iRet );
}

HB_FUNC( HT_PROCREAD )
{
   HT_PROC * p = ht_procGet( 1 );
   char * pBuf = NULL;
   HB_SIZE nLen = 0;

   if( p && p->hRead )
   {
      for( ;; )
      {
         DWORD dwAvail = 0, dwRead = 0;

         if( ! PeekNamedPipe( p->hRead, NULL, 0, NULL, &dwAvail, NULL ) || dwAvail == 0 )
            break;
         if( dwAvail > 65536 )
            dwAvail = 65536;
         pBuf = ( char * ) ( pBuf ? hb_xrealloc( pBuf, nLen + dwAvail + 1 ) : hb_xgrab( dwAvail + 1 ) );
         if( ! ReadFile( p->hRead, pBuf + nLen, dwAvail, &dwRead, NULL ) || dwRead == 0 )
            break;
         nLen += dwRead;
         if( nLen > 1048576 )
            break;
      }
   }
   if( pBuf )
      hb_retclen_buffer( pBuf, nLen );
   else
      hb_retc_null();
}

HB_FUNC( HT_PROCEXIT )
{
   HT_PROC * p = ht_procGet( 1 );

   if( ! p )
   {
      hb_retnl( -1 );
      return;
   }
   if( ! p->exited && WaitForSingleObject( p->hProcess, 0 ) == WAIT_OBJECT_0 )
   {
      DWORD dw = 0;

      GetExitCodeProcess( p->hProcess, &dw );
      p->exitCode = ( long ) dw;
      p->exited = 1;
   }
   hb_retnl( p->exited ? p->exitCode : -1 );
}

static void ht_procKill( HT_PROC * p )
{
   if( ! p->exited )
   {
      if( p->hJob )
         TerminateJobObject( p->hJob, 1 );
      else
         TerminateProcess( p->hProcess, 1 );
   }
}

static void ht_procFree( HT_PROC * p )
{
   ht_procKill( p );
   if( p->hRead )
      CloseHandle( p->hRead );
   if( p->hProcess )
      CloseHandle( p->hProcess );
   if( p->hJob )
      CloseHandle( p->hJob );
   memset( p, 0, sizeof( *p ) );
}

HB_FUNC( HT_OEMTOUTF8 )
{
   const char * s = hb_parc( 1 );
   int nLen = ( int ) hb_parclen( 1 );

   if( s && nLen > 0 )
   {
      int nW = MultiByteToWideChar( CP_OEMCP, 0, s, nLen, NULL, 0 );
      LPWSTR w = ( LPWSTR ) hb_xgrab( ( nW + 1 ) * sizeof( WCHAR ) );
      int nU;
      char * u;

      MultiByteToWideChar( CP_OEMCP, 0, s, nLen, w, nW );
      nU = WideCharToMultiByte( CP_UTF8, 0, w, nW, NULL, 0, NULL, NULL );
      u = ( char * ) hb_xgrab( nU + 1 );
      WideCharToMultiByte( CP_UTF8, 0, w, nW, u, nU, NULL, NULL );
      hb_xfree( w );
      hb_retclen_buffer( u, nU );
   }
   else
      hb_retc_null();
}

#else

HB_FUNC( HT_PROCSTART )
{
   const char * szCmd = hb_parc( 1 );
   const char * szDir = hb_parc( 2 );
   int iSlot = ht_procSlot();
   int fd[ 2 ];
   pid_t pid;

   if( ! szCmd || iSlot < 0 || pipe( fd ) != 0 )
   {
      hb_retni( 0 );
      return;
   }
   pid = fork();
   if( pid == 0 )
   {
      int nul = open( "/dev/null", O_RDONLY );

      setpgid( 0, 0 );                 /* a group of its own: kill ends the children too */
      if( nul >= 0 )
      {
         dup2( nul, 0 );
         close( nul );
      }
      dup2( fd[ 1 ], 1 );
      dup2( fd[ 1 ], 2 );
      close( fd[ 0 ] );
      close( fd[ 1 ] );
      if( szDir && *szDir && chdir( szDir ) != 0 )
         _exit( 127 );
      execl( "/bin/sh", "sh", "-c", szCmd, ( char * ) NULL );
      _exit( 127 );
   }
   close( fd[ 1 ] );
   if( pid < 0 )
   {
      close( fd[ 0 ] );
      hb_retni( 0 );
      return;
   }
   fcntl( fd[ 0 ], F_SETFL, fcntl( fd[ 0 ], F_GETFL ) | O_NONBLOCK );
   memset( &s_procs[ iSlot ], 0, sizeof( HT_PROC ) );
   s_procs[ iSlot ].used = 1;
   s_procs[ iSlot ].pid = pid;
   s_procs[ iSlot ].fdRead = fd[ 0 ];
   hb_retni( iSlot + 1 );
}

HB_FUNC( HT_PROCREAD )
{
   HT_PROC * p = ht_procGet( 1 );
   char * pBuf = NULL;
   HB_SIZE nLen = 0, nCap = 0;

   if( p && p->fdRead >= 0 )
   {
      for( ;; )
      {
         ssize_t n;

         if( nCap - nLen < 4096 )
         {
            nCap = nCap ? nCap * 2 : 8192;
            pBuf = ( char * ) ( pBuf ? hb_xrealloc( pBuf, nCap ) : hb_xgrab( nCap ) );
         }
         n = read( p->fdRead, pBuf + nLen, nCap - nLen - 1 );
         if( n <= 0 )
            break;
         nLen += ( HB_SIZE ) n;
         if( nLen > 1048576 )
            break;
      }
   }
   if( pBuf && nLen > 0 )
      hb_retclen_buffer( pBuf, nLen );
   else
   {
      if( pBuf )
         hb_xfree( pBuf );
      hb_retc_null();
   }
}

HB_FUNC( HT_PROCEXIT )
{
   HT_PROC * p = ht_procGet( 1 );

   if( ! p )
   {
      hb_retnl( -1 );
      return;
   }
   if( ! p->exited )
   {
      int st = 0;

      if( waitpid( p->pid, &st, WNOHANG ) == p->pid )
      {
         p->exited = 1;
         p->exitCode = WIFEXITED( st ) ? WEXITSTATUS( st ) : 128 + ( WIFSIGNALED( st ) ? WTERMSIG( st ) : 0 );
      }
   }
   hb_retnl( p->exited ? p->exitCode : -1 );
}

static void ht_procKill( HT_PROC * p )
{
   if( ! p->exited )
   {
      kill( -p->pid, SIGTERM );
      kill( p->pid, SIGTERM );
   }
}

static void ht_procFree( HT_PROC * p )
{
   ht_procKill( p );
   if( ! p->exited )
   {
      int st;
      waitpid( p->pid, &st, 0 );
   }
   if( p->fdRead >= 0 )
      close( p->fdRead );
   memset( p, 0, sizeof( *p ) );
}

HB_FUNC( HT_OEMTOUTF8 )
{
   hb_retclen( hb_parc( 1 ), hb_parclen( 1 ) );
}

#endif

HB_FUNC( HT_PROCKILL )
{
   HT_PROC * p = ht_procGet( 1 );

   if( p )
      ht_procKill( p );
}

HB_FUNC( HT_PROCCLOSE )
{
   HT_PROC * p = ht_procGet( 1 );

   if( p )
      ht_procFree( p );
}
