/*
    Copyright (c) 2016-2018 Chung, Hyung-Hwan. All rights reserved.

    Redistribution and use in source and binary forms, with or without
    modification, are permitted provided that the following conditions
    are met:
    1. Redistributions of source code must retain the above copyright
       notice, this list of conditions and the following disclaimer.
    2. Redistributions in binary form must reproduce the above copyright
       notice, this list of conditions and the following disclaimer in the
       documentation and/or other materials provided with the distribution.

    THIS SOFTWARE IS PROVIDED BY THE AUTHOR "AS IS" AND ANY EXPRESS OR
    IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES
    OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED.
    IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR ANY DIRECT, INDIRECT,
    INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT
    NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
    DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
    THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
    (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF
    THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
 */

#if !defined(_GNU_SOURCE)
#	define _GNU_SOURCE
#endif

#include "hak-prv.h"
#include <hak-utl.h>
#include <hak-spl.h>
#include <hak-sha256.h>

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#if !defined(__DOS__) && !defined(EMSCRIPTEN) && defined(HAVE_PTHREAD) && defined(HAVE_STRERROR_R)
#	define USE_THREAD
#endif

/* BeOS and Haiku accept ITIMER_VIRTUAL, count it down, and never raise
 * SIGVTALRM. setitimer() reports success, so the -1 fallback in start_ticker()
 * cannot catch it and the wall-clock timer has to be chosen up front. Stated
 * in the negative so an unknown platform keeps preferring the cpu-time timer,
 * which is what every other system here implements correctly. */
#if defined(__BEOS__) || defined(__HAIKU__)
#	define ITIMER_VIRTUAL_NOT_WORKING
#endif

#if defined(__BORLANDC__) && defined(__DOS__)  && defined(_WIN32) && defined(__DPMI32__)
/* bcc32 with powerpack seems to define _WIN32 in DPMI32 mode */
#	undef _WIN32
#endif

#if defined(_WIN32)
#	if !defined(_WIN32_WINNT)
#		define _WIN32_WINNT 0x0400
#	endif
#	define WIN32_LEAN_AND_MEAN

#	include <winsock2.h>
#	include <ws2tcpip.h>

#	include <windows.h>
#	if !(defined(__BORLANDC__) && (__BORLANDC__ <= 0x0520))
#		include <psapi.h>
#	endif
#	include <tchar.h>
#	include <time.h>
#	include <io.h>
#	include <fcntl.h>
#	include <signal.h>
#	include <errno.h>
#	if defined(HAK_HAVE_CFG_H) && defined(HAK_ENABLE_LIBLTDL)
#		include <ltdl.h>
#		define USE_LTDL
#	else
#		define USE_WIN_DLL
#	endif

#	include "poll-msw.h"
#	define USE_POLL
#	define XPOLLIN POLLIN
#	define XPOLLOUT POLLOUT
#	define XPOLLERR POLLERR
#	define XPOLLHUP POLLHUP

#if !defined(SIZE_T)
#	define SIZE_T unsigned long int
#endif

#if defined(_WIN32_WINNT) && (_WIN32_WINNT <= 0x0600) && (defined(_MSC_VER) || defined(__BORLANDC__))
	/* windows xp(0x0501)/vista(0x0600) has some calls in psapi.dll.
	 * windows 7(0x0601) or later moved them to kernel32.dll.
	 * this pragma works with ms visual c/c++. */
#	pragma comment(lib, "psapi.lib")
#endif

#elif defined(__OS2__)
#	define INCL_DOSMODULEMGR
#	define INCL_DOSPROCESS
#	define INCL_DOSSEMAPHORES
#	define INCL_DOSEXCEPTIONS
#	define INCL_DOSMISC
#	define INCL_DOSDATETIME
#	define INCL_DOSFILEMGR
#	define INCL_DOSERRORS
#	include <os2.h>
#	include <time.h>
#	include <fcntl.h>
#	include <io.h>
#	include <errno.h>

#	include <types.h> /* some types for socket.h */
#	include <sys/socket.h> /* for socketpair */
#	include <sys/time.h>
#	include <sys/ioctl.h> /* FIONBIO */
#	include <nerrno.h> /* for SOCEXXX error codes */

#	define BSD_SELECT
#	if defined(TCPV40HDRS)
#	include <sys/select.h>
#	include <sys/un.h> /* for sockaddr_un */
#	else
#	include <unistd.h>
#	endif

#	define USE_SELECT
	/* fake XPOLLXXX values */
#	define XPOLLIN  (1 << 0)
#	define XPOLLOUT (1 << 1)
#	define XPOLLERR (1 << 2)
#	define XPOLLHUP (1 << 3)

#elif defined(__DOS__)
#	include <dos.h>
#	include <time.h>
#	include <io.h>
#	include <signal.h>
#	include <errno.h>
#	include <fcntl.h>
#	include <conio.h> /* inp, outp */

#	if defined(_INTELC32_)
#		define DOS_EXIT 0x4C
#		include <i32.h>
#		include <stk.h>
#	elif defined(_MSC_VER)
#		include <malloc.h>
#		define malloc(x) halloc(x, 1)
#		define free(x) hfree(x)
#	elif defined(__WATCOMC__)
#		include <dosfunc.h>
#	endif

	/* fake XPOLLXXX values */
#	define XPOLLIN  (1 << 0)
#	define XPOLLOUT (1 << 1)
#	define XPOLLERR (1 << 2)
#	define XPOLLHUP (1 << 3)

#	if !defined(STDOUT_FILENO)
#		define STDOUT_FILENO (1)
#	endif

#	if !defined(STDERR_FILENO)
#		define STDERR_FILENO (2)
#	endif

#elif defined(macintosh)
#	include <Types.h>
#	include <OSUtils.h>
#	include <Timer.h>

#	include <MacErrors.h>
#	include <Process.h>
#	include <Dialogs.h>
#	include <TextUtils.h>

#elif defined(__VMS)

	/* OpenVMS.
	 *
	 * the generic posix arm below is driven by the HAVE_xxx macros configure
	 * would define, and there is no configure here, so this arm states what
	 * the platform has outright. the values were probed on OpenVMS VAX V7.3
	 * with Compaq C V6.4-005 - see vms/README and vms/feat/.
	 *
	 * present: dlopen(), select(), sleep()/usleep(), gettimeofday(), pipe(),
	 *          fcntl()/O_NONBLOCK, isatty(), strerror(), pthreads.
	 * absent:  poll(), nanosleep(), sigaction(), snprintf(). */

#	include <sys/types.h>
#	include <sys/stat.h>
#	include <unistd.h>
#	include <fcntl.h>
#	include <errno.h>
#	include <time.h>
#	include <signal.h>
#	include <socket.h> /* fd_set and select() come from the tcpip services */

#	include <ssdef.h>        /* SS$_xxx */
#	include <starlet.h>      /* sys$xxx */
#	include <lib$routines.h> /* lib$xxx */

#	include <dlfcn.h>
#	define USE_DLFCN

	/* OpenVMS has no poll(), and its select() comes from the tcpip services
	 * and handles sockets only - it answers ENOTSOCK for a pipe. lib/poll-vms.c
	 * supplies a poll() built on $QIO, so the USE_POLL multiplexer below works
	 * unchanged. This is the same arrangement windows uses with poll-msw.c. */
#	include "poll-vms.h"
#	define USE_POLL
#	define XPOLLIN POLLIN
#	define XPOLLOUT POLLOUT
#	define XPOLLERR POLLERR
#	define XPOLLHUP POLLHUP

#	define HAVE_TIME_H
#	define HAVE_SIGNAL_H
#	define HAVE_USLEEP
#	define HAVE_ISATTY
#	define HAVE_SETITIMER

#else

#	include <sys/types.h>
#	include <sys/stat.h>
#	include <unistd.h>
#	include <fcntl.h>
#	include <errno.h>

#	if defined(HAVE_TIME_H)
#		include <time.h>
#	endif
#	if defined(HAVE_SYS_TIME_H)
#		include <sys/time.h>
#	endif
#	if defined(HAVE_SIGNAL_H)
#		include <signal.h>
#	endif
#	if defined(HAVE_SYS_MMAN_H)
#		include <sys/mman.h>
#	endif

#	if defined(HAK_ENABLE_LIBLTDL)
#		include <ltdl.h>
#		define USE_LTDL
#	elif defined(HAVE_DLFCN_H)
#		include <dlfcn.h>
#		define USE_DLFCN
#	elif defined(HAVE_DL_H) && defined(HAVE_SHL_LOAD)
#		include <dl.h>
#		define USE_SHL
#	elif defined(__APPLE__) || defined(__MACOSX__)
#		include <mach-o/dyld.h>
#		define USE_MACH_O_DYLD
#	else
#		error UNSUPPORTED DYNAMIC LINKER
#	endif

#	if defined(HAVE_TIME_H)
#		include <time.h>
#	endif
#	if defined(HAVE_SYS_TIME_H)
#		include <sys/time.h>
#	endif
#	if defined(HAVE_SIGNAL_H)
#		include <signal.h>
#	endif
#	if defined(HAVE_SYS_MMAN_H)
#		include <sys/mman.h>
#	endif

#	if defined(USE_THREAD)
#		include <pthread.h>
#		include <sched.h>
#	endif

	/* define FORCE_USE_SELECT or FORCE_USE_POLL to test those backends on a
	 * platform that would otherwise pick a better multiplexer. they must come
	 * first in this chain so the auto-detection below is skipped entirely -
	 * otherwise USE_EPOLL and USE_SELECT both end up defined and the XPOLLXXX
	 * values get redefined. */
#	if defined(FORCE_USE_POLL)
#		include <poll.h>
#		define USE_POLL
#		define XPOLLIN POLLIN
#		define XPOLLOUT POLLOUT
#		define XPOLLERR POLLERR
#		define XPOLLHUP POLLHUP
#	elif defined(FORCE_USE_SELECT)
#		define USE_SELECT
		/* fake XPOLLXXX values */
#		define XPOLLIN  (1 << 0)
#		define XPOLLOUT (1 << 1)
#		define XPOLLERR (1 << 2)
#		define XPOLLHUP (1 << 3)
#	elif defined(HAVE_SYS_DEVPOLL_H)
		/* solaris */
#		include <sys/devpoll.h>
#		define USE_DEVPOLL
#		define XPOLLIN POLLIN
#		define XPOLLOUT POLLOUT
#		define XPOLLERR POLLERR
#		define XPOLLHUP POLLHUP
#	elif defined(HAVE_SYS_EVENT_H) && defined(HAVE_KQUEUE)
		/* netbsd, openbsd, freebsd, etc */
#		include <sys/event.h>
#		define USE_KQUEUE
		/* fake XPOLLXXX values */
#		define XPOLLIN  (1 << 0)
#		define XPOLLOUT (1 << 1)
#		define XPOLLERR (1 << 2)
#		define XPOLLHUP (1 << 3)
#	elif defined(HAVE_SYS_EPOLL_H) && defined(HAVE_EPOLL_CREATE)
		/* linux */
#		include <sys/epoll.h>
#		define USE_EPOLL
#		define XPOLLIN EPOLLIN
#		define XPOLLOUT EPOLLOUT
#		define XPOLLERR EPOLLERR
#		define XPOLLHUP EPOLLHUP
#	elif defined(HAVE_POLL_H)
#		include <poll.h>
#		define USE_POLL
#		define XPOLLIN POLLIN
#		define XPOLLOUT POLLOUT
#		define XPOLLERR POLLERR
#		define XPOLLHUP POLLHUP
#	else
#		define USE_SELECT
		/* fake XPOLLXXX values */
#		define XPOLLIN  (1 << 0)
#		define XPOLLOUT (1 << 1)
#		define XPOLLERR (1 << 2)
#		define XPOLLHUP (1 << 3)
#	endif
#endif

#if defined(USE_POLL)
#	include "poll-prv.h"
#endif

/* the character that separates one directory from the next in an incdirs or
 * modlibdirs list. it is ',' on VMS rather than the ':' used elsewhere, because
 * a VMS file spec contains colons of its own ("dnfs1:[hak.src]"). */
#define INCDIR_SEP HAK_DFL_PATH_LIST_SEP
#define MODDIR_SEP HAK_DFL_PATH_LIST_SEP

#if !defined(HAK_DEFAULT_PFMODDIR)
#	define HAK_DEFAULT_PFMODDIR ""
#endif

#if !defined(HAK_DEFAULT_PFMODPREFIX)
#	if defined(_WIN32)
#		define HAK_DEFAULT_PFMODPREFIX "hak-"
#	elif defined(__OS2__)
#		define HAK_DEFAULT_PFMODPREFIX "hak"
#	elif defined(__DOS__)
#		define HAK_DEFAULT_PFMODPREFIX "hak"
#	else
#		define HAK_DEFAULT_PFMODPREFIX "libhak-"
#	endif
#endif

#if !defined(HAK_DEFAULT_PFMODPOSTFIX)
#	if defined(_WIN32)
#		define HAK_DEFAULT_PFMODPOSTFIX ""
#	elif defined(__OS2__)
#		define HAK_DEFAULT_PFMODPOSTFIX ""
#	elif defined(__DOS__)
#		define HAK_DEFAULT_PFMODPOSTFIX ""
#	else
#		if defined(USE_DLFCN)
#			define HAK_DEFAULT_PFMODPOSTFIX ".so"
#		elif defined(USE_SHL)
#			define HAK_DEFAULT_PFMODPOSTFIX ".sl"
#		elif defined(USE_MACH_O_DYLD)
#			define HAK_DEFAULT_PFMODPOSTFIX ".dylib"
#		else
#			define HAK_DEFAULT_PFMODPOSTFIX ""
#		endif
#	endif
#endif

#if defined(USE_THREAD)
#	define MUTEX_INIT(x) pthread_mutex_init((x), HAK_NULL)
#	define MUTEX_DESTROY(x) pthread_mutex_destroy(x)
#	define MUTEX_LOCK(x) pthread_mutex_lock(x)
#	define MUTEX_UNLOCK(x) pthread_mutex_unlock(x)
#else
#	define MUTEX_INIT(x)
#	define MUTEX_DESTROY(x)
#	define MUTEX_LOCK(x)
#	define MUTEX_UNLOCK(x)
#endif

/* --------------------------------------------------------------------------
 * THE PROCESS-WIDE LOCK
 *
 * The mutexes above live in xtn and guard one instance's own event registry.
 * Two things are shared by every instance in the process instead: the signal
 * dispositions in g_sig_state, and the chain of live instances rooted at
 * g_hak. An application embedding hak may well create instances from more than
 * one thread, and hak_openstd() chains each new one, so neither can be left
 * unguarded.
 *
 * There are three implementations, in order of preference:
 *
 *   1. a pthread mutex, wherever pthreads exist. it blocks instead of burning
 *      a timeslice when contended, and glibc's is adaptive - it spins briefly
 *      before sleeping - so it already behaves like a spinlock when it is not.
 *   2. hak_spl_t from hak-spl.h, for the platforms that run threads without
 *      pthreads. _WIN32 and __OS2__ both start a ticker thread that walks the
 *      g_hak chain.
 *   3. nothing at all, for targets that cannot run a second thread: __DOS__
 *      and EMSCRIPTEN.
 *
 * Every form is ready before the first hak_open() and needs no ordering of its
 * own, so none of this depends on a library initialisation call.
 *
 * None of them may be taken from a signal handler. That is not a statement
 * about async-signal-safety - the spinlock is built out of atomics and is safe
 * by that measure - but about reentrancy: a signal delivered to the thread
 * that already holds the lock would spin, or block, on a lock that thread can
 * no longer reach the end of. post_sig_to_all_haks() therefore walks the chain without it.
 * -------------------------------------------------------------------------- */

#if defined(USE_THREAD)
static pthread_mutex_t g_mtx = PTHREAD_MUTEX_INITIALIZER;
#	define GLOBAL_LOCK()   pthread_mutex_lock(&g_mtx)
#	define GLOBAL_UNLOCK() pthread_mutex_unlock(&g_mtx)
#elif defined(HAK_SUPPORT_SPL)
static hak_spl_t g_mtx = HAK_SPL_INIT;
#	define GLOBAL_LOCK()   hak_spl_lock(&g_mtx)
#	define GLOBAL_UNLOCK() hak_spl_unlock(&g_mtx)
#else
	/* targets that cannot run a second thread: __DOS__, EMSCRIPTEN, and a
	 * build with neither pthreads nor a spinlock arm in hak-spl.h - gcc on
	 * hp-ux/pa-risc is one of those. anything that does run threads and
	 * reaches this arm leaves g_hak unguarded, so it wants an arm in
	 * hak-spl.h. */
#	define GLOBAL_LOCK()
#	define GLOBAL_UNLOCK()
#endif

#if defined(USE_SELECT)
struct select_fd_t
{
	int fd;
	int events;
};
#endif

typedef struct xtn_t xtn_t;
struct xtn_t
{
	hak_t* next;
	hak_t* prev;

	/* hak_attachiostdwithbcstr() and hak_attachiostdwithucstr()
	 * set these two field and reset them at the end.
	 * since hak_attachio() callls the open handler, these fields
	 * are valid only inside the open handelr */
	const char* cci_path; /* main source file */
	const char* udi_path; /* runtime input file */
	const char* udo_path; /* runtime output file */

	int vm_running;

	hak_cmgr_t* input_cmgr;
	hak_cmgr_t* log_cmgr;

#if defined(__VMS)
	/* OpenVMS writes one record per fwrite() to a terminal - setvbuf() does
	 * not change that, in any buffering mode - and hak's formatter calls the
	 * output handler a character at a time for literal text. Left alone, every
	 * character of a script's output lands on a line of its own. So the udo
	 * stream is assembled into whole lines here and written out one record per
	 * newline. */
	struct
	{
		hak_bch_t buf[256];
		hak_oow_t len;
	} udo_rec;
#endif

	struct
	{
		int fd;
		int fd_flags; /* bitwise OR'ed fo logfd_flag_t bits */

		struct
		{
			hak_bch_t buf[4096];
			hak_oow_t len;
		} out;
	} log;

	#if defined(_WIN32)
	HANDLE waitable_timer;
	DWORD tc_last;
	DWORD tc_overflow;
	WINAPI SIZE_T (*get_large_page_minimum)(void);
	WINAPI ULONGLONG (*get_tick_count64)(void);
	#elif defined(__OS2__)
	ULONG tc_last;
	ULONG tc_overflow;
	hak_ntime_t tc_last_ret;
	#elif defined(__DOS__)
	clock_t tc_last;
	hak_ntime_t tc_last_ret;
	#endif

	#if defined(USE_DEVPOLL)
	int ep; /* /dev/poll */
	#elif defined(USE_KQUEUE)
	int ep; /* kqueue */
	#elif defined(USE_EPOLL)
	int ep; /* epoll */
	#elif defined(USE_POLL)
	/* the multiplexer is this instance's own, so its polling state has to be
	 * too: several hak_t in one process each run an io thread of their own. */
	hak_sys_poll_ctx_t pollctx;
	#elif defined(USE_SELECT)
	/* nothing */
	#endif

	#if defined(USE_THREAD)
	struct
	{
		int p[2]; /* pipe for signaling */
		pthread_t thr;
		int up;
		int abort;
	} iothr;
	#endif

	struct
	{
		int p[2]; /* pipe for signaling */
	} sigfd;

	struct
	{
	#if defined(USE_DEVPOLL)
		/*TODO: make it dynamically changeable depending on the number of
		 *      file descriptors added */
		struct pollfd buf[64]; /* buffer for reading events */
	#elif defined(USE_KQUEUE)
		struct
		{
			hak_oow_t* ptr;
			hak_oow_t capa;
		} reg;
		struct kevent buf[64];
	#elif defined(USE_EPOLL)
		/*TODO: make it dynamically changeable depending on the number of
		 *      file descriptors added */
		struct epoll_event buf[64]; /* buffer for reading events */
	#elif defined(USE_POLL)
		struct
		{
			struct pollfd* ptr;
			hak_oow_t capa;
			hak_oow_t len;
			/* bumped on every add and delete. poll() works on a copy of ptr[]
			 * taken before it blocks, so a descriptor unregistered during the
			 * call cannot be withdrawn from it. this lets the io thread notice
			 * that the set changed underneath a wait and discard its results. */
			hak_oow_t epoch;
		#if defined(USE_THREAD)
			pthread_mutex_t pmtx;
		#endif
		} reg; /* registry */
		struct pollfd* buf;

	#elif defined(USE_SELECT)
		struct
		{
			fd_set rfds;
			fd_set wfds;
			int maxfd;
			/* see the epoch field in the USE_POLL registry above - select()
			 * works on a copy of rfds/wfds in the same way and needs the
			 * same protection against a descriptor unregistered mid-call. */
			hak_oow_t epoch;
		#if defined(USE_THREAD)
			pthread_mutex_t smtx;
		#endif
		} reg;

		struct select_fd_t buf[FD_SETSIZE];
	#endif

		hak_oow_t len;

	#if defined(USE_THREAD)
		pthread_mutex_t mtx;
		pthread_cond_t cnd;
		pthread_cond_t cnd2;
	#endif

		int halting;
	} ev;
};

#define GET_XTN(hak) ((xtn_t*)((hak_uint8_t*)HAK_XTN(hak) - HAK_SIZEOF(xtn_t)))

static hak_t* g_hak = HAK_NULL;

#if defined(__VMS)
static int flush_udo_rec (hak_t* hak, FILE* fp);
#endif

/* -----------------------------------------------------------------
 * BASIC MEMORY MANAGER
 * ----------------------------------------------------------------- */

static void* sys_allocmem (hak_mmgr_t* mmgr, hak_oow_t size)
{
	return malloc(size);
}

static void* sys_reallocmem (hak_mmgr_t* mmgr, void* ptr, hak_oow_t size)
{
	return realloc(ptr, size);
}

static void sys_freemem (hak_mmgr_t* mmgr, void* ptr)
{
	free (ptr);
}

static hak_mmgr_t sys_mmgr =
{
	sys_allocmem,
	sys_reallocmem,
	sys_freemem,
	HAK_NULL
};

/* -----------------------------------------------------------------
 * HEAP ALLOCATION
 * ----------------------------------------------------------------- */

static int get_huge_page_size (hak_t* hak, hak_oow_t* page_size)
{
	FILE* fp;
	char buf[256];

	fp = fopen("/proc/meminfo", "r");
	if (!fp) return -1;

	while (!feof(fp))
	{
		if (fgets(buf, sizeof(buf) - 1, fp) == NULL) goto oops;

		if (strncmp(buf, "Hugepagesize: ", 13) == 0)
		{
			unsigned long int tmp;
			tmp = strtoul(&buf[13], NULL, 10);
			if (tmp == HAK_TYPE_MAX(unsigned long int) && errno == ERANGE) goto oops;

			*page_size = tmp * 1024; /* KBytes to Bytes */
			fclose(fp);
			return 0;
		}
	}

oops:
	fclose(fp);
	return -1;
}

static void* alloc_heap (hak_t* hak, hak_oow_t* size)
{
#if defined(_WIN32)
	hak_oow_t* ptr;
	hak_oow_t req_size, align, aligned_size;
#if 0
	HINSTANCE k32;
	SIZE_T (*k32_GetLargePageMinimum) (void);
#endif
	HANDLE token = HAK_NULL;
	TOKEN_PRIVILEGES new_state, prev_state;
	TOKEN_PRIVILEGES* prev_state_ptr;
	DWORD prev_state_reqsize = 0;
	int token_adjusted = 0;
	xtn_t* xtn = GET_XTN(hak);

	align = 2 * 1024 * 1024; /* default 2MB */

#if 0
	k32 = LoadLibrary(TEXT("kernel32.dll"));
	if (k32)
	{
		k32_GetLargePageMinimum = (SIZE_T(*)(void))GetProcAddress(k32, "GetLargePageMinimum");
		if (k32_GetLargePageMinimum) align = k32_GetLargePageMinimum();
		FreeLibrary(k32);
	}
	/* the standard page size shouldn't help. so let me comment out this part.
	else
	{
		SYSTEM_INFO si;
		GetSystemInfo (&si);
		align = si.dwPageSize;
	}*/
#else
	if (xtn->get_large_page_minimum) align = xtn->get_large_page_minimum();
#endif

	req_size = HAK_SIZEOF(hak_oow_t) + *size;
	aligned_size = HAK_ALIGN(req_size, align);

	if (!OpenProcessToken(GetCurrentProcess(), TOKEN_ADJUST_PRIVILEGES | TOKEN_QUERY, &token)) goto oops;
	if (!LookupPrivilegeValue(HAK_NULL, TEXT("SeLockMemoryPrivilege"), &new_state.Privileges[0].Luid)) goto oops;
	new_state.PrivilegeCount = 1;
	new_state.Privileges[0].Attributes = SE_PRIVILEGE_ENABLED;

	prev_state_ptr = &prev_state;
	if (!AdjustTokenPrivileges(token, FALSE, &new_state, HAK_SIZEOF(prev_state), prev_state_ptr, &prev_state_reqsize) || GetLastError() != ERROR_SUCCESS)
	{
		if (prev_state_reqsize >= HAK_SIZEOF(prev_state))
		{
			/* GetLastError() == ERROR_INSUFFICIENT_BUFFER */
			prev_state_ptr = (TOKEN_PRIVILEGES*)HeapAlloc(GetProcessHeap(), 0, prev_state_reqsize);
			if (!prev_state_ptr) goto oops;
			if (!AdjustTokenPrivileges(token, FALSE, &new_state, prev_state_reqsize, prev_state_ptr, &prev_state_reqsize) || GetLastError() != ERROR_SUCCESS) goto oops;
		}
		else goto oops;
	}
	token_adjusted = 1;

#if !defined(MEM_LARGE_PAGES)
#	define MEM_LARGE_PAGES (0x20000000)
#endif
	ptr = VirtualAlloc(HAK_NULL, aligned_size, MEM_COMMIT | MEM_RESERVE | MEM_LARGE_PAGES, PAGE_READWRITE);
	if (!ptr)
	{
		SYSTEM_INFO si;
		GetSystemInfo (&si);
		align = si.dwPageSize;
		aligned_size = HAK_ALIGN(req_size, align);
		ptr = VirtualAlloc(HAK_NULL, aligned_size, MEM_COMMIT | MEM_RESERVE, PAGE_READWRITE);
		if (!ptr) goto oops;
	}

	AdjustTokenPrivileges (token, FALSE, prev_state_ptr, 0, HAK_NULL, 0);
	CloseHandle (token);
	if (prev_state_ptr && prev_state_ptr != &prev_state) HeapFree (GetProcessHeap(), 0, prev_state_ptr);

	*size = aligned_size;
	return ptr;

oops:
	hak_seterrwithsyserr(hak, 1, GetLastError());
	if (token)
	{
		if (token_adjusted) AdjustTokenPrivileges (token, FALSE, prev_state_ptr, 0, HAK_NULL, 0);
		CloseHandle (token);
	}
	if (prev_state_ptr && prev_state_ptr != &prev_state) HeapFree (GetProcessHeap(), 0, prev_state_ptr);
	return HAK_NULL;

#elif defined(HAVE_MMAP) && defined(HAVE_MUNMAP) && defined(MAP_ANONYMOUS)
	/* It's called via hak_makeheap() when HAK creates a GC heap.
	 * The heap is large in size. I can use a different memory allocation
	 * function instead of an ordinary malloc.
	 * upon failure, it doesn't require to set error information as hak_makeheap()
	 * set the error number to HAK_EOOMEM. */

#if !defined(MAP_HUGETLB) && (defined(__amd64__) || defined(__x86_64__))
#	define MAP_HUGETLB 0x40000
#endif
#if !defined(MAP_FAILED)
#	define MAP_FAILED ((void *)-1)
#endif

	hak_oow_t* ptr;
	int flags;
	hak_oow_t req_size, align, aligned_size;

	req_size = HAK_SIZEOF(hak_oow_t) + *size;
	flags = MAP_PRIVATE | MAP_ANONYMOUS;

	#if defined(MAP_UNINITIALIZED)
	flags |= MAP_UNINITIALIZED;
	#endif

	#if defined(MAP_HUGETLB)
	if (get_huge_page_size(hak, &align) <= -1) align = 2 * 1024 * 1024; /* default to 2MB */
	if (req_size > align / 2)
	{
		/* if the requested size is large enough, attempt HUGETLB */
		flags |= MAP_HUGETLB;
	}
	else
	{
		align = sysconf(_SC_PAGESIZE);
	}
	#else
	align = sysconf(_SC_PAGESIZE);
	#endif

	aligned_size = HAK_ALIGN_POW2(req_size, align);
	ptr = (hak_oow_t*)mmap(NULL, aligned_size, PROT_READ | PROT_WRITE, flags, -1, 0);
	#if defined(MAP_HUGETLB)
	if (ptr == MAP_FAILED && (flags & MAP_HUGETLB))
	{
		flags &= ~MAP_HUGETLB;
		align = sysconf(_SC_PAGESIZE);
		aligned_size = HAK_ALIGN_POW2(req_size, align);
		ptr = (hak_oow_t*)mmap(NULL, aligned_size, PROT_READ | PROT_WRITE, flags, -1, 0);
		if (ptr == MAP_FAILED)
		{
			hak_seterrwithsyserr(hak, 0, errno);
			return HAK_NULL;
		}
	}
	#else
	if (ptr == MAP_FAILED)
	{
		hak_seterrwithsyserr(hak, 0, errno);
		return HAK_NULL;
	}
	#endif

	*ptr = aligned_size;
	*size = aligned_size - HAK_SIZEOF(hak_oow_t);
	return (void*)(ptr + 1);

#else
	return HAK_MMGR_ALLOC(hak->_mmgr, *size);
#endif
}

static void free_heap (hak_t* hak, void* ptr)
{
#if defined(_WIN32)
	VirtualFree (ptr, 0, MEM_RELEASE); /* release the entire region */

#elif defined(HAVE_MMAP) && defined(HAVE_MUNMAP)
	hak_oow_t* actual_ptr;
	actual_ptr = (hak_oow_t*)ptr - 1;
	munmap (actual_ptr, *actual_ptr);
#else
	HAK_MMGR_FREE(hak->_mmgr, ptr);
#endif
}


/* -----------------------------------------------------------------
 * LOGGING SUPPORT
 * ----------------------------------------------------------------- */

enum logfd_flag_t
{
	LOGFD_TTY = (1 << 0),
	LOGFD_OPENED_HERE = (1 << 1),
	LOGFD_STDERR_TTY = (1 << 2),
	LOGFD_STDOUT_TTY = (1 << 3)
};

static int write_all (int fd, const hak_bch_t* ptr, hak_oow_t len)
{
	while (len > 0)
	{
		hak_ooi_t wr;

		wr = write(fd, ptr, len);

		if (wr <= -1)
		{
		#if defined(EAGAIN) && defined(EWOULDBLOCK) && (EAGAIN == EWOULDBLOCK)
			if (errno == EAGAIN) continue;
		#else
			#if defined(EAGAIN)
			if (errno == EAGAIN) continue;
			#elif defined(EWOULDBLOCK)
			if (errno == EWOULDBLOCK) continue;
			#endif
		#endif

		#if defined(EINTR)
			/* TODO: would this interfere with non-blocking nature of this VM? */
			if (errno == EINTR) continue;
		#endif
			return -1;
		}

		ptr += wr;
		len -= wr;
	}

	return 0;
}

static int write_log (hak_t* hak, int fd, const hak_bch_t* ptr, hak_oow_t len)
{
	xtn_t* xtn = GET_XTN(hak);

	while (len > 0)
	{
		if (xtn->log.out.len > 0)
		{
			hak_oow_t rcapa, cplen;

			rcapa = HAK_COUNTOF(xtn->log.out.buf) - xtn->log.out.len;
			cplen = (len >= rcapa)? rcapa: len;

			HAK_MEMCPY(&xtn->log.out.buf[xtn->log.out.len], ptr, cplen);
			xtn->log.out.len += cplen;
			ptr += cplen;
			len -= cplen;

			if (xtn->log.out.len >= HAK_COUNTOF(xtn->log.out.buf))
			{
				int n;
				n = write_all(fd, xtn->log.out.buf, xtn->log.out.len);
				xtn->log.out.len = 0;
				if (n <= -1) return -1;
			}
		}
		else
		{
			hak_oow_t rcapa;

			rcapa = HAK_COUNTOF(xtn->log.out.buf);
			if (len >= rcapa)
			{
				if (write_all(fd, ptr, rcapa) <= -1) return -1;
				ptr += rcapa;
				len -= rcapa;
			}
			else
			{
				HAK_MEMCPY(xtn->log.out.buf, ptr, len);
				xtn->log.out.len += len;
				ptr += len;
				len -= len;
			}
		}
	}

	return 0;
}

static void flush_log (hak_t* hak, int fd, int force)
{
	xtn_t* xtn = GET_XTN(hak);
	if (xtn->log.out.len > 0 || force)
	{
		write_all (fd, xtn->log.out.buf, xtn->log.out.len);
		xtn->log.out.len = 0;
	}
}

/* work out the utc offset in minutes for the given instant by comparing its
 * local and utc calendar representations. this covers dst without relying on
 * tm_gmtoff, which is not in the c standard and is absent on some systems
 * (sco openserver, for one), and without the timezone/altzone globals, which
 * carry the standard offset only and are a function rather than a long on a
 * few older platforms. */
static int get_utc_offset_mins (const time_t* t, const struct tm* local, int* offset)
{
	struct tm utc, * ptr;
	int days, year, seconds;

#if defined(HAVE_GMTIME_R)
	ptr = gmtime_r(t, &utc);
#else
	ptr = gmtime(t);
#endif
	if (!ptr) return -1;
	if (ptr != &utc) utc = *ptr;

	days = local->tm_yday - utc.tm_yday;
	if (local->tm_year > utc.tm_year)
	{
		if (local->tm_year - 1 != utc.tm_year) return -1;
		year = utc.tm_year % 400 + 1900; /* reduce before adding to avoid overflow */
		days += 365 + (year % 4 == 0 && (year % 100 != 0 || year % 400 == 0));
	}
	else if (local->tm_year < utc.tm_year)
	{
		if (utc.tm_year - 1 != local->tm_year) return -1;
		year = local->tm_year % 400 + 1900;
		days -= 365 + (year % 4 == 0 && (year % 100 != 0 || year % 400 == 0));
	}

	seconds = days * 86400 + (local->tm_hour - utc.tm_hour) * 3600 +
	          (local->tm_min - utc.tm_min) * 60 + local->tm_sec - utc.tm_sec;
	if (seconds <= -86400 || seconds >= 86400) return -1;

	*offset = seconds / 60;
	return 0;
}

static size_t sprintf_timestamp (char* ts, const time_t* t, struct tm* tmp)
{
	struct tm local;
	int off_h, off_m;

	/* gmtime() may hand back the same static storage as localtime(), so keep a
	 * copy of the local calendar before get_utc_offset_mins() calls it. */
	local = *tmp;

	if (get_utc_offset_mins(t, &local, &off_m) <= -1)
	{
		/* the offset is not workable - emit the local time without it */
		return (size_t)sprintf(ts,
			"%04d-%02d-%02d %02d:%02d:%02d ",
			local.tm_year + 1900, local.tm_mon + 1, local.tm_mday,
			local.tm_hour, local.tm_min, local.tm_sec);
	}

	off_h = off_m / 60;
	off_m = off_m % 60;
	if (off_m < 0) off_m = -off_m;

	return (size_t)sprintf(ts,
		"%04d-%02d-%02d %02d:%02d:%02d %+03d%02d ",
		local.tm_year + 1900, local.tm_mon + 1, local.tm_mday,
		local.tm_hour, local.tm_min, local.tm_sec, off_h, off_m);
}

static void log_write (hak_t* hak, hak_bitmask_t mask, const hak_ooch_t* msg, hak_oow_t len)
{
	hak_bch_t buf[256];
	hak_oow_t msgidx;

	xtn_t* xtn = GET_XTN(hak);
	int logfd;
	int is_tty;
	int force_flush = 0;

	if (mask & HAK_LOG_STDERR)
	{
		logfd = STDERR_FILENO;
		is_tty = !!(xtn->log.fd_flags & LOGFD_STDERR_TTY);
	}
	else if (mask & HAK_LOG_STDOUT)
	{
		logfd = STDOUT_FILENO;
		is_tty = !!(xtn->log.fd_flags & LOGFD_STDOUT_TTY);
	}
	else
	{
		logfd = xtn->log.fd;
		if (logfd <= -1) return;
		is_tty = !!(xtn->log.fd_flags & LOGFD_TTY);
	}

/* TODO: beautify the log message.
 *       do classification based on mask. */
	if (!(mask & (HAK_LOG_STDOUT | HAK_LOG_STDERR)))
	{
		char ts[64];
		size_t tslen;
	#if defined(_WIN32)
		/* win32 reads the clock as a SYSTEMTIME rather than through time()/
		 * localtime(), so it needs neither a time_t nor a struct tm */
		SYSTEMTIME st;
		TIME_ZONE_INFORMATION tzi;
	#else
		time_t now;
		struct tm tm, *tmp;

		now = time(HAK_NULL);
	#endif

	#if defined(_WIN32)
		/* %z for strftime() in win32 seems to produce a long non-numeric timezone name.
		 * i don't use strftime() for time formatting. */
		GetLocalTime (&st);
		if (GetTimeZoneInformation(&tzi) != TIME_ZONE_ID_INVALID)
		{
			LONG min;
			tzi.Bias = -tzi.Bias; /* utc = localtime + bias(mins). so negate it */
			min = tzi.Bias % 60;
			if (min < 0) min = -min;
			tslen = sprintf(ts, "%04d-%02d-%02d %02d:%02d:%02d %+03d%02d ",
				(int)st.wYear, (int)st.wMonth, (int)st.wDay,
				(int)st.wHour, (int)st.wMinute, (int)st.wSecond,
				(int)(tzi.Bias / 60), (int)min);
		}
		else
		{
			tslen = sprintf(ts, "%04d-%02d-%02d %02d:%02d:%02d ",
				(int)st.wYear, (int)st.wMonth, (int)st.wDay,
				(int)st.wHour, (int)st.wMinute, (int)st.wSecond);
		}
	#elif defined(__OS2__)
		#if defined(__WATCOMC__)
		tmp = _localtime(&now, &tm);
		#else
		tmp = localtime(&now);
		#endif

		#if defined(__BORLANDC__) || defined(__IBMC__)
		/* the borland compiler doesn't handle %z properly - it showed 00 all the time.
		 * the visualage compiler 3.0 doesn't support %z */
		tslen = strftime(ts, sizeof(ts), "%Y-%m-%d %H:%M:%S %Z ", tmp);
		#else
		tslen = strftime(ts, sizeof(ts), "%Y-%m-%d %H:%M:%S %z ", tmp);
		#endif
		if (HAK_UNLIKELY(tslen == 0)) tslen = sprintf_timestamp(ts, &now, tmp);

	#elif defined(__DOS__)
		tmp = localtime(&now);
		/* since i know that %z/%Z is not available in strftime, i switch to sprintf immediately */
		tslen = sprintf_timestamp(ts, &now, tmp);
	#else
		#if defined(HAVE_LOCALTIME_R)
		tmp = localtime_r(&now, &tm);
		#else
		tmp = localtime(&now);
		#endif

		#if defined(HAVE_STRFTIME_SMALL_Z)
		tslen = strftime(ts, sizeof(ts), "%Y-%m-%d %H:%M:%S %z ", tmp);
		#else
		tslen = strftime(ts, sizeof(ts), "%Y-%m-%d %H:%M:%S %Z ", tmp);
		#endif
		if (HAK_UNLIKELY(tslen == 0)) tslen = sprintf_timestamp(ts, &now, tmp);
	#endif

	#if defined(HAK_OOCH_IS_UCH)
		#if 0 /* time stamp already in ascii. this double convertion is not needed */
		if (xtn->log_cmgr && hak_getcmgr(hak) != xtn->log_cmgr)
		{
			hak_uch_t tsu[64];
			hak_oow_t tsulen;

			/* the timestamp is likely to contain simple ascii characters only.
			 * conversion is not likely to fail regardless of encodings.
			 * so i don't check errors here */
			tsulen = HAK_COUNTOF(tsu);
			hak_convbtooochars(hak, ts, &tslen, tsu, &tsulen);
			tslen = HAK_COUNTOF(ts);
			hak_conv_uchars_to_bchars_with_cmgr (tsu, &tsulen, ts, &tslen, xtn->log_cmgr);
		}
		#endif
	#endif
		write_log(hak, logfd, ts, tslen);
	}

	if (is_tty)
	{
		if (mask & HAK_LOG_FATAL) write_log(hak, logfd, "\x1B[1;31m", 7);
		else if (mask & HAK_LOG_ERROR) write_log(hak, logfd, "\x1B[1;32m", 7);
		else if (mask & HAK_LOG_WARN) write_log(hak, logfd, "\x1B[1;33m", 7);
	}

	if (!msg)
	{
		force_flush = 1;
		goto flush_log_msg;
	}

#if defined(HAK_OOCH_IS_UCH)
	msgidx = 0;
	while (len > 0)
	{
		hak_oow_t ucslen, bcslen;
		int n;

		ucslen = len;
		bcslen = HAK_COUNTOF(buf);

		n = hak_convootobchars(hak, &msg[msgidx], &ucslen, buf, &bcslen);
		if (n == 0 || n == -2)
		{
			/* n = 0:
			 *   converted all successfully
			 * n == -2:
			 *    buffer not sufficient. not all got converted yet.
			 *    write what have been converted this round. */

			HAK_ASSERT(hak, ucslen > 0); /* if this fails, the buffer size must be increased */

			/* attempt to write all converted characters */
			if (write_log(hak, logfd, buf, bcslen) <= -1) break;

			if (n == 0) break;
			else
			{
				msgidx += ucslen;
				len -= ucslen;
			}
		}
		else if (n <= -1)
		{
			/* conversion error */
			break;
		}
	}
#else
	write_log(hak, logfd, msg, len);
#endif

	if (is_tty)
	{
		if (mask & (HAK_LOG_FATAL | HAK_LOG_ERROR | HAK_LOG_WARN)) write_log(hak, logfd, "\x1B[0m", 4);
	}

flush_log_msg:
	flush_log(hak, logfd, force_flush);
}

/* -----------------------------------------------------------------
 * SYSTEM ERROR CONVERSION
 * ----------------------------------------------------------------- */
static hak_errnum_t errno_to_errnum (int errcode)
{
	switch (errcode)
	{
		case ENOMEM: return HAK_ESYSMEM;
		case EINVAL: return HAK_EINVAL;

	#if defined(EBUSY)
		case EBUSY: return HAK_EBUSY;
	#endif
		case EACCES: return HAK_EACCES;
	#if defined(EPERM)
		case EPERM: return HAK_EPERM;
	#endif
	#if defined(ENOTDIR)
		case ENOTDIR: return HAK_ENOTDIR;
	#endif
		case ENOENT: return HAK_ENOENT;
	#if defined(EEXIST)
		case EEXIST: return HAK_EEXIST;
	#endif
	#if defined(EINTR)
		case EINTR:  return HAK_EINTR;
	#endif

	#if defined(EPIPE)
		case EPIPE:  return HAK_EPIPE;
	#endif

	#if defined(EAGAIN) && defined(EWOULDBLOCK) && (EAGAIN != EWOULDBLOCK)
		case EAGAIN:
		case EWOULDBLOCK: return HAK_EAGAIN;
	#elif defined(EAGAIN)
		case EAGAIN: return HAK_EAGAIN;
	#elif defined(EWOULDBLOCK)
		case EWOULDBLOCK: return HAK_EAGAIN;
	#endif

	#if defined(EBADF)
		case EBADF: return HAK_EBADHND;
	#endif

	#if defined(EIO)
		case EIO: return HAK_EIOERR;
	#endif

		default: return HAK_ESYSERR;
	}
}

#if defined(_WIN32)
static hak_errnum_t winerr_to_errnum (DWORD errcode)
{
	switch (errcode)
	{
		case ERROR_NOT_ENOUGH_MEMORY:
		case ERROR_OUTOFMEMORY:
			return HAK_ESYSMEM;

		case ERROR_INVALID_PARAMETER:
		case ERROR_INVALID_NAME:
			return HAK_EINVAL;

		case ERROR_INVALID_HANDLE:
			return HAK_EBADHND;

		case ERROR_ACCESS_DENIED:
		case ERROR_SHARING_VIOLATION:
			return HAK_EACCES;

	#if defined(ERROR_IO_PRIVILEGE_FAILED)
		case ERROR_IO_PRIVILEGE_FAILED:
	#endif
		case ERROR_PRIVILEGE_NOT_HELD:
			return HAK_EPERM;

		case ERROR_FILE_NOT_FOUND:
		case ERROR_PATH_NOT_FOUND:
			return HAK_ENOENT;

		case ERROR_ALREADY_EXISTS:
		case ERROR_FILE_EXISTS:
			return HAK_EEXIST;

		case ERROR_BROKEN_PIPE:
			return HAK_EPIPE;

		default:
			return HAK_ESYSERR;
	}
}
#endif

#if defined(__OS2__)
static hak_errnum_t os2err_to_errnum (APIRET errcode)
{
	/* APIRET e */
	switch (errcode)
	{
		case ERROR_NOT_ENOUGH_MEMORY:
			return HAK_ESYSMEM;

		case ERROR_INVALID_PARAMETER:
		case ERROR_INVALID_NAME:
			return HAK_EINVAL;

		case ERROR_INVALID_HANDLE:
			return HAK_EBADHND;

		case ERROR_ACCESS_DENIED:
		case ERROR_SHARING_VIOLATION:
			return HAK_EACCES;

		case ERROR_FILE_NOT_FOUND:
		case ERROR_PATH_NOT_FOUND:
			return HAK_ENOENT;

		case ERROR_ALREADY_EXISTS:
			return HAK_EEXIST;

		/*TODO: add more mappings */
		default:
			return HAK_ESYSERR;
	}
}

#if !defined(TCPV40HDRS)
static hak_errnum_t os2sockerr_to_errnum (int errcode)
{
	switch (errcode)
	{
		case SOCEPERM:  return HAK_EPERM;
		case SOCENOENT: return HAK_ENOENT;
		case SOCEINTR:  return HAK_EINTR;
		case SOCEACCES: return HAK_EACCES;
		case SOCEINVAL: return HAK_EINVAL;
		case SOCENOMEM: return HAK_ESYSMEM;
		case SOCEPIPE:  return HAK_EPIPE;
		default: return HAK_ESYSERR;
	}
}
#endif /* TCPV40HDRS */
#endif /* __OS2__ */

#if defined(macintosh)
static hak_errnum_t macerr_to_errnum (int errcode)
{
	switch (e)
	{
		case notEnoughMemoryErr:
			return HAK_ESYSMEM;
		case paramErr:
			return HAK_EINVAL;

		case qErr: /* queue element not found during deletion */
		case fnfErr: /* file not found */
		case dirNFErr: /* direcotry not found */
		case resNotFound: /* resource not found */
		case resFNotFound: /* resource file not found */
		case nbpNotFound: /* name not found on remove */
			return HAK_ENOENT;

		/*TODO: add more mappings */
		default:
			return HAK_ESYSERR;
	}
}
#endif

hak_errnum_t hak_syserrstrb (hak_t* hak, int syserr_type, int syserr_code, hak_bch_t* buf, hak_oow_t len)
{
	switch (syserr_type)
	{
		case 2: /* specially for os2 */
		#if defined(__OS2__)
			#if defined(TCPV40HDRS)
			if (buf)
			{
				char tmp[64];
				sprintf (tmp, "socket error %d", (int)syserr_code);
				hak_copy_bcstr(buf, len, tmp);
			}
			return HAK_ESYSERR;
			#else
			/* sock_strerror() available in tcpip32.dll only */
			if (buf) hak_copy_bcstr(buf, len, sock_strerror(syserr_code));
			return os2sockerr_to_errnum(syserr_code);
			#endif
		#endif
			/* fall thru for other platforms */

		case 1:
		#if defined(_WIN32)
			if (buf)
			{
				DWORD rc;
				rc = FormatMessageA (
					FORMAT_MESSAGE_FROM_SYSTEM | FORMAT_MESSAGE_IGNORE_INSERTS,
					NULL, syserr_code, MAKELANGID(LANG_NEUTRAL, SUBLANG_DEFAULT),
					buf, len, HAK_NULL
				);
				while (rc > 0 && (buf[rc - 1] == '\r' || buf[rc - 1] == '\n')) buf[--rc] = '\0';
			}
			return winerr_to_errnum(syserr_code);
		#elif defined(__OS2__)
			if (buf)
			{
				char tmp[64];
				sprintf (tmp, "system error %d", (int)syserr_code);
				hak_copy_bcstr(buf, len, tmp);
			}
			return os2err_to_errnum(syserr_code);
		#elif defined(macintosh)
			/* TODO: convert code to string */
			if (buf) hak_copy_bcstr(buf, len, "system error");
			return macerr_to_errnum(syserr_code);
		#else
			/* in other systems, errno is still the native system error code.
			 * fall thru */
		#endif

		case 0:
		#if defined(_WIN32) && defined(__STDC_WANT_SECURE_LIB__) && (__STDC_WANT_SECURE_LIB__ > 0)
			if (buf && len > 0) strerror_s (buf, len, syserr_code);
		#elif defined(HAVE_STRERROR_R)
			if (buf && len > 0)
			{
				/* to work around mess between XSI and GNU strerror_r */
				hak_oow_t x;
				buf[0] = '\0';
				/* cast to hak_oow_t to cater for prototype difference.
				 * one returning int, the other returning a pointer.
				 * x > 1024 in case the XSI version before glibc 2.13 returns
				 * a positive error code upon failure */
				x = (hak_oow_t)strerror_r(syserr_code, buf, len);
				if (x != (hak_oow_t)buf && buf[0] == '\0' && x != 0 && x > 1024 && x != (hak_oow_t)-1)
					hak_copy_bcstr(buf, len, (const hak_bch_t*)x);
			}
		#else
			/* this may be thread unsafe */
			if (buf && len > 0) hak_copy_bcstr(buf, len, strerror(syserr_code));
		#endif
			return errno_to_errnum(syserr_code);
	}

	if (buf) hak_copy_bcstr(buf, len, "system error");
	return HAK_ESYSERR;
}

/* --------------------------------------------------------------------------
 * ASSERTION SUPPORT
 * -------------------------------------------------------------------------- */

#if defined(HAK_BUILD_RELEASE)

static void _assertfail (hak_t* hak, const hak_bch_t* expr, const hak_bch_t* file, hak_oow_t line)
{
	/* do nothing */
}

#else /* defined(HAK_BUILD_RELEASE) */

#if defined(HAK_ENABLE_LIBUNWIND)
#include <libunwind.h>
static void backtrace_stack_frames (hak_t* hak)
{
	unw_cursor_t cursor;
	unw_context_t context;
	int n;

	unw_getcontext(&context);
	unw_init_local(&cursor, &context);

	hak_logbfmt(hak, HAK_LOG_STDERR | HAK_LOG_UNTYPED | HAK_LOG_DEBUG, "[BACKTRACE]\n");
	for (n = 0; unw_step(&cursor) > 0; n++)
	{
		unw_word_t ip, sp, off;
		char symbol[256];

		unw_get_reg (&cursor, UNW_REG_IP, &ip);
		unw_get_reg (&cursor, UNW_REG_SP, &sp);

		if (unw_get_proc_name(&cursor, symbol, HAK_COUNTOF(symbol), &off))
		{
			hak_copy_bcstr(symbol, HAK_COUNTOF(symbol), "<unknown>");
		}

		hak_logbfmt(hak, HAK_LOG_STDERR | HAK_LOG_UNTYPED | HAK_LOG_DEBUG,
			"#%02d ip=0x%*p sp=0x%*p %hs+0x%zu\n",
			n, HAK_SIZEOF(void*) * 2, (void*)ip, HAK_SIZEOF(void*) * 2, (void*)sp, symbol, (hak_oow_t)off);
	}
}
#elif defined(HAVE_BACKTRACE)
#include <execinfo.h>
static void backtrace_stack_frames (hak_t* hak)
{
	void* btarray[128];
	hak_oow_t btsize;
	char** btsyms;

	btsize = backtrace (btarray, HAK_COUNTOF(btarray));
	btsyms = backtrace_symbols (btarray, btsize);
	if (btsyms)
	{
		hak_oow_t i;
		hak_logbfmt(hak, HAK_LOG_STDERR | HAK_LOG_UNTYPED | HAK_LOG_DEBUG, "[BACKTRACE]\n");

		for (i = 0; i < btsize; i++)
		{
			hak_logbfmt(hak, HAK_LOG_STDERR | HAK_LOG_UNTYPED | HAK_LOG_DEBUG, "  %hs\n", btsyms[i]);
		}
		free (btsyms);
	}
}
#else
static void backtrace_stack_frames (hak_t* hak)
{
	/* do nothing. not supported */
}
#endif

static void _assertfail (hak_t* hak, const hak_bch_t* expr, const hak_bch_t* file, hak_oow_t line)
{
	hak_logbfmt(hak, HAK_LOG_STDERR | HAK_LOG_UNTYPED | HAK_LOG_FATAL, "ASSERTION FAILURE: %hs at %hs:%zu\n", expr, file, line);
	backtrace_stack_frames(hak);

#if defined(_WIN32)
	ExitProcess(249);
#elif defined(__OS2__)
	DosExit(EXIT_PROCESS, 249);
#elif defined(__DOS__)
	#if defined(__BORLANDC__) && defined(__DPMI32__)
	_exit(249);
	#else
	{
		union REGS regs;
		regs.h.ah = DOS_EXIT;
		regs.h.al = 249;
		intdos(&regs, &regs);
	}
	#endif
#elif defined(vms) || defined(__vms)
	lib$stop(SS$_ABORT); /* use SS$_OPCCUS instead? */
	/* this won't be reached since lib$stop() terminates the process */
	sys$exit(SS$_ABORT); /* this condition code can be shown with
	                       * 'show symbol $status' from the command-line. */
#elif defined(macintosh)

	ExitToShell();

#else

	kill(getpid(), SIGABRT);
	_exit(1);
#endif
}

#endif /* defined(HAK_BUILD_RELEASE) */

/* -----------------------------------------------------------------
 * POSSIBLY MONOTONIC TIME
 * ----------------------------------------------------------------- */

static void vm_gettime (hak_t* hak, hak_ntime_t* now)
{
#if defined(_WIN32)
	xtn_t* xtn = GET_XTN(hak);
	hak_uint64_t bigsec, bigmsec;

	#if defined(_WIN64) || (defined(_WIN32_WINNT) && (_WIN32_WINNT >= 0x0600))
	if (xtn->get_tick_count64)
	{
		bigmsec = xtn->get_tick_count64();
	}
	else
	{
	#endif
		DWORD msec;

		msec = GetTickCount(); /* this can sustain for 49.7 days */
		if (msec < xtn->tc_last)
		{
			/* i assume the difference is never bigger than 49.7 days */
			/*diff = (HAK_TYPE_MAX(DWORD) - xtn->tc_last) + 1 + msec;*/
			xtn->tc_overflow++;
			bigmsec = ((hak_uint64_t)HAK_TYPE_MAX(DWORD) * xtn->tc_overflow) + msec;
		}
		else bigmsec = msec;
		xtn->tc_last = msec;
	#if defined(_WIN64) || (defined(_WIN32_WINNT) && (_WIN32_WINNT >= 0x0600))
	}
	#endif

	bigsec = HAK_MSEC_TO_SEC(bigmsec);
	bigmsec -= HAK_SEC_TO_MSEC(bigsec);
	HAK_INIT_NTIME(now, bigsec, HAK_MSEC_TO_NSEC(bigmsec));

#elif defined(__OS2__)
	xtn_t* xtn = GET_XTN(hak);
	ULONG msec;

	#if (HAK_SIZEOF_UINT64_T > 0)
	hak_uint64_t bigsec, bigmsec;

/* TODO: use DosTmrQueryTime() and DosTmrQueryFreq()? */
	DosQuerySysInfo(QSV_MS_COUNT, QSV_MS_COUNT, &msec, HAK_SIZEOF(msec)); /* milliseconds */
	/* it must return NO_ERROR */
	if (msec < xtn->tc_last)
	{
		xtn->tc_overflow++;
		bigmsec = ((hak_uint64_t)HAK_TYPE_MAX(ULONG) * xtn->tc_overflow) + msec;
	}
	else bigmsec = msec;
	xtn->tc_last = msec;

	bigsec = HAK_MSEC_TO_SEC(bigmsec);
	bigmsec -= HAK_SEC_TO_MSEC(bigsec);
	HAK_INIT_NTIME(now, bigsec, HAK_MSEC_TO_NSEC(bigmsec));
	#else
	hak_uint32_t bigsec, bigmsec;

	DosQuerySysInfo(QSV_MS_COUNT, QSV_MS_COUNT, &msec, HAK_SIZEOF(msec));
	bigsec = HAK_MSEC_TO_SEC(msec);
	bigmsec = msec - HAK_SEC_TO_MSEC(bigsec);
	if (msec < xtn->tc_last)
	{
		ULONG i;
		hak_uint32_t inc;

		xtn->tc_overflow++;
		inc = HAK_MSEC_TO_SEC(HAK_TYPE_MAX(hak_uint32_t));
		for (i = 0; i < xtn->tc_overflow; i++)
		{
			ULONG max = HAK_TYPE_MAX(hak_uint32_t) - bigsec;
			if (max > inc)
			{
				bigsec = HAK_TYPE_MAX(hak_uint32_t);
				break;
			}
			bigsec += inc;
		}
	}
	HAK_INIT_NTIME(now, bigsec, HAK_MSEC_TO_NSEC(bigmsec));
    #endif

#elif defined(__DOS__)
	xtn_t* xtn = GET_XTN(hak);
	clock_t c, elapsed;
	hak_ntime_t et;

	c = clock();
	elapsed = (c < xtn->tc_last)? (HAK_TYPE_MAX(clock_t) - xtn->tc_last + c + 1): (c - xtn->tc_last);
	xtn->tc_last = c;

	now->sec = c / CLOCKS_PER_SEC;
	#if (CLOCKS_PER_SEC == 100)
		now->nsec = HAK_MSEC_TO_NSEC((c % (clock_t)CLOCKS_PER_SEC) * 10);
	#elif (CLOCKS_PER_SEC == 1000)
		now->nsec = HAK_MSEC_TO_NSEC(c % (clock_t)CLOCKS_PER_SEC);
	#elif (CLOCKS_PER_SEC == 1000000L)
		now->nsec = HAK_USEC_TO_NSEC(c % (clock_t)CLOCKS_PER_SEC);
	#elif (CLOCKS_PER_SEC == 1000000000L)
		now->nsec = (c % (clock_t)CLOCKS_PER_SEC);
	#else
	#	error UNSUPPORTED CLOCKS_PER_SEC
	#endif

	HAK_ADD_NTIME(&xtn->tc_last_ret, &xtn->tc_last_ret, &et);
	*now = xtn->tc_last_ret;

#elif defined(macintosh)
	UnsignedWide tick;
	hak_uint64_t tick64;
	Microseconds (&tick);
	tick64 = *(hak_uint64_t*)&tick;
	HAK_INIT_NTIME(now, HAK_USEC_TO_SEC(tick64), HAK_USEC_TO_NSEC(tick64));
#elif defined(HAVE_CLOCK_GETTIME) && defined(CLOCK_MONOTONIC)
	struct timespec ts;
	clock_gettime (CLOCK_MONOTONIC, &ts);
	HAK_INIT_NTIME(now, ts.tv_sec, ts.tv_nsec);
#elif defined(HAVE_CLOCK_GETTIME) && defined(CLOCK_REALTIME)
	struct timespec ts;
	clock_gettime (CLOCK_REALTIME, &ts);
	HAK_INIT_NTIME(now, ts.tv_sec, ts.tv_nsec);
#else
	struct timeval tv;
	gettimeofday (&tv, HAK_NULL);
	HAK_INIT_NTIME(now, tv.tv_sec, HAK_USEC_TO_NSEC(tv.tv_usec));
#endif
}

/* -----------------------------------------------------------------
 * IO MULTIPLEXING
 * ----------------------------------------------------------------- */

#if defined(USE_THREAD) && (defined(USE_POLL) || defined(USE_SELECT))
/* Kick the io thread out of poll()/select().
 *
 * these two backends wait on a snapshot of the registry, so a descriptor
 * registered or unregistered by the vm while the thread is blocked does not
 * take effect until the current wait expires - up to the 10 second timeout in
 * iothr_main(). The vm would sit there waiting for input on a descriptor the
 * multiplexer is not even watching yet. The kernel-object backends (devpoll,
 * kqueue, epoll) need none of this because the registration itself lands in
 * the object the thread is blocked on.
 *
 * iothr.p[0] is registered for input, so one byte here makes the wait return
 * at once and the next round re-snapshots. Anything other than 'Q' is drained
 * and ignored by the dispatch loop in vm_muxwait().
 *
 * called from the vm thread with no registry lock held: the pipe is
 * non-blocking, and a full pipe (EAGAIN) already means a wake is pending. */
static void wake_iothr (hak_t* hak)
{
	xtn_t* xtn = GET_XTN(hak);
	if (xtn->iothr.up && !xtn->iothr.abort) write(xtn->iothr.p[1], "W", 1);
}
#else
#	define wake_iothr(hak) ((void)0)
#endif

static int _add_poll_fd (hak_t* hak, int fd, int event_mask)
{
#if defined(USE_DEVPOLL)
	xtn_t* xtn = GET_XTN(hak);
	struct pollfd ev;

	HAK_ASSERT(hak, xtn->ep >= 0);
	ev.fd = fd;
	ev.events = event_mask;
	ev.revents = 0;
	if (write(xtn->ep, &ev, HAK_SIZEOF(ev)) != HAK_SIZEOF(ev))
	{
		hak_seterrwithsyserr(hak, 0, errno);
		HAK_DEBUG2(hak, "Cannot add file descriptor %d to devpoll - %hs\n", fd, strerror(errno));
		return -1;
	}

	return 0;

#elif defined(USE_KQUEUE)
	xtn_t* xtn = GET_XTN(hak);
	struct kevent ev;
	hak_oow_t rindex, roffset;
	hak_oow_t rv = 0;

	rindex = (hak_oow_t)fd / (HAK_BITSOF(hak_oow_t) >> 1);
	roffset = ((hak_oow_t)fd << 1) % HAK_BITSOF(hak_oow_t);

	if (rindex >= xtn->ev.reg.capa)
	{
		hak_oow_t* tmp;
		hak_oow_t newcapa;

		HAK_STATIC_ASSERT(HAK_SIZEOF(*tmp) == HAK_SIZEOF(*xtn->ev.reg.ptr));

		newcapa = rindex + 1;
		newcapa = HAK_ALIGN_POW2(newcapa, 16);

		tmp = (hak_oow_t*)hak_reallocmem(hak, xtn->ev.reg.ptr, newcapa * HAK_SIZEOF(*tmp));
		if (!tmp)
		{
			const hak_ooch_t* oldmsg = hak_backuperrmsg(hak);
			hak_seterrbfmt(hak, HAK_ESYSERR, "unable to add file descriptor %d to kqueue - %js", fd, oldmsg);
			HAK_DEBUG1(hak, "%js", hak_geterrmsg(hak));
			return -1;
		}

		HAK_MEMSET(&tmp[xtn->ev.reg.capa], 0, (newcapa - xtn->ev.reg.capa) * HAK_SIZEOF(*tmp));
		xtn->ev.reg.ptr = tmp;
		xtn->ev.reg.capa = newcapa;
	}

	if (event_mask & XPOLLIN)
	{
		/*EV_SET (&ev, fd, EVFILT_READ, EV_ADD | EV_CLEAR, 0, 0, 0);*/
		HAK_MEMSET(&ev, 0, HAK_SIZEOF(ev));
		ev.ident = fd;
		ev.flags = EV_ADD;
	#if defined(USE_THREAD)
		ev.flags |= EV_CLEAR; /* EV_CLEAR for edge trigger? */
	#endif
		ev.filter = EVFILT_READ;
		if (kevent(xtn->ep, &ev, 1, HAK_NULL, 0, HAK_NULL) == -1)
		{
			hak_seterrwithsyserr(hak, 0, errno);
			HAK_DEBUG2(hak, "Cannot add file descriptor %d to kqueue for read - %hs\n", fd, strerror(errno));
			return -1;
		}

		rv |= 1;
	}
	if (event_mask & XPOLLOUT)
	{
		/*EV_SET (&ev, fd, EVFILT_WRITE, EV_ADD | EV_CLEAR, 0, 0, 0);*/
		HAK_MEMSET(&ev, 0, HAK_SIZEOF(ev));
		ev.ident = fd;
		ev.flags = EV_ADD;
	#if defined(USE_THREAD)
		ev.flags |= EV_CLEAR; /* EV_CLEAR for edge trigger? */
	#endif
		ev.filter = EVFILT_WRITE;
		if (kevent(xtn->ep, &ev, 1, HAK_NULL, 0, HAK_NULL) == -1)
		{
			hak_seterrwithsyserr(hak, 0, errno);
			HAK_DEBUG2(hak, "Cannot add file descriptor %d to kqueue for write - %hs\n", fd, strerror(errno));

			if (event_mask & XPOLLIN)
			{
				HAK_MEMSET(&ev, 0, HAK_SIZEOF(ev));
				ev.ident = fd;
				ev.flags = EV_DELETE;
				ev.filter = EVFILT_READ;
				kevent(xtn->ep, &ev, 1, HAK_NULL, 0, HAK_NULL);
			}
			return -1;
		}

		rv |= 2;
	}

	HAK_SETBITS (hak_oow_t, xtn->ev.reg.ptr[rindex], roffset, 2, rv);
	return 0;

#elif defined(USE_EPOLL)
	xtn_t* xtn = GET_XTN(hak);
	struct epoll_event ev;

	HAK_ASSERT(hak, xtn->ep >= 0);
	HAK_MEMSET(&ev, 0, HAK_SIZEOF(ev));
	/* [IMPORTANT] level-triggered, which is epoll's default and is what every
	 * other backend here does. Edge-triggered would oblige every reader to
	 * drain a descriptor to EAGAIN before waiting again, because no further
	 * event is raised while data it left behind simply sits there - a reader
	 * that takes one bufferful per wakeup stops being woken and hangs with
	 * the rest of the data still queued.
	 *
	 * The io thread cannot spin on the repeated reports that level-triggering
	 * brings: iothr_main() only polls when xtn->ev.len <= 0, and otherwise
	 * waits on xtn->ev.cnd until the vm has drained the batch. USE_POLL and
	 * USE_SELECT are level-triggered and run under that same discipline. */
	ev.events = event_mask;
	/*ev.data.ptr = (void*)event_data;*/
	ev.data.fd = fd;
	if (epoll_ctl(xtn->ep, EPOLL_CTL_ADD, fd, &ev) == -1)
	{
		hak_seterrwithsyserr(hak, 0, errno);
		HAK_DEBUG2(hak, "Cannot add file descriptor %d to epoll - %hs\n", fd, strerror(errno));
		return -1;
	}
	return 0;

#elif defined(USE_POLL)
	xtn_t* xtn = GET_XTN(hak);

	MUTEX_LOCK(&xtn->ev.reg.pmtx);
	if (xtn->ev.reg.len >= xtn->ev.reg.capa)
	{
		struct pollfd* tmp, * tmp2;
		hak_oow_t newcapa;

		newcapa = HAK_ALIGN_POW2 (xtn->ev.reg.len + 1, 256);
		tmp = (struct pollfd*)hak_reallocmem(hak, xtn->ev.reg.ptr, newcapa * HAK_SIZEOF(*tmp));
		tmp2 = (struct pollfd*)hak_reallocmem(hak, xtn->ev.buf, newcapa * HAK_SIZEOF(*tmp2));
		if (!tmp || !tmp2)
		{
			HAK_DEBUG2(hak, "Cannot add file descriptor %d to poll - %hs\n", fd, strerror(errno));
			MUTEX_UNLOCK(&xtn->ev.reg.pmtx);
			if (tmp) hak_freemem(hak, tmp);
			return -1;
		}

		xtn->ev.reg.ptr = tmp;
		xtn->ev.reg.capa = newcapa;

		xtn->ev.buf = tmp2;
	}

	xtn->ev.reg.ptr[xtn->ev.reg.len].fd = fd;
	xtn->ev.reg.ptr[xtn->ev.reg.len].events = event_mask;
	xtn->ev.reg.ptr[xtn->ev.reg.len].revents = 0;
	xtn->ev.reg.len++;
	xtn->ev.reg.epoch++;
	MUTEX_UNLOCK(&xtn->ev.reg.pmtx);

	wake_iothr(hak);
	return 0;

#elif defined(USE_SELECT)
	xtn_t* xtn = GET_XTN(hak);

	MUTEX_LOCK(&xtn->ev.reg.smtx);
	if (event_mask & XPOLLIN)
	{
		FD_SET (fd, &xtn->ev.reg.rfds);
		if (fd > xtn->ev.reg.maxfd) xtn->ev.reg.maxfd = fd;
	}
	if (event_mask & XPOLLOUT)
	{
		FD_SET (fd, &xtn->ev.reg.wfds);
		if (fd > xtn->ev.reg.maxfd) xtn->ev.reg.maxfd = fd;
	}
	xtn->ev.reg.epoch++;
	MUTEX_UNLOCK(&xtn->ev.reg.smtx);

	wake_iothr(hak);
	return 0;

#else

	HAK_DEBUG1(hak, "Cannot add file descriptor %d to poll - not implemented\n", fd);
	hak_seterrnum(hak, HAK_ENOIMPL);
	return -1;
#endif

}

static int _del_poll_fd (hak_t* hak, int fd)
{
#if defined(USE_DEVPOLL)
	xtn_t* xtn = GET_XTN(hak);
	struct pollfd ev;

	HAK_ASSERT(hak, xtn->ep >= 0);
	ev.fd = fd;
	ev.events = POLLREMOVE;
	ev.revents = 0;
	if (write(xtn->ep, &ev, HAK_SIZEOF(ev)) != HAK_SIZEOF(ev))
	{
		hak_seterrwithsyserr(hak, 0, errno);
		HAK_DEBUG2(hak, "Cannot remove file descriptor %d from devpoll - %hs\n", fd, strerror(errno));
		return -1;
	}

	return 0;

#elif defined(USE_KQUEUE)
	xtn_t* xtn = GET_XTN(hak);
	hak_oow_t rindex, roffset;
	int rv;
	struct kevent ev;

	rindex = (hak_oow_t)fd / (HAK_BITSOF(hak_oow_t) >> 1);
	roffset = ((hak_oow_t)fd << 1) % HAK_BITSOF(hak_oow_t);

	if (rindex >= xtn->ev.reg.capa)
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "unknown file descriptor %d", fd);
		HAK_DEBUG2(hak, "Cannot remove file descriptor %d from kqueue - %js\n", fd, hak_geterrmsg(hak));
		return -1;
	};

	rv = HAK_GETBITS(hak_oow_t, xtn->ev.reg.ptr[rindex], roffset, 2);

	if (rv & 1)
	{
		/*EV_SET(&ev, fd, EVFILT_READ, EV_DELETE, 0, 0, 0);*/
		HAK_MEMSET(&ev, 0, HAK_SIZEOF(ev));
		ev.ident = fd;
		ev.flags = EV_DELETE;
		ev.filter = EVFILT_READ;
		kevent(xtn->ep, &ev, 1, HAK_NULL, 0, HAK_NULL);
		/* no error check for now */
	}

	if (rv & 2)
	{
		/*EV_SET(&ev, fd, EVFILT_WRITE, EV_DELETE, 0, 0, 0);*/
		HAK_MEMSET(&ev, 0, HAK_SIZEOF(ev));
		ev.ident = fd;
		ev.flags = EV_DELETE;
		ev.filter = EVFILT_WRITE;
		kevent(xtn->ep, &ev, 1, HAK_NULL, 0, HAK_NULL);
		/* no error check for now */
	}

	HAK_SETBITS(hak_oow_t, xtn->ev.reg.ptr[rindex], roffset, 2, 0);
	return 0;

#elif defined(USE_EPOLL)
	xtn_t* xtn = GET_XTN(hak);
	struct epoll_event ev;

	HAK_ASSERT(hak, xtn->ep >= 0);
	HAK_MEMSET(&ev, 0, HAK_SIZEOF(ev));
	if (epoll_ctl(xtn->ep, EPOLL_CTL_DEL, fd, &ev) == -1)
	{
		hak_seterrwithsyserr(hak, 0, errno);
		HAK_DEBUG2(hak, "Cannot remove file descriptor %d from epoll - %hs\n", fd, strerror(errno));
		return -1;
	}
	return 0;

#elif defined(USE_POLL)
	xtn_t* xtn = GET_XTN(hak);
	hak_oow_t i;

	/* TODO: performance boost. no linear search */
	MUTEX_LOCK(&xtn->ev.reg.pmtx);
	for (i = 0; i < xtn->ev.reg.len; i++)
	{
		if (xtn->ev.reg.ptr[i].fd == fd)
		{
			xtn->ev.reg.len--;
			HAK_MEMMOVE(&xtn->ev.reg.ptr[i], &xtn->ev.reg.ptr[i+1], (xtn->ev.reg.len - i) * HAK_SIZEOF(*xtn->ev.reg.ptr));
			xtn->ev.reg.epoch++;
			MUTEX_UNLOCK(&xtn->ev.reg.pmtx);

			/* wake on delete too, not just on add. the epoch bump above
			 * already stops a stale result from being dispatched, but until
			 * the thread re-snapshots it keeps waiting on a descriptor the vm
			 * has dropped - and the pending epoch mismatch discards the next
			 * batch whole, however genuine the rest of it is. */
			wake_iothr(hak);
			return 0;
		}
	}
	MUTEX_UNLOCK(&xtn->ev.reg.pmtx);

	HAK_DEBUG1(hak, "Cannot remove file descriptor %d from poll - not found\n", fd);
	hak_seterrnum(hak, HAK_ENOENT);
	return -1;

#elif defined(USE_SELECT)
	xtn_t* xtn = GET_XTN(hak);

	MUTEX_LOCK(&xtn->ev.reg.smtx);
	FD_CLR (fd, &xtn->ev.reg.rfds);
	FD_CLR (fd, &xtn->ev.reg.wfds);
	if (fd >= xtn->ev.reg.maxfd)
	{
		int i;
		/* TODO: any way to make this search faster or to do without the search like this */
		for (i = fd - 1; i >= 0; i--)
		{
			if (FD_ISSET(i, &xtn->ev.reg.rfds) || FD_ISSET(i, &xtn->ev.reg.wfds)) break;
		}
		xtn->ev.reg.maxfd = i;
	}
	xtn->ev.reg.epoch++;
	MUTEX_UNLOCK(&xtn->ev.reg.smtx);

	wake_iothr(hak);
	return 0;

#else
	HAK_DEBUG1(hak, "Cannot remove file descriptor %d from poll - not implemented\n", fd);
	hak_seterrnum(hak, HAK_ENOIMPL);
	return -1;
#endif
}


static int _mod_poll_fd (hak_t* hak, int fd, int event_mask)
{
#if defined(USE_DEVPOLL)

	if (_del_poll_fd(hak, fd) <= -1) return -1;

	if (_add_poll_fd(hak, fd, event_mask) <= -1)
	{
		/* TODO: any good way to rollback successful deletion? */
		return -1;
	}

	return 0;
#elif defined(USE_KQUEUE)
	xtn_t* xtn = GET_XTN(hak);
	hak_oow_t rindex, roffset;
	int rv, newrv;
	struct kevent ev;

	rindex = (hak_oow_t)fd / (HAK_BITSOF(hak_oow_t) >> 1);
	roffset = ((hak_oow_t)fd << 1) % HAK_BITSOF(hak_oow_t);

	if (rindex >= xtn->ev.reg.capa)
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "unknown file descriptor %d", fd);
		HAK_DEBUG2(hak, "Cannot modify file descriptor %d in kqueue - %js\n", fd, hak_geterrmsg(hak));
		return -1;
	};

	rv = HAK_GETBITS(hak_oow_t, xtn->ev.reg.ptr[rindex], roffset, 2);
	newrv = rv; /* start from what is registered; each branch below applies its own diff */

	if (rv & 1)
	{
		if (!(event_mask & XPOLLIN))
		{
			HAK_MEMSET(&ev, 0, HAK_SIZEOF(ev));
			ev.ident = fd;
			ev.flags = EV_DELETE;
			ev.filter = EVFILT_READ;
			if (kevent(xtn->ep, &ev, 1, HAK_NULL, 0, HAK_NULL) == -1) goto kqueue_syserr;

			newrv &= ~1;
		}
	}
	else
	{
		if (event_mask & XPOLLIN)
		{
			HAK_MEMSET(&ev, 0, HAK_SIZEOF(ev));
			ev.ident = fd;
			ev.flags = EV_ADD;
		#if defined(USE_THREAD)
			ev.flags |= EV_CLEAR; /* EV_CLEAR for edge trigger? */
		#endif
			ev.filter = EVFILT_READ;
			if (kevent(xtn->ep, &ev, 1, HAK_NULL, 0, HAK_NULL) == -1) goto kqueue_syserr;

			newrv |= 1;
		}
	}

	if (rv & 2)
	{
		if (!(event_mask & XPOLLOUT))
		{
			HAK_MEMSET(&ev, 0, HAK_SIZEOF(ev));
			ev.ident = fd;
			ev.flags = EV_DELETE;
			ev.filter = EVFILT_WRITE;
			/* there is no operation rollback for the (rv & 1) case.
			 * the rollback action may fail again even if i try it */
			if (kevent(xtn->ep, &ev, 1, HAK_NULL, 0, HAK_NULL) == -1) goto kqueue_syserr;

			newrv &= ~2;
		}
	}
	else
	{
		if (event_mask & XPOLLOUT)
		{
			HAK_MEMSET(&ev, 0, HAK_SIZEOF(ev));
			ev.ident = fd;
			ev.flags = EV_ADD;
		#if defined(USE_THREAD)
			ev.flags |= EV_CLEAR; /* EV_CLEAR for edge trigger? */
		#endif
			ev.filter = EVFILT_WRITE;

			/* there is no operation rollback for the (rv & 1) case.
			 * the rollback action may fail again even if i try it */
			if (kevent(xtn->ep, &ev, 1, HAK_NULL, 0, HAK_NULL) == -1) goto kqueue_syserr;

			newrv |= 2;
		}
	}

	HAK_SETBITS (hak_oow_t, xtn->ev.reg.ptr[rindex], roffset, 2, newrv);
	return 0;

kqueue_syserr:
	hak_seterrwithsyserr(hak, 0, errno);
	HAK_DEBUG2(hak, "Cannot modify file descriptor %d in kqueue - %hs\n", fd, strerror(errno));
	return -1;

#elif defined(USE_EPOLL)
	xtn_t* xtn = GET_XTN(hak);
	struct epoll_event ev;

	HAK_ASSERT(hak, xtn->ep >= 0);
	HAK_MEMSET(&ev, 0, HAK_SIZEOF(ev));
	/* level-triggered, to match the registration above */
	ev.events = event_mask;
	ev.data.fd = fd;
	if (epoll_ctl(xtn->ep, EPOLL_CTL_MOD, fd, &ev) == -1)
	{
		hak_seterrwithsyserr(hak, 0, errno);
		HAK_DEBUG2(hak, "Cannot modify file descriptor %d in epoll - %hs\n", fd, strerror(errno));
		return -1;
	}

	return 0;

#elif defined(USE_POLL)

	xtn_t* xtn = GET_XTN(hak);
	hak_oow_t i;

	MUTEX_LOCK(&xtn->ev.reg.pmtx);
	for (i = 0; i < xtn->ev.reg.len; i++)
	{
		if (xtn->ev.reg.ptr[i].fd == fd)
		{
			/* modify in place. shifting the tail down the way a delete does
			 * would drop the entry at i+1 - it lands on i and is overwritten
			 * right after - and leave a stale duplicate in the last slot,
			 * since len does not change. */
			xtn->ev.reg.ptr[i].events = event_mask;
			xtn->ev.reg.ptr[i].revents = 0;
			/* the direction changed, so a result computed from the old mask
			 * must not be dispatched. see the epoch check in iothr_main(). */
			xtn->ev.reg.epoch++;
			MUTEX_UNLOCK(&xtn->ev.reg.pmtx);

			wake_iothr(hak);
			return 0;
		}
	}
	MUTEX_UNLOCK(&xtn->ev.reg.pmtx);

	HAK_DEBUG1(hak, "Cannot modify file descriptor %d in poll - not found\n", fd);
	hak_seterrnum(hak, HAK_ENOENT);
	return -1;

#elif defined(USE_SELECT)

	xtn_t* xtn = GET_XTN(hak);

	MUTEX_LOCK(&xtn->ev.reg.smtx);
	HAK_ASSERT(hak, fd <= xtn->ev.reg.maxfd);

	if (event_mask & XPOLLIN)
		FD_SET(fd, &xtn->ev.reg.rfds);
	else
		FD_CLR(fd, &xtn->ev.reg.rfds);

	if (event_mask & XPOLLOUT)
		FD_SET(fd, &xtn->ev.reg.wfds);
	else
		FD_CLR(fd, &xtn->ev.reg.wfds);

	xtn->ev.reg.epoch++;
	MUTEX_UNLOCK(&xtn->ev.reg.smtx);

	wake_iothr(hak);
	return 0;

#else
	HAK_DEBUG1(hak, "Cannot modify file descriptor %d in poll - not implemented\n", fd);
	hak_seterrnum(hak, HAK_ENOIMPL);
	return -1;
#endif
}

#if defined(USE_THREAD)

#if defined(USE_KQUEUE)
	/* kqueue reports one filter per event rather than a mask, so it has no
	 * MUXEVT_MASK - the entry is kept or dropped whole. */
#	define MUXEVT_FD(e)   ((int)(e).ident)
#elif defined(USE_DEVPOLL) || defined(USE_POLL)
#	define MUXEVT_FD(e)   ((e).fd)
#	define MUXEVT_MASK(e) ((e).revents)
#elif defined(USE_EPOLL)
#	define MUXEVT_FD(e)   ((e).data.fd)
#	define MUXEVT_MASK(e) ((e).events)
#elif defined(USE_SELECT)
#	define MUXEVT_FD(e)   ((e).fd)
#	define MUXEVT_MASK(e) ((e).events)
#else
#	error UNSUPPORTED
#endif

/* Drop multiplexer events already sitting in the buffer for this descriptor.
 *
 * iothr_main() reads events straight into xtn->ev.buf and publishes ev.len;
 * the VM consumes them later. Removing a descriptor from the underlying
 * multiplexer therefore does not reach events that have already been handed
 * back. If the descriptor is then closed and its number reused before the VM
 * drains the buffer - which sys.popen/sys.pclose does on every call - the
 * stale event is dispatched against whatever now owns that number: a semaphore
 * is signalled for a descriptor that was never ready, and the read that
 * follows answers nothing. See t/mux-01.hak.
 *
 * Must not be called from inside the dispatch loop in vm_muxwait(). That loop
 * caches ev.len and would walk entries this function compacts away. Nothing
 * does today - signalling a semaphore only makes a process runnable, it does
 * not run hak code - but the loop has no defence if that ever changes. */
static void purge_muxevts (hak_t* hak, int fd, int keep_mask)
{
	xtn_t* xtn = GET_XTN(hak);
	hak_oow_t i, j;
#if defined(USE_KQUEUE)
	int dir_mask;
#else
	int drop = (XPOLLIN | XPOLLOUT) & ~keep_mask;
#endif

	MUTEX_LOCK(&xtn->ev.mtx);

	for (i = 0, j = 0; i < xtn->ev.len; i++)
	{
		if (MUXEVT_FD(xtn->ev.buf[i]) == fd)
		{
			if (!keep_mask) continue; /* nothing registered survives */
		#if defined(USE_KQUEUE)
			dir_mask = 0;
			/* it's "if .. else if" because kqueue filter is either READ or WRITE.
			 * the flags field which can set with EV_EOF or EV_ERROR is not used here */
			if (xtn->ev.buf[i].filter == EVFILT_READ) dir_mask |= XPOLLIN;
			else if (xtn->ev.buf[i].filter == EVFILT_WRITE) dir_mask |= XPOLLOUT;
			if (!(dir_mask & keep_mask)) continue;
		#else
			MUXEVT_MASK(xtn->ev.buf[i]) &= ~drop;
			if (!(MUXEVT_MASK(xtn->ev.buf[i]) & (XPOLLIN | XPOLLOUT | XPOLLERR | XPOLLHUP))) continue;
		#endif
		}

		if (j != i) xtn->ev.buf[j] = xtn->ev.buf[i];
		j++;
	}

	if (j != xtn->ev.len)
	{
		xtn->ev.len = j;
		if (j <= 0) pthread_cond_signal(&xtn->ev.cnd); // TODO: use a generic wrapper??
	}
	MUTEX_UNLOCK(&xtn->ev.mtx);

}
#endif

static int vm_muxadd (hak_t* hak, hak_ooi_t io_handle, hak_ooi_t mask)
{
	int event_mask;

	event_mask = 0;
	if (mask & HAK_SEMAPHORE_IO_MASK_INPUT) event_mask |= XPOLLIN;
	if (mask & HAK_SEMAPHORE_IO_MASK_OUTPUT) event_mask |= XPOLLOUT;

	if (event_mask == 0)
	{
		HAK_DEBUG2(hak, "<vm_muxadd> Invalid semaphore mask %zd on handle %zd\n", mask, io_handle);
		hak_seterrbfmt(hak, HAK_EINVAL, "invalid semaphore mask %zd on handle %zd", mask, io_handle);
		return -1;
	}

	return _add_poll_fd(hak, io_handle, event_mask);
}

static int vm_muxmod (hak_t* hak, hak_ooi_t io_handle, hak_ooi_t mask)
{
	int event_mask;
	int n;

	event_mask = 0;
	if (mask & HAK_SEMAPHORE_IO_MASK_INPUT) event_mask |= XPOLLIN;
	if (mask & HAK_SEMAPHORE_IO_MASK_OUTPUT) event_mask |= XPOLLOUT;

	if (event_mask == 0)
	{
		HAK_DEBUG2(hak, "<vm_muxadd> Invalid semaphore mask %zd on handle %zd\n", mask, io_handle);
		hak_seterrbfmt(hak, HAK_EINVAL, "invalid semaphore mask %zd on handle %zd", mask, io_handle);
		return -1;
	}

	n = _mod_poll_fd(hak, io_handle, event_mask);

#if defined(USE_THREAD)
	purge_muxevts(hak, (int)io_handle, event_mask);
#endif

	return n;
}

static int vm_muxdel (hak_t* hak, hak_ooi_t io_handle)
{
	int n;

	n = _del_poll_fd(hak, io_handle);

#if defined(USE_THREAD)
	/* purge after the descriptor is out of the multiplexer, so nothing new can
	 * be queued for it behind us - and unconditionally, because a failed
	 * delete does not make a buffered event any less stale.
	 * delete_sem_from_sem_io_tuple() carries on regardless when force is set.
	 */
	purge_muxevts(hak, (int)io_handle, 0);
#endif
	return n;
}

#if defined(USE_THREAD)
static void* iothr_main (void* arg)
{
	hak_t* hak = (hak_t*)arg;
	xtn_t* xtn = GET_XTN(hak);

	/*while (!hak->abort_req)*/
	while (!xtn->iothr.abort)
	{
		if (xtn->ev.len <= 0) /* TODO: no mutex needed for this check? */
		{
			int n;
		#if defined(USE_DEVPOLL)
			struct dvpoll dvp;
		#elif defined(USE_KQUEUE)
			struct timespec ts;
		#elif defined(USE_POLL)
			hak_oow_t nfds;
			hak_oow_t epoch;
		#elif defined(USE_SELECT)
			struct timeval tv;
			fd_set rfds;
			fd_set wfds;
			int maxfd;
			hak_oow_t epoch;
		#endif

		poll_for_event:

		#if defined(USE_DEVPOLL)
			dvp.dp_timeout = 10000; /* milliseconds */
			dvp.dp_fds = xtn->ev.buf;
			dvp.dp_nfds = HAK_COUNTOF(xtn->ev.buf);
			n = ioctl(xtn->ep, DP_POLL, &dvp);
		#elif defined(USE_KQUEUE)
			ts.tv_sec = 10;
			ts.tv_nsec = 0;
			n = kevent(xtn->ep, HAK_NULL, 0, xtn->ev.buf, HAK_COUNTOF(xtn->ev.buf), &ts);
			/* n == 0: timeout
			 * n == -1: error */
		#elif defined(USE_EPOLL)
			n = epoll_wait(xtn->ep, xtn->ev.buf, HAK_COUNTOF(xtn->ev.buf), 10000); /* TODO: make this timeout value in the io thread */
		#elif defined(USE_POLL)
			MUTEX_LOCK(&xtn->ev.reg.pmtx);
			HAK_MEMCPY(xtn->ev.buf, xtn->ev.reg.ptr, xtn->ev.reg.len * HAK_SIZEOF(*xtn->ev.buf));
			nfds = xtn->ev.reg.len;
			epoch = xtn->ev.reg.epoch;
			MUTEX_UNLOCK(&xtn->ev.reg.pmtx);

			n = hak_sys_poll(&xtn->pollctx, xtn->ev.buf, nfds, 10000);

			/* poll() worked on the copy taken above, so unregistering a
			 * descriptor while it was blocked could not withdraw it from the
			 * call. If the registry changed meanwhile, a returned descriptor
			 * may no longer be the one that was registered - the number can
			 * have been closed and handed to a different pipe already - and
			 * dispatching it would signal a semaphore for something that was
			 * never ready. Drop the whole batch instead: poll() is level
			 * triggered, so whatever is genuinely ready is reported again by
			 * the next call and nothing is lost. */
			MUTEX_LOCK(&xtn->ev.reg.pmtx);
			if (epoch != xtn->ev.reg.epoch) n = 0; /* to report nothing */
			MUTEX_UNLOCK(&xtn->ev.reg.pmtx);
			if (n > 0)
			{
				/* compact the return buffer as poll() doesn't */
				hak_oow_t i, j;
				for (i = 0, j = 0; i < nfds && j < n; i++)
				{
					if (xtn->ev.buf[i].revents)
					{
						if (j != i) xtn->ev.buf[j] = xtn->ev.buf[i];
						j++;
					}
				}
				n = j;
			}
		#elif defined(USE_SELECT)
			tv.tv_sec = 10;
			tv.tv_usec = 0;
			MUTEX_LOCK(&xtn->ev.reg.smtx);
			maxfd = xtn->ev.reg.maxfd;
			HAK_MEMCPY(&rfds, &xtn->ev.reg.rfds, HAK_SIZEOF(rfds));
			HAK_MEMCPY(&wfds, &xtn->ev.reg.wfds, HAK_SIZEOF(wfds));
			epoch = xtn->ev.reg.epoch;
			MUTEX_UNLOCK(&xtn->ev.reg.smtx);
			n = select(maxfd + 1, &rfds, &wfds, HAK_NULL, &tv);

			/* the registry changed while select() held a copy of it - the
			 * result may name a descriptor that is no longer the one that was
			 * registered. drop the batch; select() is level triggered, so
			 * anything genuinely ready comes back on the next call. */
			MUTEX_LOCK(&xtn->ev.reg.smtx);
			if (epoch != xtn->ev.reg.epoch) n = 0; /* to report nothing */
			MUTEX_UNLOCK(&xtn->ev.reg.smtx);
			if (n > 0)
			{
				int fd, count = 0;
				for (fd = 0; fd <= maxfd; fd++)
				{
					int events = 0;
					if (FD_ISSET(fd, &rfds)) events |= XPOLLIN;
					if (FD_ISSET(fd, &wfds)) events |= XPOLLOUT;

					if (events)
					{
						HAK_ASSERT(hak, count < HAK_COUNTOF(xtn->ev.buf));
						xtn->ev.buf[count].fd = fd;
						xtn->ev.buf[count].events = events;
						count++;
					}
				}

				n = count;
				HAK_ASSERT(hak, n > 0);
			}
		#endif

			MUTEX_LOCK(&xtn->ev.mtx);
			if (n <= -1)
			{
				/* TODO: don't use HAK_DEBUG2. it's not thread safe... */
				/* the following call has a race-condition issue when called in this separate thread */
				/*HAK_DEBUG2(hak, "Warning: multiplexer wait failure - %d, %hs\n", errno, strerror(errno));*/
			}
			else if (n > 0)
			{
				xtn->ev.len = n;
			}
			pthread_cond_signal(&xtn->ev.cnd2);
			MUTEX_UNLOCK(&xtn->ev.mtx);
		}
		else
		{
			/* the event buffer has not been emptied yet */
			struct timespec ts;

			MUTEX_LOCK(&xtn->ev.mtx);
			if (xtn->ev.len <= 0)
			{
				/* it got emptied between the if check and pthread_mutex_lock() above */
				MUTEX_UNLOCK(&xtn->ev.mtx);
				goto poll_for_event;
			}

		#if defined(HAVE_CLOCK_GETTIME) && defined(CLOCK_REALTIME)
			clock_gettime(CLOCK_REALTIME, &ts);
		#else
			{
				struct timeval tv;
				gettimeofday(&tv, HAK_NULL);
				ts.tv_sec = tv.tv_sec;
				ts.tv_nsec = HAK_USEC_TO_NSEC(tv.tv_usec);
			}
		#endif
			ts.tv_sec += 10;
			pthread_cond_timedwait(&xtn->ev.cnd, &xtn->ev.mtx, &ts);
			MUTEX_UNLOCK(&xtn->ev.mtx);
		}

		/*sched_yield ();*/
	}

	return HAK_NULL;
}
#endif

static void vm_muxwait (hak_t* hak, const hak_ntime_t* dur, hak_vmprim_muxwait_cb_t muxwcb)
{
	xtn_t* xtn = GET_XTN(hak);

#if defined(USE_THREAD)
	int n;

	/* create a thread if mux wait is started at least once. */
	if (!xtn->iothr.up)
	{
		xtn->iothr.up = 1;
		if (pthread_create(&xtn->iothr.thr, HAK_NULL, iothr_main, hak) != 0)
		{
			HAK_LOG2 (hak, HAK_LOG_WARN, "Warning: pthread_create failure - %d, %hs\n", errno, strerror(errno));
			xtn->iothr.up = 0;
/* TODO: switch to the non-threaded mode? */
		}
	}

	if (xtn->iothr.abort) return;

	if (xtn->ev.len <= 0)
	{
		struct timespec ts;
		hak_ntime_t ns;

		if (!dur) return; /* immediate check is requested. and there is no event */

	#if defined(HAVE_CLOCK_GETTIME) && defined(CLOCK_REALTIME)
		clock_gettime(CLOCK_REALTIME, &ts);
		ns.sec = ts.tv_sec;
		ns.nsec = ts.tv_nsec;
	#else
		{
			struct timeval tv;
			gettimeofday(&tv, HAK_NULL);
			ns.sec = tv.tv_sec;
			ns.nsec = HAK_USEC_TO_NSEC(tv.tv_usec);
		}
	#endif
		HAK_ADD_NTIME(&ns, &ns, dur);
		ts.tv_sec = ns.sec;
		ts.tv_nsec = ns.nsec;

		MUTEX_LOCK(&xtn->ev.mtx);
		if (xtn->ev.len <= 0)
		{
			/* the event buffer is still empty */
			pthread_cond_timedwait(&xtn->ev.cnd2, &xtn->ev.mtx, &ts);
		}
		MUTEX_UNLOCK(&xtn->ev.mtx);
	}

	n = xtn->ev.len;

	if (n > 0)
	{
		do
		{
			--n;

			if (MUXEVT_FD(xtn->ev.buf[n]) == xtn->iothr.p[0])
			{
				hak_uint8_t u8;
				while (read(xtn->iothr.p[0], &u8, HAK_SIZEOF(u8)) > 0)
				{
					/* consume as much as possible */;
					if (u8 == 'Q') xtn->iothr.abort = 1;
				}
			}
			else if (muxwcb)
			{
				int revents;
				hak_ooi_t mask;

			#if defined(USE_KQUEUE)
				revents = 0;
				/* it's "if .. else if" because kqueue filter is either READ or WRITE. */
				if (xtn->ev.buf[n].filter == EVFILT_READ) revents |= XPOLLIN;
				else if (xtn->ev.buf[n].filter == EVFILT_WRITE) revents |= XPOLLOUT;
				if (xtn->ev.buf[n].flags & EV_EOF) revents |= XPOLLHUP;
				if (xtn->ev.buf[n].flags & EV_ERROR) revents |= XPOLLERR;
			#else
				revents = MUXEVT_MASK(xtn->ev.buf[n]);
			#endif

				mask = 0;
				if (revents & XPOLLIN) mask |= HAK_SEMAPHORE_IO_MASK_INPUT;
				if (revents & XPOLLOUT) mask |= HAK_SEMAPHORE_IO_MASK_OUTPUT;
				if (revents & XPOLLERR) mask |= HAK_SEMAPHORE_IO_MASK_ERROR;
				if (revents & XPOLLHUP) mask |= HAK_SEMAPHORE_IO_MASK_HANGUP;

				muxwcb(hak, MUXEVT_FD(xtn->ev.buf[n]), mask);
			}
		}
		while (n > 0);

		MUTEX_LOCK(&xtn->ev.mtx);
		xtn->ev.len = 0;
		pthread_cond_signal(&xtn->ev.cnd);
		MUTEX_UNLOCK(&xtn->ev.mtx);
	}

#else /* USE_THREAD */
	int n;
	#if defined(USE_DEVPOLL)
	int tmout;
	struct dvpoll dvp;
	#elif defined(USE_KQUEUE)
	struct timespec ts;
	#elif defined(USE_EPOLL)
	int tmout;
	#elif defined(USE_POLL)
	int tmout;
	#elif defined(USE_SELECT)
	struct timeval tv;
	fd_set rfds, wfds;
	int maxfd;
	#endif

	#if defined(USE_DEVPOLL)
	tmout = dur? HAK_SECNSEC_TO_MSEC(dur->sec, dur->nsec): 0;

	dvp.dp_timeout = tmout; /* milliseconds */
	dvp.dp_fds = xtn->ev.buf;
	dvp.dp_nfds = HAK_COUNTOF(xtn->ev.buf);
	n = ioctl(xtn->ep, DP_POLL, &dvp);

	#elif defined(USE_KQUEUE)

	if (dur)
	{
		ts.tv_sec = dur->sec;
		ts.tv_nsec = dur->nsec;
	}
	else
	{
		ts.tv_sec = 0;
		ts.tv_nsec = 0;
	}

	n = kevent(xtn->ep, HAK_NULL, 0, xtn->ev.buf, HAK_COUNTOF(xtn->ev.buf), &ts);
	/* n == 0: timeout
	 * n == -1: error */

	#elif defined(USE_EPOLL)
	tmout = dur? HAK_SECNSEC_TO_MSEC(dur->sec, dur->nsec): 0;
	n = epoll_wait(xtn->ep, xtn->ev.buf, HAK_COUNTOF(xtn->ev.buf), tmout);

	#elif defined(USE_POLL)
	tmout = dur? HAK_SECNSEC_TO_MSEC(dur->sec, dur->nsec): 0;
	HAK_MEMCPY(xtn->ev.buf, xtn->ev.reg.ptr, xtn->ev.reg.len * HAK_SIZEOF(*xtn->ev.buf));
	n = hak_sys_poll(&xtn->pollctx, xtn->ev.buf, xtn->ev.reg.len, tmout);
	if (n > 0)
	{
		/* compact the return buffer as poll() doesn't */
		hak_oow_t i, j;
		for (i = 0, j = 0; i < xtn->ev.reg.len && j < n; i++)
		{
			if (xtn->ev.buf[i].revents)
			{
				if (j != i) xtn->ev.buf[j] = xtn->ev.buf[i];
				j++;
			}
		}
		n = j;
	}
	#elif defined(USE_SELECT)
	if (dur)
	{
		tv.tv_sec = dur->sec;
		tv.tv_usec = HAK_NSEC_TO_USEC(dur->nsec);
	}
	else
	{
		tv.tv_sec = 0;
		tv.tv_usec = 0;
	}
	maxfd = xtn->ev.reg.maxfd;
	HAK_MEMCPY(&rfds, &xtn->ev.reg.rfds, HAK_SIZEOF(rfds));
	HAK_MEMCPY(&wfds, &xtn->ev.reg.wfds, HAK_SIZEOF(wfds));
	n = select(maxfd + 1, &rfds, &wfds, HAK_NULL, &tv);
	if (n > 0)
	{
		int fd, count = 0;
		for (fd = 0; fd <= maxfd; fd++)
		{
			int events = 0;
			if (FD_ISSET(fd, &rfds)) events |= XPOLLIN;
			if (FD_ISSET(fd, &wfds)) events |= XPOLLOUT;

			if (events)
			{
				HAK_ASSERT(hak, count < HAK_COUNTOF(xtn->ev.buf));
				xtn->ev.buf[count].fd = fd;
				xtn->ev.buf[count].events = events;
				count++;
			}
		}

		n = count;
		HAK_ASSERT(hak, n > 0);
	}
	#endif

	if (n <= -1)
	{
	#if defined(__OS2__)
		hak_seterrwithsyserr(hak, 2, sock_errno());
		HAK_DEBUG2(hak, "Warning: multiplexer wait failure - %d, %js\n", sock_errno(), hak_geterrmsg(hak));
	#else
		hak_seterrwithsyserr(hak, 0, errno);
		HAK_DEBUG2(hak, "Warning: multiplexer wait failure - %d, %js\n", errno, hak_geterrmsg(hak));
	#endif
	}
	else
	{
		xtn->ev.len = n;
	}

	/* the muxwcb must be valid all the time in a non-threaded mode */
	HAK_ASSERT(hak, muxwcb != HAK_NULL);

	while (n > 0)
	{
		int revents;
		hak_ooi_t mask;

		--n;

	#if defined(USE_DEVPOLL)
		revents = xtn->ev.buf[n].revents;
	#elif defined(USE_KQUEUE)
		revents = 0;
		/* it's "if .. else if" because kqueue filter is either READ or WRITE. */
		if (xtn->ev.buf[n].filter == EVFILT_READ) revents |= XPOLLIN;
		else if (xtn->ev.buf[n].filter == EVFILT_WRITE) revents |= XPOLLOUT;
		if (xtn->ev.buf[n].flags & EV_EOF) revents |= XPOLLHUP;
		if (xtn->ev.buf[n].flags & EV_ERROR) revents |= XPOLLERR;
	#elif defined(USE_EPOLL)
		revents = xtn->ev.buf[n].events;
	#elif defined(USE_POLL)
		revents = xtn->ev.buf[n].revents;
	#elif defined(USE_SELECT)
		revents = xtn->ev.buf[n].events;
	#else
		revents = 0; /* TODO: fake. unsupported but to compile on such an unsupported system.*/
	#endif

		mask = 0;
		if (revents & XPOLLIN) mask |= HAK_SEMAPHORE_IO_MASK_INPUT;
		if (revents & XPOLLOUT) mask |= HAK_SEMAPHORE_IO_MASK_OUTPUT;
		if (revents & XPOLLERR) mask |= HAK_SEMAPHORE_IO_MASK_ERROR;
		if (revents & XPOLLHUP) mask |= HAK_SEMAPHORE_IO_MASK_HANGUP;

	#if defined(USE_DEVPOLL)
		muxwcb(hak, xtn->ev.buf[n].fd, mask);
	#elif defined(USE_KQUEUE)
		muxwcb(hak, xtn->ev.buf[n].ident, mask);
	#elif defined(USE_EPOLL)
		muxwcb(hak, xtn->ev.buf[n].data.fd, mask);
	#elif defined(USE_POLL)
		muxwcb(hak, xtn->ev.buf[n].fd, mask);
	#elif defined(USE_SELECT)
		muxwcb(hak, xtn->ev.buf[n].fd, mask);
	#endif
	}

	xtn->ev.len = 0;
#endif  /* USE_THREAD */
}

/* -----------------------------------------------------------------
 * SLEEPING
 * ----------------------------------------------------------------- */

#if defined(__DOS__)
#	if defined(_INTELC32_)
	void _halt_cpu (void);
#	elif defined(__WATCOMC__)
	void _halt_cpu (void);
#	pragma aux _halt_cpu = "hlt"
#	elif defined(_MSC_VER)
	static void _halt_cpu (void) { _asm { hlt } }
#	elif defined(__BORLANDC__)
	static void _halt_cpu (void) { _asm { hlt } }
#	endif
#endif

static int vm_sleep (hak_t* hak, const hak_ntime_t* dur)
{
#if defined(_WIN32)
	xtn_t* xtn = GET_XTN(hak);
	if (xtn->waitable_timer)
	{
		LARGE_INTEGER li;
		li.QuadPart = -(HAK_SECNSEC_TO_NSEC(dur->sec, dur->nsec) / 100); /* in 100 nanoseconds */
		if(SetWaitableTimer(xtn->waitable_timer, &li, 0, HAK_NULL, HAK_NULL, FALSE) == FALSE) goto normal_sleep;
		WaitForSingleObject(xtn->waitable_timer, INFINITE);
	}
	else
	{
	normal_sleep:
		/* fallback to normal Sleep() */
		Sleep (HAK_SECNSEC_TO_MSEC(dur->sec,dur->nsec));
	}
#elif defined(__OS2__)

	/* TODO: in gui mode, this is not a desirable method???
	 *       this must be made event-driven coupled with the main event loop */
	DosSleep(HAK_SECNSEC_TO_MSEC(dur->sec,dur->nsec));

#elif defined(macintosh)

	/* TODO: ... */

#elif defined(__DOS__)

	clock_t c;

	c = clock();
	c += dur->sec * CLOCKS_PER_SEC;

	#if (CLOCKS_PER_SEC == 100)
		c += HAK_NSEC_TO_MSEC(dur->nsec) / 10;
	#elif (CLOCKS_PER_SEC == 1000)
		c += HAK_NSEC_TO_MSEC(dur->nsec);
	#elif (CLOCKS_PER_SEC == 1000000L)
		c += HAK_NSEC_TO_USEC(dur->nsec);
	#elif (CLOCKS_PER_SEC == 1000000000L)
		c += dur->nsec;
	#else
	#	error UNSUPPORTED CLOCKS_PER_SEC
	#endif

/* TODO: handle clock overvlow */
/* TODO: check if there is abortion request or interrupt */
	while (c > clock())
	{
		_halt_cpu();
	}

#elif defined(USE_THREAD)
	/* the sleep callback is called only if there is no IO semaphore
	 * waiting. so i can safely call vm_muxwait() without a muxwait callback
	 * when USE_THREAD is true */
	vm_muxwait(hak, dur, HAK_NULL);

#elif defined(__VMS)
	/* The duration is split because usleep() has a cutoff here: measured on
	 * VAX V7.3 with Compaq C V6.4, it honours anything under 1000000 us and
	 * returns IMMEDIATELY at 1000000 and above.
	 *
	 *     usleep(900000)  -> slept
	 *     usleep(1000000) -> returned at once
	 *
	 * POSIX leaves usleep() unspecified for >= 1000000, so the RTL is within
	 * its rights. But handing it the whole duration, as the HAVE_USLEEP arm
	 * below does, turns every sleep of a second or more into immdiate return:
	 * the call returns at once, the scheduler in exec.c re-reads the clock
	 * and calls back, and that repeats without pause until the deadline.
	 *
	 * sleep() takes the whole seconds and usleep() only the sub-second
	 * remainder, which by construction can never reach the cutoff.
	 *
	 * [NOTE] both can still return early if a stray sys$wake() is pending -
	 * see the note in lib/poll-vms.h, and note that a wake issued while
	 * nobody is hibernating is remembered and satisfies the next wait.
	 * the caller in exec.c re-reads the clock and sleeps out the remainder.
	 * wrapping this in a deadline loop would absorb it, at the cost of
	 * no longer honouring xtn->ev.halting promptly. */
	if (dur->sec > 0) sleep((unsigned int)dur->sec);
	if (dur->nsec > 0) usleep((unsigned int)HAK_NSEC_TO_USEC(dur->nsec));

#elif defined(HAVE_NANOSLEEP)
	{
		struct timespec ts;
		ts.tv_sec = dur->sec;
		ts.tv_nsec = dur->nsec;
		nanosleep(&ts, HAK_NULL);
	}

#elif defined(HAVE_USLEEP)
	usleep(HAK_SECNSEC_TO_USEC(dur->sec, dur->nsec));

#else
#	error UNSUPPORT SLEEP
#endif

	return 0;
}

/* -----------------------------------------------------------------
 * SIGNAL AND TICK HANDLING
 * ----------------------------------------------------------------- */

static hak_ooi_t vm_getsigfd (hak_t* hak)
{
	xtn_t* xtn = GET_XTN(hak);
	return xtn->sigfd.p[0];
}

static int vm_getsig (hak_t* hak, hak_uint8_t* u8)
{
	xtn_t* xtn = GET_XTN(hak);
#if defined(_WIN32)
	/* TODO: can i make the pipe non-block in win32? */
	DWORD navail;
	if (PeekNamedPipe((HANDLE)_get_osfhandle(xtn->sigfd.p[0]), HAK_NULL, 0, HAK_NULL, &navail, HAK_NULL) == 0)
	{
		hak_seterrwithsyserr(hak, 1, GetLastError());
		return -1;
	}
	if (navail <= 0) return 0;
#endif
	if (read(xtn->sigfd.p[0], u8, HAK_SIZEOF(*u8)) == -1)
	{
	#if defined(EWOULDBLOCK)
		if (errno == EINTR || errno == EWOULDBLOCK || errno == EAGAIN) return 0;
	#else
		if (errno == EINTR || errno == EAGAIN) return 0;
	#endif
		hak_seterrwithsyserr(hak, 0, errno);
		return -1;
	}

	return 1;
}

static int vm_setsig (hak_t* hak, hak_uint8_t u8)
{
	xtn_t* xtn = GET_XTN(hak);
	if (write(xtn->sigfd.p[1], &u8, HAK_SIZEOF(u8)) == -1)
	{
	#if defined(EWOULDBLOCK)
		if (errno == EINTR || errno == EWOULDBLOCK || errno == EAGAIN) return 0;
	#else
		if (errno == EINTR || errno == EAGAIN) return 0;
	#endif
		hak_seterrwithsyserr(hak, 0, errno);
		return -1;
	}
	return 1;
}


/* set_signal_handler()/unset_signal_handler() are provided by the two arms
 * below - sigaction() where there is one, ansi signal() on OpenVMS. Code that
 * needs them should test for this rather than for sigaction specifically. */
#if defined(HAVE_SIGACTION) || defined(__VMS)
#	define HAK_HAVE_SIG_HANDLER
#endif

#if defined(HAVE_SIGACTION)

typedef struct sig_state_t sig_state_t;
struct sig_state_t
{
	hak_uintptr_t handler;
	hak_uintptr_t old_handler;
	sigset_t  old_sa_mask;
	int       old_sa_flags;
	int       busy; /* a thread is between claiming this signal and publishing it */
	int       script_caught; /* hak code asked for this signal with sys.sig-catch */
	int       termreq_caught; /* hak_catch_termreq() claimed this signal for the vm - a script's uncatch must not drop it */
};

typedef void (*sig_handler_t) (int sig);

static sig_state_t g_sig_state[NSIG];

static void dispatch_siginfo (int sig, siginfo_t* si, void* ctx)
{
	if (g_sig_state[sig].handler != (hak_uintptr_t)SIG_IGN &&
	    g_sig_state[sig].handler != (hak_uintptr_t)SIG_DFL)
	{
		/* execute the current handler */
		((sig_handler_t)g_sig_state[sig].handler)(sig);
	}

	/* Skip the chain when hak code holds a claim on this signal. The claim is
	 * an explicit request to handle the signal, and the handler that was there
	 * before may well terminate the process - that is what the host runtime's
	 * handler does for SIGINT or SIGQUIT in a go or java program, and it would
	 * run before the script ever got a turn. Without a claim the chain stands,
	 * so a host that installed a handler of its own still sees the signal. */
	if (g_sig_state[sig].old_handler && !g_sig_state[sig].script_caught &&
	    g_sig_state[sig].old_handler != (hak_uintptr_t)SIG_IGN &&
	    g_sig_state[sig].old_handler != (hak_uintptr_t)SIG_DFL)
	{
		/* execute the original remembered handler */
		((void(*)(int, siginfo_t*, void*))g_sig_state[sig].old_handler)(sig, si, ctx);
	}
}

static void dispatch_signal (int sig)
{
	/* run the current handler */
	if (g_sig_state[sig].handler != (hak_uintptr_t)SIG_IGN &&
	    g_sig_state[sig].handler != (hak_uintptr_t)SIG_DFL)
	{
		((sig_handler_t)g_sig_state[sig].handler)(sig);
	}

	/* run the previous handler remembered, unless a script claimed the signal
	 * - see the note in dispatch_siginfo() */
	if (g_sig_state[sig].old_handler && !g_sig_state[sig].script_caught &&
	    g_sig_state[sig].old_handler != (hak_uintptr_t)SIG_IGN &&
	    g_sig_state[sig].old_handler != (hak_uintptr_t)SIG_DFL)
	{
		((sig_handler_t)g_sig_state[sig].old_handler)(sig);
	}
}

#define SH_HOW_INSERT       (1)
#define SH_HOW_MUST_INSERT  (2)
#define SH_HOW_UPDATE       (3)
#define SH_HOW_MUST_UPDATE  (4)
#define SH_HOW_UPSERT       (5)

/* The test of g_sig_state below and the sigaction() that follows form a
 * read-modify-write - without serialisation, two threads creating instances at
 * the same time both find the signal unset, both install dispatch_signal, and
 * the second records the first's dispatch_signal as old_handler - so the next
 * delivery recurses into itself until the stack is gone.
 *
 * The lock is not held across sigaction(). A caller claims the signal with
 * busy, drops the lock for the syscalls, and takes it again to publish; a
 * second thread arriving in between is told the signal is taken rather than
 * waiting behind a syscall. Every critical section here is therefore plain
 * memory access, which is what makes the spinlock arm of GLOBAL_LOCK() a
 * reasonable trade - spinning across someone else's syscall would not be.
 */
static int set_signal_handler (int sig, int sh_how, sig_handler_t handler, int extra_sig_flags)
{
	struct sigaction sa, oldsa;
	int rc = 0;
	int claimed = 0;

	while (1) /* loop until it can acquire the lock successfully with the busy flag of 0 */
	{
		GLOBAL_LOCK();
		if (!g_sig_state[sig].busy) /* no other threads are installing this signal */
		{
			/* no unlock. keep it locked when breaking out of the loop */
			break;
		}
		GLOBAL_UNLOCK();
		HAK_SPL_RELAX();
	}

	switch (sh_how)
	{
		case SH_HOW_INSERT:
		case SH_HOW_MUST_INSERT:
			if (g_sig_state[sig].handler)
			{
				/* already set */
				if (sh_how == SH_HOW_MUST_INSERT) rc = -1;
			}
			else
			{
				g_sig_state[sig].busy = 1;
				claimed = 1; /* acquired the ownership */
				rc = 1;
			}
			break;

		case SH_HOW_UPDATE:
		case SH_HOW_MUST_UPDATE:
			if (g_sig_state[sig].handler)
			{
				/* update */
				if (g_sig_state[sig].handler != (hak_uintptr_t)handler)
				{
					g_sig_state[sig].handler = (hak_uintptr_t)handler;
					rc = 1; /* updated */
				}
			}
			else
			{
				/* not set */
				if (sh_how == SH_HOW_MUST_UPDATE) rc = -1;
			}
			break;

		case SH_HOW_UPSERT:
			if (g_sig_state[sig].handler)
			{
				/* update */
				if (g_sig_state[sig].handler != (hak_uintptr_t)handler)
				{
					g_sig_state[sig].handler = (hak_uintptr_t)handler;
					rc = 1; /* updated */
				}
			}
			else
			{
				/* insert */
				g_sig_state[sig].busy = 1;
				claimed = 1; /* acquired the ownership */
				rc = 1;
			}
			break;

		default:
			rc = -1; /* invalid method */
	}
	GLOBAL_UNLOCK();

	if (!claimed) return rc;

	/* query the existing handler */
	if (sigaction(sig, HAK_NULL, &oldsa) == -1)
	{
		GLOBAL_LOCK();
		g_sig_state[sig].busy = 0;
		GLOBAL_UNLOCK();
		return -1;
	}

	HAK_MEMSET(&sa, 0, HAK_SIZEOF(sa));
	if (oldsa.sa_flags & SA_SIGINFO)
	{
		sa.sa_sigaction = dispatch_siginfo;
		sa.sa_flags = SA_SIGINFO;
	}
	else
	{
		sa.sa_handler = dispatch_signal;
		sa.sa_flags = 0;
	}
	sa.sa_flags |= extra_sig_flags;
#if defined(SA_ONSTACK)
	/* carry SA_ONSTACK over from the handler being replaced. a managed runtime
	 * installs its handlers with it because they must run on the alternate
	 * signal stack - the go runtime is the case in hand. dispatch_siginfo()
	 * runs that handler as old_handler, so dropping the flag here would run it
	 * on whatever stack the signal happened to land on. */
	sa.sa_flags |= (oldsa.sa_flags & SA_ONSTACK);
#endif
	/*sa.sa_flags |= SA_INTERUPT;
	sa.sa_flags |= SA_RESTART;*/

	/* fill the sa_mask field to block all signals while the handler is being execute */
	sigfillset(&sa.sa_mask);

	/* publish before installing. dispatch_signal() reads g_sig_state, so a
	 * delivery arriving the instant sigaction() returns has to find it already
	 * complete; filling it in afterwards leaves a window in which the signal
	 * is swallowed by a handler that thinks nothing is registered. */
	GLOBAL_LOCK();
	g_sig_state[sig].handler = (hak_uintptr_t)handler;
	if (oldsa.sa_flags & SA_SIGINFO)
		g_sig_state[sig].old_handler = (hak_uintptr_t)oldsa.sa_sigaction;
	else
		g_sig_state[sig].old_handler = (hak_uintptr_t)oldsa.sa_handler;
	g_sig_state[sig].old_sa_mask = oldsa.sa_mask;
	g_sig_state[sig].old_sa_flags = oldsa.sa_flags;
	GLOBAL_UNLOCK();

	if (sigaction(sig, &sa, HAK_NULL) == -1) rc = -1;

	GLOBAL_LOCK();
	if (rc <= -1) g_sig_state[sig].handler = 0; /* nothing got installed - undo the publish */
	g_sig_state[sig].busy = 0;
	GLOBAL_UNLOCK();
	return rc;
}

/* same read-modify-write, same claim-then-syscall shape as above. */
static int unset_signal_handler (int sig)
{
	struct sigaction sa;
	int rc = 0;
	int claimed = 0;

	while (1) /* loop until it can acquire the lock successfully with the busy flag of 0 */
	{
		GLOBAL_LOCK();
		if (!g_sig_state[sig].busy) /* no other threads are installing this signal */
		{
			/* no unlock. keep it locked when breaking out of the loop */
			break;
		}
		GLOBAL_UNLOCK();
		HAK_SPL_RELAX();
	}

#if 0
	if (!g_sig_state[sig].handler) rc = -1; /* not set */
	else
#else
	if (g_sig_state[sig].handler)
#endif
	{
		/* read the saved disposition out while the lock is held, so the
		 * syscall below needs nothing shared. */
		HAK_MEMSET(&sa, 0, HAK_SIZEOF(sa));
		sa.sa_mask = g_sig_state[sig].old_sa_mask;
		sa.sa_flags = g_sig_state[sig].old_sa_flags;

		if (sa.sa_flags & SA_SIGINFO)
		{
			sa.sa_sigaction = (void(*)(int,siginfo_t*,void*))g_sig_state[sig].old_handler;
		}
		else
		{
			sa.sa_handler = (sig_handler_t)g_sig_state[sig].old_handler;
		}

		g_sig_state[sig].busy = 1;
		claimed = 1;
		rc = 1; /* to indicate successful unset */
	}
	GLOBAL_UNLOCK();

	if (!claimed) return rc;

	if (sigaction(sig, &sa, HAK_NULL) == -1) rc = -1;

	GLOBAL_LOCK();
#if 0
	if (rc == 0) g_sig_state[sig].handler = 0; /* keep other fields untouched */
#else
	if (rc >= 1) g_sig_state[sig].handler = 0; /* keep other fields untouched */
#endif
	g_sig_state[sig].busy = 0;
	GLOBAL_UNLOCK();

	return rc;
}

#elif defined(__VMS)

/* OpenVMS has ansi signal() but no sigaction(). three things follow from that,
 * and they are the whole of the difference from the arm above:
 *
 *   - a disposition cannot be queried without also installing one, so the
 *     previous handler is whatever signal() hands back from the installing
 *     call rather than something read beforehand.
 *   - there is no SA_SIGINFO form, so only the plain (int) handler shape is
 *     ever chained. dispatch_siginfo() has no counterpart here.
 *   - there is no SA_RESTART. extra_sig_flags is accepted and ignored, which
 *     is why the callers pass it unconditionally and still work.
 *
 * The registry and its claim protocol are deliberately identical to the
 * sigaction arm so that callers need not know which one they were given. */

typedef struct sig_state_t sig_state_t;
struct sig_state_t
{
	hak_uintptr_t handler;
	hak_uintptr_t old_handler;
	int       busy; /* a thread is between claiming this signal and publishing it */
	int       script_caught; /* hak code asked for this signal with sys.sig-catch */
	int       termreq_caught; /* hak_catch_termreq() claimed this signal for the vm - a script's uncatch must not drop it */
};

typedef void (*sig_handler_t) (int sig);

static sig_state_t g_sig_state[NSIG];

static void dispatch_signal (int sig)
{
	/* the ansi model resets the disposition to SIG_DFL on delivery, so put it
	 * back before running anything or the second signal is lost. */
	signal(sig, dispatch_signal);

	/* run the current handler */
	if (g_sig_state[sig].handler != (hak_uintptr_t)SIG_IGN &&
	    g_sig_state[sig].handler != (hak_uintptr_t)SIG_DFL)
	{
		((sig_handler_t)g_sig_state[sig].handler)(sig);
	}

	/* run the previous handler remembered, unless a script claimed the signal
	 * - see the note in dispatch_siginfo() */
	if (g_sig_state[sig].old_handler && !g_sig_state[sig].script_caught &&
	    g_sig_state[sig].old_handler != (hak_uintptr_t)SIG_IGN &&
	    g_sig_state[sig].old_handler != (hak_uintptr_t)SIG_DFL)
	{
		((sig_handler_t)g_sig_state[sig].old_handler)(sig);
	}
}

#define SH_HOW_INSERT       (1)
#define SH_HOW_MUST_INSERT  (2)
#define SH_HOW_UPDATE       (3)
#define SH_HOW_MUST_UPDATE  (4)
#define SH_HOW_UPSERT       (5)

static int set_signal_handler (int sig, int sh_how, sig_handler_t handler, int extra_sig_flags)
{
	sig_handler_t oldh;
	int rc = 0;
	int claimed = 0;

	(void)extra_sig_flags; /* no SA_xxx flags on this platform */

	while (1) /* loop until it can acquire the lock successfully with the busy flag of 0 */
	{
		GLOBAL_LOCK();
		if (!g_sig_state[sig].busy) break; /* kept locked on the way out */
		GLOBAL_UNLOCK();
		HAK_SPL_RELAX();
	}

	switch (sh_how)
	{
		case SH_HOW_INSERT:
		case SH_HOW_MUST_INSERT:
			if (g_sig_state[sig].handler)
			{
				if (sh_how == SH_HOW_MUST_INSERT) rc = -1; /* already set */
			}
			else
			{
				g_sig_state[sig].busy = 1;
				claimed = 1;
				rc = 1;
			}
			break;

		case SH_HOW_UPDATE:
		case SH_HOW_MUST_UPDATE:
			if (g_sig_state[sig].handler)
			{
				if (g_sig_state[sig].handler != (hak_uintptr_t)handler)
				{
					g_sig_state[sig].handler = (hak_uintptr_t)handler;
					rc = 1; /* updated */
				}
			}
			else
			{
				if (sh_how == SH_HOW_MUST_UPDATE) rc = -1; /* not set */
			}
			break;

		case SH_HOW_UPSERT:
			if (g_sig_state[sig].handler)
			{
				if (g_sig_state[sig].handler != (hak_uintptr_t)handler)
				{
					g_sig_state[sig].handler = (hak_uintptr_t)handler;
					rc = 1; /* updated */
				}
			}
			else
			{
				g_sig_state[sig].busy = 1;
				claimed = 1;
				rc = 1;
			}
			break;

		default:
			rc = -1; /* invalid method */
	}
	GLOBAL_UNLOCK();

	if (!claimed) return rc;

	/* publish before installing, for the reason the sigaction arm gives: a
	 * delivery arriving the instant signal() returns must find the registry
	 * already complete. old_handler cannot be filled in until signal() has
	 * answered it, so a signal caught in that window runs the new handler and
	 * not the displaced one - which is the price of having no way to read a
	 * disposition without replacing it. */
	GLOBAL_LOCK();
	g_sig_state[sig].handler = (hak_uintptr_t)handler;
	GLOBAL_UNLOCK();

	oldh = signal(sig, dispatch_signal);

	GLOBAL_LOCK();
	if (oldh == SIG_ERR)
	{
		g_sig_state[sig].handler = 0; /* nothing got installed - undo the publish */
		rc = -1;
	}
	else
	{
		g_sig_state[sig].old_handler = (hak_uintptr_t)oldh;
	}
	g_sig_state[sig].busy = 0;
	GLOBAL_UNLOCK();
	return rc;
}

/* same claim-then-syscall shape as above. */
static int unset_signal_handler (int sig)
{
	sig_handler_t oldh = SIG_DFL;
	int rc = 0;
	int claimed = 0;

	while (1)
	{
		GLOBAL_LOCK();
		if (!g_sig_state[sig].busy) break;
		GLOBAL_UNLOCK();
		HAK_SPL_RELAX();
	}

	if (g_sig_state[sig].handler)
	{
		/* read the saved disposition out while the lock is held, so the call
		 * below needs nothing shared. */
		if (g_sig_state[sig].old_handler) oldh = (sig_handler_t)g_sig_state[sig].old_handler;
		g_sig_state[sig].busy = 1;
		claimed = 1;
		rc = 1; /* to indicate successful unset */
	}
	GLOBAL_UNLOCK();

	if (!claimed) return rc;

	if (signal(sig, oldh) == SIG_ERR) rc = -1;

	GLOBAL_LOCK();
	if (rc >= 1) g_sig_state[sig].handler = 0; /* keep other fields untouched */
	g_sig_state[sig].busy = 0;
	GLOBAL_UNLOCK();

	return rc;
}

#if 0
static int is_signal_handler_set (int sig)
{
	int rc;
	GLOBAL_LOCK();
	rc = !!g_sig_state[sig].handler;
	GLOBAL_UNLOCK();
	return rc;
}
#endif
#endif

#if !defined(SA_RESTART)
	/* there are no SA_xxx flags where set_signal_handler() is built on ansi
	 * signal() rather than sigaction() - openvms is the case in hand. the
	 * callers pass SA_RESTART unconditionally and that implementation ignores
	 * the argument, so zero is both harmless and accurate. */
#	define SA_RESTART 0
#endif

/* post a signal number into every hak instance's signal descriptor, so that
 * hak code waiting on it wakes up. this runs in signal context, so write() is
 * about all it may legally do. */
static HAK_INLINE void post_sig_to_all_haks (int signo)
{
	/* This walks the instance chain unlocked, and must: it runs in signal
	 * context, where pthread_mutex_lock() is not async-signal-safe and would
	 * deadlock outright if the signal landed on the thread already holding
	 * GLOBAL_LOCK. Do not add one here.
	 *
	 * chain() and unchain() do hold the lock, so writers cannot race each
	 * other; what remains is that a signal arriving in the middle of one can
	 * see the chain mid-relink. Closing that needs the chain made safe for a
	 * lock-free reader rather than another mutex. */
	if (g_hak)
	{
		hak_t* hak = g_hak;
		do
		{
			xtn_t* xtn = GET_XTN(hak);
			hak_uint8_t u8;

			u8 = signo & 0xFF;
			/* write a byte of signal number. vm_getsig() reads this when
			 * it's invoked by the vm */
			write(xtn->sigfd.p[1], &u8, HAK_SIZEOF(u8));

			/* hak_catch_termreq() routes SIGTERM and SIGHUP so that hak code
			 * CAN wait on them, and in doing so replaces a disposition that
			 * used to end the process. dispatch_signal() chains to whatever
			 * was installed before, but skips SIG_DFL, so nothing stood in
			 * for that default and an uncaught 'kill' did nothing at all.
			 *
			 * Ask the VM to stop when no script claimed the signal. One that
			 * did claim it goes on handling the signal itself, as before.
			 * hak_abort() only stores into a field, which is as much as may
			 * be done from a handler - the same thing the SIGINT handler in
			 * the hak command does.
			 *
			 * g_sig_state is declared by the two set_signal_handler() arms
			 * above, so it exists only where HAK_HAVE_SIG_HANDLER does. This
			 * function is built everywhere, and the windows, os/2 and dos
			 * termreq handlers call it from their own console/exception
			 * callbacks. There vm_catchsig() is the HAK_ENOIMPL arm, so
			 * sys.sig-catch always fails and no script can ever hold a claim
			 * - the request to stop is therefore unconditional rather than
			 * merely untracked. */
		#if defined(HAK_HAVE_SIG_HANDLER)
			if (!g_sig_state[signo].script_caught) hak_abort(hak);
		#else
			hak_abort(hak);
		#endif

			hak = xtn->next;
		}
		while (hak);
	}
}

/* signals that must never be routed: either they cannot be caught, or turning
 * them into a byte on a pipe and carrying on would paper over a crash, or hak
 * itself owns them for process switching. */
static int sig_is_routable (hak_t* hak, int signo)
{
	switch (signo)
	{
		case 0: /* just in case all below signals are not defined at all */
	#if defined(SIGKILL)
		case SIGKILL:
	#endif
	#if defined(SIGSTOP)
		case SIGSTOP:
	#endif
	#if defined(SIGSEGV)
		case SIGSEGV:
	#endif
	#if defined(SIGBUS)
		case SIGBUS:
	#endif
	#if defined(SIGFPE)
		case SIGFPE:
	#endif
	#if defined(SIGILL)
		case SIGILL:
	#endif
	#if defined(SIGVTALRM)
		case SIGVTALRM: /* the process-switching ticker */
	#endif
	#if defined(SIGALRM)
		case SIGALRM:   /* the ticker's fallback */
	#endif
			return 0;

		default:
			return signo > 0 && signo < NSIG;
	}
}

static int vm_catchsig (hak_t* hak, int signo, int enable)
{
#if defined(HAK_HAVE_SIG_HANDLER)
	if (!sig_is_routable(hak, signo))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "signal %d not routable", signo);
		return -1;
	}

	if (enable)
	{
		if (set_signal_handler(signo, SH_HOW_INSERT, post_sig_to_all_haks, SA_RESTART) <= -1)
		{
			hak_seterrbfmtwithsyserr(hak, 0, errno, "unable to catch signal %d", signo);
			return -1;
		}
		/* the signal may already have been claimed for routing by
		 * hak_catch_termreq(), in which case the call above is a no-op. this
		 * flag is what records that hak code wants to see it, and it is what
		 * holds post_sig_to_all_haks() back from ending the process. */
		g_sig_state[signo].script_caught = 1;
	}
	else
	{
		g_sig_state[signo].script_caught = 0;
		if (!g_sig_state[signo].termreq_caught && unset_signal_handler(signo) <= -1)
		{
			hak_seterrbfmtwithsyserr(hak, 0, errno, "unable to uncatch signal %d", signo);
			return -1;
		}
	}
	return 0;
#else
	hak_seterrnum(hak, HAK_ENOIMPL);
	return -1;
#endif
}

/*#define HAK_TICKER_INTERVAL_USECS 10000*/ /* microseconds. 0.01 seconds */
#define HAK_TICKER_INTERVAL_USECS 20000 /* microseconds. 0.02 seconds. */

#if defined(_WIN32)

static HANDLE msw_tick_timer = HAK_NULL; /*INVALID_HANDLE_VALUE;*/
static int msw_tick_done = 0;

static DWORD WINAPI msw_wait_for_timer_event (LPVOID ctx)
{
	/* I don't think i need to use the waiting timer for this.
	 * a simple loop with sleep inside should also work as i don't do anything
	 * special except waiting for timer expiry.
	 *   while (!msw_tick_done)
	 *   {
	 *       Sleep (...);
	 *       hak_raise_gtick(0);
	 *   }
	 * but never mind for now. let's do it the hard way.
	 */

	msw_tick_timer = CreateWaitableTimer(HAK_NULL, FALSE, HAK_NULL);
	if (msw_tick_timer)
	{
		LARGE_INTEGER li;

		/* lpDueTime in 100 nanoseconds */
		li.QuadPart = -HAK_USEC_TO_NSEC(HAK_TICKER_INTERVAL_USECS) / 100;

	/*#define MSW_TICKER_MANUAL_RESET */
	#if defined(MSW_TICKER_MANUAL_RESET)
		/* if manual resetting is enabled, the reset is done after
		 * hak_raise_gtick has been called. so the interval is the
		 * interval specified plus the time taken in hak_raise_gtick. */
		SetWaitableTimer(msw_tick_timer, &li, 0, HAK_NULL, HAK_NULL, FALSE);
	#else
		/* with auto reset, the interval is not affected by time taken
		 * in hak_raise_gtick() */
		SetWaitableTimer(msw_tick_timer, &li, HAK_USEC_TO_MSEC(HAK_TICKER_INTERVAL_USECS), HAK_NULL, HAK_NULL, FALSE);
	#endif

		while (!msw_tick_done)
		{
			if (WaitForSingleObject(msw_tick_timer, 100000) == WAIT_OBJECT_0)
			{
				hak_raise_gtick(0);
			#if defined(MSW_TICKER_MANUAL_RESET)
				SetWaitableTimer(msw_tick_timer, &li, 0, HAK_NULL, HAK_NULL, FALSE);
			#endif
			}
		}

		CancelWaitableTimer(msw_tick_timer);

		CloseHandle(msw_tick_timer);
		msw_tick_timer = HAK_NULL;
	}

	msw_tick_done = 0;
	/*ExitThread(0);*/
	return 0;
}

static HAK_INLINE int start_ticker (void)
{
	HANDLE thr;

	msw_tick_done = 0;

	thr = CreateThread(HAK_NULL, 0, msw_wait_for_timer_event, HAK_NULL, 0, HAK_NULL);
	if (thr)
	{
		SetThreadPriority(thr, THREAD_PRIORITY_HIGHEST);

		/* MSDN - The thread object remains in the system until the thread has terminated
		 *        and all handles to it have been closed through a call to CloseHandle.
		 * it is safe to close the handle here */
		CloseHandle(thr);
		return 0;
	}

	return -1;
}

static HAK_INLINE void stop_ticker (void)
{
	if (msw_tick_timer) CancelWaitableTimer(msw_tick_timer);
	msw_tick_done = 1;
}

#elif defined(__OS2__)

static HEV os2_tick_sem;
static HTIMER os2_tick_timer;
static int os2_tick_done = 0;

static void EXPENTRY os2_wait_for_timer_event (ULONG x)
{
	APIRET rc;
	ULONG count;

	rc = DosCreateEventSem(HAK_NULL, &os2_tick_sem, DC_SEM_SHARED, FALSE);
	if (rc != NO_ERROR)
	{
		goto done;
	}

	rc = DosStartTimer(HAK_USEC_TO_MSEC(HAK_TICKER_INTERVAL_USECS), (HSEM)os2_tick_sem, &os2_tick_timer);
	if (rc != NO_ERROR)
	{
		DosCloseEventSem(os2_tick_sem);
		goto done;
	}

	while (!os2_tick_done)
	{
		rc = DosWaitEventSem(os2_tick_sem, 5000L);
	#if 0
		hak_raise_gtick(0);
		DosResetEventSem(os2_tick_sem, &count);
	#else
		DosResetEventSem(os2_tick_sem, &count);
		hak_raise_gtick(0);
	#endif
	}

	DosStopTimer(os2_tick_timer);
	DosCloseEventSem(os2_tick_sem);

done:
	os2_tick_timer = NULL;
	os2_tick_sem = NULL;
	os2_tick_done = 0;
	DosExit(EXIT_THREAD, 0);
}

static HAK_INLINE int start_ticker (void)
{
	static TID tid;
	os2_tick_done = 0;
	DosCreateThread(&tid, os2_wait_for_timer_event, 0, 0, 4096);
	/* TODO: Error check */
	return 0;
}

static HAK_INLINE void stop_ticker (void)
{
	if (os2_tick_sem) DosPostEventSem(os2_tick_sem);
	os2_tick_done = 1;
}

#elif defined(__DOS__) && (defined(_INTELC32_) || defined(__WATCOMC__) || defined(__BORLANDC__))

#if defined(_INTELC32_)
static void (*dos_prev_timer_intr_handler) (void);
#pragma interrupt(dos_timer_intr_handler)
static void dos_timer_intr_handler (void)
#elif defined(__WATCOMC__)
static void (__interrupt *dos_prev_timer_intr_handler) (void);
static void __interrupt dos_timer_intr_handler (void)
#else
static void (interrupt *dos_prev_timer_intr_handler) (void);
static void interrupt dos_timer_intr_handler (void)
#endif
{
	/*
	_XSTACK* stk = (_XSTACK *)_get_stk_frame();
	r = (unsigned short)stk->eax;
	*/

	/* The timer interrupt (normally) occurs 18.2 times per second. */
	hak_raise_gtick(0);
	_chain_intr(dos_prev_timer_intr_handler);
}

static HAK_INLINE int start_ticker (void)
{
	dos_prev_timer_intr_handler = _dos_getvect(0x1C);
	_dos_setvect(0x1C, dos_timer_intr_handler);
	return 0;
}

static HAK_INLINE void stop_ticker (void)
{
	_dos_setvect(0x1C, dos_prev_timer_intr_handler);
}

#elif defined(macintosh)

static TMTask mac_tmtask;
static ProcessSerialNumber mac_psn;

/* milliseconds if positive, microseconds(after negation) if negative */
#define TMTASK_DELAY HAK_USEC_TO_MSEC(HAK_TICKER_INTERVAL_USECS)

static pascal void timer_intr_handler (TMTask* task)
{
	hak_raise_gtick(0);
	WakeUpProcess(&mac_psn);
	PrimeTime((QElem*)&mac_tmtask, TMTASK_DELAY);
}

static HAK_INLINE int start_ticker (void)
{
	GetCurrentProcess(&mac_psn);
	HAK_MEMSET(&mac_tmtask, 0, HAK_SIZEOF(mac_tmtask));
	mac_tmtask.tmAddr = NewTimerProc (timer_intr_handler);
	InsXTime((QElem*)&mac_tmtask);
	PrimeTime((QElem*)&mac_tmtask, TMTASK_DELAY);
	return 0;
}

static HAK_INLINE void stop_ticker (void)
{
	RmvTime((QElem*)&mac_tmtask);
	/*DisposeTimerProc (mac_tmtask.tmAddr);*/
}

#elif defined(HAVE_SETITIMER) && ((defined(SIGVTALRM) && defined(ITIMER_VIRTUAL)) || (defined(SIGALRM) && defined(ITIMER_REAL)))

static HAK_INLINE int start_ticker (void)
{
#if defined(SIGVTALRM) && defined(ITIMER_VIRTUAL) && !defined(ITIMER_VIRTUAL_NOT_WORKING)
	/* a cpu-time timer only fires while the vm is actually computing, which is
	 * exactly when a process needs preempting, so prefer it where it works.
	 * openvms has ITIMER_VIRTUAL but no SIGVTALRM to deliver it, so the test
	 * has to name both rather than assume one implies the other. */
	if (set_signal_handler(SIGVTALRM, SH_HOW_UPSERT, hak_raise_gtick, SA_RESTART) >= 0)
	{
		struct itimerval itv;

		itv.it_interval.tv_sec = 0;
		itv.it_interval.tv_usec = HAK_TICKER_INTERVAL_USECS;
		itv.it_value.tv_sec = 0;
		itv.it_value.tv_usec = HAK_TICKER_INTERVAL_USECS;
		if (setitimer(ITIMER_VIRTUAL, &itv, HAK_NULL) == 0) return 0;

		/* WSL before windows 10.0.18362.413 rejects ITIMER_VIRTUAL outright. */
		unset_signal_handler(SIGVTALRM);
	}
#endif

#if defined(SIGALRM) && defined(ITIMER_REAL)
	/* The wall-clock timer. Reached when ITIMER_VIRTUAL is absent, refused at
	 * runtime, or known not to deliver on this platform. */
	if (set_signal_handler(SIGALRM, SH_HOW_UPSERT, hak_raise_gtick, SA_RESTART) >= 0)
	{
		struct itimerval itv;

		/* i double the interval as ITIMER_REAL is against the wall clock.
		 * if the underlying system is under heavy load, some signals
		 * will get lost */
		itv.it_interval.tv_sec = 0;
		itv.it_interval.tv_usec = HAK_TICKER_INTERVAL_USECS * 2;
		itv.it_value.tv_sec = 0;
		itv.it_value.tv_usec = HAK_TICKER_INTERVAL_USECS * 2;

		if (setitimer(ITIMER_REAL, &itv, HAK_NULL) == 0) return 0;
		unset_signal_handler(SIGALRM);
	}
#endif

	/* [NOTE] there is no ticker installed if the code reach here */
	return -1;
}

static HAK_INLINE void stop_ticker (void)
{
	#if defined(SIGVTALRM) && defined(ITIMER_VIRTUAL)
	/* ignore the signal fired by the activated timer.
	 * unsetting the signal may cause the program to terminate(default action) */
	if (set_signal_handler(SIGVTALRM, SH_HOW_UPDATE, SIG_IGN, 0) >= 1)
	{
		struct itimerval itv;
		itv.it_interval.tv_sec = 0;
		itv.it_interval.tv_usec = 0;
		itv.it_value.tv_sec = 0; /* make setitimer() one-shot only */
		itv.it_value.tv_usec = 0;
		setitimer(ITIMER_VIRTUAL, &itv, HAK_NULL);
	}
	#endif

	#if defined(SIGALRM) && defined(ITIMER_REAL)
	if (set_signal_handler(SIGALRM, SH_HOW_UPDATE, SIG_IGN, 0) >= 1)
	{
		struct itimerval itv;
		itv.it_interval.tv_sec = 0;
		itv.it_interval.tv_usec = 0;
		itv.it_value.tv_sec = 0; /* make setitimer() one-shot only */
		itv.it_value.tv_usec = 0;
		setitimer(ITIMER_REAL, &itv, HAK_NULL);
	}
	#endif
}

#else

static pid_t ticker_pid = -1;

static HAK_INLINE int start_ticker (void)
{
#if defined(SIGALRM)
	if (set_signal_handler(SIGALRM, SH_HOW_UPSERT, hak_raise_gtick, SA_RESTART) >= 0)
	{
		ticker_pid = fork();

		if (ticker_pid <= -1)
		{
			unset_signal_handler(SIGALRM);
		}
		else if (ticker_pid == 0)
		{
			/* child process - actual ticker */
			while (1)
			{
			#if defined(HAVE_NANOSLEEP)
				struct timespec ts;
				ts.tv_sec = 0;
				ts.tv_nsec = HAK_USEC_TO_NSEC(HAK_TICKER_INTERVAL_USECS) * 2;
				nanosleep(&ts, HAK_NULL);
			#elif defined(HAVE_USLEEP)
				usleep(HAK_TICKER_INTERVAL_USECS * 2);
			#else
			#	error UNDEFINED SLEEP
			#endif

				kill(getppid(), SIGALRM);
			}

			_exit(0);
		}

		/* parent just carries on. */
		return 0; /* success */
	}
#endif

	return -1;
}

static HAK_INLINE void stop_ticker (void)
{
#if defined(SIGALRM)
	if (ticker_pid >= 0)
	{
		int wstatus;
		kill(ticker_pid, SIGKILL);
		while (waitpid(ticker_pid, &wstatus, 0) != ticker_pid);
		ticker_pid = -1;

		unset_signal_handler(SIGALRM);
	}
#endif
}

#endif

/* -----------------------------------------------------------------
 * SHARED LIBRARY HANDLING
 * ----------------------------------------------------------------- */

#if defined(USE_LTDL)
#	define sys_dl_error() lt_dlerror()
#	define sys_dl_open(x) lt_dlopen(x)
#	define sys_dl_openext(x) lt_dlopenext(x)
#	define sys_dl_close(x) lt_dlclose(x)
#	define sys_dl_getsym(x,n) lt_dlsym(x,n)

#elif defined(USE_DLFCN)
#	define sys_dl_error() dlerror()
#	define sys_dl_open(x) dlopen(x,RTLD_NOW)
#	define sys_dl_openext(x) dlopen(x,RTLD_NOW)
#	define sys_dl_close(x) dlclose(x)
#	define sys_dl_getsym(x,n) dlsym(x,n)

#elif defined(USE_SHL)
#	define sys_dl_error() strerror(errno)
#	define sys_dl_open(x) (void*)shl_load(x, BIND_IMMEDIATE | BIND_NONFATAL | DYNAMIC_PATH, 0L)
#	define sys_dl_openext(x) (void*)shl_load(x, BIND_IMMEDIATE | BIND_NONFATAL | DYNAMIC_PATH, 0L)
#	define sys_dl_close(x) shl_unload((shl_t)x)

static void* sys_dl_getsym(void* x, const char* n)
{
	shl_t h = (shl_t)x;
	void *sym = HAK_NULL;
	/* TYPE_UNDEFINED finds both functions (TYPE_PROCEDURE) and data (TYPE_DATA) */
	if (shl_findsym(&h, n, TYPE_UNDEFINED, &sym) == 0) return sym;
	return NULL;
}

#elif defined(USE_WIN_DLL)
#	define sys_dl_error() msw_dlerror()
#	define sys_dl_open(x) LoadLibraryExA(x, HAK_NULL, 0)
#	define sys_dl_openext(x) LoadLibraryExA(x, HAK_NULL, 0)
#	define sys_dl_close(x) FreeLibrary(x)
#	define sys_dl_getsym(x,n) GetProcAddress(x,n)

#elif defined(USE_MACH_O_DYLD)
#	define sys_dl_error(void) mach_dlerror()
#	define sys_dl_open(x) mach_dlopen(x)
#	define sys_dl_openext(x) mach_dlopen(x)
#	define sys_dl_close(x) mach_dlclose(x)
#	define sys_dl_getsym(x,n) mach_dlsym(x,n)

#else
static const char* sys_dl_error(void) { return HAK_NULL; }
static void* sys_dl_open(const char* x) { return HAK_NULL; }
static void* sys_dl_openext(const char* x) { return HAK_NULL; }
static void sys_dl_close(void* x) { return HAK_NULL; }
static void* sys_dl_getsym(void* x, const char* n) { return HAK_NULL; }
#endif

#if defined(USE_WIN_DLL)

static const char* msw_dlerror (void)
{
	/* TODO: handle wchar_t, hak_ooch_t etc? */
	static char buf[256];
	DWORD rc;

	rc = FormatMessageA(
		FORMAT_MESSAGE_FROM_SYSTEM | FORMAT_MESSAGE_IGNORE_INSERTS,
		NULL, GetLastError(), MAKELANGID(LANG_NEUTRAL, SUBLANG_DEFAULT),
		buf, HAK_COUNTOF(buf), HAK_NULL
	);
	while (rc > 0 && (buf[rc - 1] == '\r' || buf[rc - 1] == '\n'))
	{
		buf[--rc] = '\0';
	}
	return buf;
}

#elif defined(USE_MACH_O_DYLD)
static const char* mach_dlerror_str = "";

static void* mach_dlopen (const char* path)
{
	NSObjectFileImage image;
	NSObjectFileImageReturnCode rc;
	void* handle;

	mach_dlerror_str = "";
	if ((rc = NSCreateObjectFileImageFromFile(path, &image)) != NSObjectFileImageSuccess)
	{
		switch (rc)
		{
			case NSObjectFileImageFailure:
			case NSObjectFileImageFormat:
				mach_dlerror_str = "unable to crate object file image";
				break;

			case NSObjectFileImageInappropriateFile:
				mach_dlerror_str = "inappropriate file";
				break;

			case NSObjectFileImageArch:
				mach_dlerror_str = "incompatible architecture";
				break;

			case NSObjectFileImageAccess:
				mach_dlerror_str = "inaccessible file";
				break;

			default:
				mach_dlerror_str = "unknown error";
				break;
		}
		return HAK_NULL;
	}
	handle = (void*)NSLinkModule(image, path, NSLINKMODULE_OPTION_PRIVATE | NSLINKMODULE_OPTION_RETURN_ON_ERROR);
	NSDestroyObjectFileImage (image);
	return handle;
}

static HAK_INLINE void mach_dlclose (void* handle)
{
	mach_dlerror_str = "";
	NSUnLinkModule(handle, NSUNLINKMODULE_OPTION_NONE);
}

static HAK_INLINE void* mach_dlsym (void* handle, const char* name)
{
	mach_dlerror_str = "";
	return (void*)NSAddressOfSymbol(NSLookupSymbolInModule(handle, name));
}

static const char* mach_dlerror (void)
{
	int err_no;
	const char* err_file;
	NSLinkEditErrors err;

	if (mach_dlerror_str[0] == '\0')
		NSLinkEditError(&err, &err_no, &err_file, &mach_dlerror_str);

	return mach_dlerror_str;
}
#endif

static void dl_startup (hak_t* hak)
{
#if defined(USE_LTDL)
	lt_dlinit();
#endif
}

static void dl_cleanup (hak_t* hak)
{
#if defined(USE_LTDL)
	lt_dlexit();
#endif
}

/* [NOTE] dirptr/dirlen is a byte string - it is a segment of the modlibdirs
 *        option, which is stored in the byte form precisely because it ends up
 *        here and in dlopen(). only 'name' still needs converting. */
static void* dlopen_pfmod (hak_t* hak, const hak_ooch_t* name, const hak_bch_t* dirptr, const hak_oow_t dirlen, hak_bch_t* bufptr, hak_oow_t bufcapa)
{
	void* handle;
	hak_oow_t len, i, xlen, dlen;
	hak_oow_t bcslen;
#if defined(HAK_OOCH_IS_UCH)
	hak_oow_t ucslen;
#endif

	if (dirptr) /* explicitly given directory */
	{
		dlen = hak_copy_bchars_to_bcstr(bufptr, bufcapa, dirptr, dirlen);

		if (dlen > 0)
		{
		#if defined(__VMS)
			/* do nothing */
		#elif defined(HAK_HAVE_ALT_PATH_SEP)
			if (hak_find_bchar(bufptr, dlen, HAK_ALT_PATH_SEP) &&
			    !hak_find_bchar(bufptr, dlen, HAK_DFL_PATH_SEP))
			{
				if (bufptr[dlen - 1] != HAK_ALT_PATH_SEP) bufptr[dlen++] = HAK_ALT_PATH_SEP;
			}
			else
			{
				if (bufptr[dlen - 1] != HAK_DFL_PATH_SEP) bufptr[dlen++] = HAK_DFL_PATH_SEP;
			}
		#else
			if (bufptr[dlen - 1] != HAK_DFL_PATH_SEP) bufptr[dlen++] = HAK_DFL_PATH_SEP;
		#endif
		}

		/* the prefix is a plain char string literal whatever HAK_OOCH_IS_UCH says, so the
		 * bcstr form is named outright rather than through HAK_IS_PATH_ABSOLUTE() */
		if (hak_is_bcstr_path_absolute(HAK_DEFAULT_PFMODPREFIX))
		{
			/* the explicit directory wins. only the file name part of the prefix
			 * is kept - the directory the prefix carries is dropped */
			len = hak_copy_bcstr(&bufptr[dlen], bufcapa - dlen, hak_get_base_name_from_bcstr_path(HAK_DEFAULT_PFMODPREFIX));
		}
		else
		{
			len = hak_copy_bcstr(&bufptr[dlen], bufcapa - dlen, HAK_DEFAULT_PFMODPREFIX);
		}
		len += dlen;
	}
	else if (hak_is_bcstr_path_absolute(HAK_DEFAULT_PFMODPREFIX))
	{
		/* opening a primitive function module - mostly libhak-xxxx.
		 * if PFMODPREFIX is absolute, never use PFMODDIR */
		dlen = 0;
		len = hak_copy_bcstr(&bufptr[dlen], bufcapa - dlen, HAK_DEFAULT_PFMODPREFIX);
	}
	else
	{
		dlen = hak_copy_bcstr(bufptr, bufcapa, HAK_DEFAULT_PFMODDIR);
		len = hak_copy_bcstr(&bufptr[dlen], bufcapa - dlen, HAK_DEFAULT_PFMODPREFIX);
		len += dlen;
	}

	bcslen = bufcapa - len;
#if defined(HAK_OOCH_IS_UCH)
	hak_convootobcstr(hak, name, &ucslen, &bufptr[len], &bcslen);
#else
	bcslen = hak_copy_bcstr(&bufptr[len], bcslen, name);
#endif

	/* length including the directory, the prefix and the name. but excluding the postfix */
	xlen  = len + bcslen;

	for (i = len; i < xlen; i++)
	{
		/* convert a period(.) to a dash(-) */
		if (bufptr[i] == '.') bufptr[i] = '-';
	}

	hak_copy_bcstr(&bufptr[xlen], bufcapa - xlen, HAK_DEFAULT_PFMODPOSTFIX);

	/* both prefix and postfix attached. for instance, libhak-xxx */
	HAK_DEBUG3(hak, "Opening(ext) PFMOD %hs[%js] - %hs\n", &bufptr[dlen], name, bufptr);
	handle = sys_dl_openext(bufptr);
	if (!handle)
	{
		HAK_DEBUG3(hak, "Unable to open(ext) PFMOD %hs[%js] - %hs\n", &bufptr[dlen], name, sys_dl_error());

		if (dlen > 0)
		{
			/* try the prefixed name alone. holding no separator, it goes to the
			 * search path of the dynamic loader instead of the file system. */
			handle = sys_dl_openext(&bufptr[dlen]);
			if (handle) goto pfmod_open_ok;
			HAK_DEBUG3(hak, "Unable to open(ext) PFMOD %hs[%js] - %hs\n", &bufptr[dlen], name, sys_dl_error());
		}

		/* try without prefix and postfix */
		bufptr[xlen] = '\0';
		handle = sys_dl_openext(&bufptr[len]);
		if (!handle)
		{
			const hak_bch_t* dl_errstr;
			dl_errstr = sys_dl_error();
			HAK_DEBUG3(hak, "Unable to open(ext) PFMOD %hs[%js] - %hs\n", &bufptr[len], name, dl_errstr);
			hak_seterrbfmt(hak, HAK_ESYSERR, "unable to open(ext) PFMOD %js - %hs", name, dl_errstr);

			/* [NOTE] a shorter module id is tried by hak_openmod(), which cuts the
			 *        id at a period and calls here again. nothing is shortened in
			 *        this function - it would hide a library from the directories
			 *        that are yet to be searched. */
		}
		else
		{
			HAK_DEBUG3(hak, "Opened(ext) PFMOD %hs[%js] handle %p\n", &bufptr[len], name, handle);
		}
	}
	else
	{
	pfmod_open_ok:
		HAK_DEBUG3(hak, "Opened(ext) PFMOD %hs[%js] handle %p\n", &bufptr[dlen], name, handle);
	}

	return handle;
}

static void* dlopen_raw (hak_t* hak, const hak_ooch_t* name, hak_bch_t* bufptr, hak_oow_t bufcapa)
{
	void* handle;
	hak_oow_t ucslen, bcslen;

#if defined(HAK_OOCH_IS_UCH)
	bcslen = bufcapa;
	hak_convootobcstr(hak, name, &ucslen, bufptr, &bcslen);
#else
	bcslen = hak_copy_bcstr(bufptr, bufcapa, name);
#endif

	if (hak_find_bchar(bufptr, bcslen, '.'))
	{
		handle = sys_dl_open(bufptr);
		if (!handle)
		{
			const hak_bch_t* dl_errstr;
			dl_errstr = sys_dl_error();
			HAK_DEBUG2(hak, "Unable to open DL %hs - %hs\n", bufptr, dl_errstr);
			hak_seterrbfmt(hak, HAK_ESYSERR, "unable to open DL %js - %hs", name, dl_errstr);
		}
		else HAK_DEBUG2(hak, "Opened DL %hs handle %p\n", bufptr, handle);
	}
	else
	{
		handle = sys_dl_openext(bufptr);
		if (!handle)
		{
			const hak_bch_t* dl_errstr;
			dl_errstr = sys_dl_error();
			HAK_DEBUG2(hak, "Unable to open(ext) DL %hs - %hs\n", bufptr, dl_errstr);
			hak_seterrbfmt(hak, HAK_ESYSERR, "unable to open(ext) DL %js - %hs", name, dl_errstr);
		}
		else HAK_DEBUG2(hak, "Opened(ext) DL %hs handle %p\n", bufptr, handle);
	}

	return handle;
}

static void* dl_open (hak_t* hak, const hak_ooch_t* name, int flags)
{
#if defined(USE_LTDL) || defined(USE_DLFCN) || defined(USE_SHL) || defined(USE_MACH_O_DYLD) || defined(USE_WIN_DLL)
	hak_bch_t stabuf[128], * bufptr;
	void* handle = HAK_NULL;
	hak_oow_t bufcapa;
	const hak_bch_t* modlibdirs;
	#if defined(HAK_OOCH_IS_UCH)
	hak_oow_t ucslen;
	#endif

	modlibdirs = hak->option.modlibdirs_b;

	#if defined(HAK_OOCH_IS_UCH)
	if (hak_convootobcstr(hak, name, &ucslen, HAK_NULL, &bufcapa) <= -1) return HAK_NULL;
	#else
	bufcapa = hak_count_bcstr(name);
	#endif

	/* modlibdirs is stored in the byte form too, so no conversion is needed
	 * here. multiple directories separated by a colon can be specified for
	 * HAK_OPT_MODLIBDIRS - use the total length to secure space, for
	 * simplicity. */
	bufcapa += (modlibdirs && modlibdirs[0] != '\0')?
		hak_count_bcstr(modlibdirs): HAK_COUNTOF(HAK_DEFAULT_PFMODDIR);

	/* HAK_COUNTOF(HAK_DEFAULT_PFMODPREFIX) and HAK_COUNTOF(HAK_DEFAULT_PFMODPOSTIFX)
	 * include the terminating nulls. Never mind about the extra 2 characters. */
	bufcapa += HAK_COUNTOF(HAK_DEFAULT_PFMODPREFIX) + HAK_COUNTOF(HAK_DEFAULT_PFMODPOSTFIX) + 1;

	if (bufcapa <= HAK_COUNTOF(stabuf)) bufptr = stabuf;
	else
	{
		bufptr = (hak_bch_t*)hak_allocmem(hak, bufcapa * HAK_SIZEOF(*bufptr));
		if (!bufptr) return HAK_NULL;
	}

	if (flags & HAK_VMPRIM_DLOPEN_PFMOD)
	{
		if (modlibdirs && modlibdirs[0] != '\0')
		{
			const hak_bch_t* ptr, * end, * seg;

			ptr = modlibdirs;
			end = modlibdirs + hak_count_bcstr(modlibdirs);
			seg = ptr;

			while (ptr <= end)
			{
				if (ptr == end || *ptr == MODDIR_SEP)
				{
					if (ptr - seg > 0)
					{
						handle = dlopen_pfmod(hak, name, seg, ptr - seg, bufptr, bufcapa);
						if (handle) break;
					}

					if (ptr == end) break;
					seg = ptr + 1;
				}
				ptr++;
			}

		}

		if (!handle) handle = dlopen_pfmod(hak, name, HAK_NULL, 0, bufptr, bufcapa);
	}
	else
	{
		/* opening a raw shared object without a prefix and/or a postfix */
		handle = dlopen_raw(hak, name, bufptr, bufcapa);
	}

	if (bufptr != stabuf) hak_freemem(hak, bufptr);
	return handle;

#else

/* TODO: support various platforms */
	/* TODO: implemenent this */
	HAK_DEBUG1(hak, "Dynamic loading not implemented - cannot open %js\n", name);
	hak_seterrbfmt(hak, HAK_ENOIMPL, "dynamic loading not implemented - cannot open %js", name);
	return HAK_NULL;
#endif
}

static void dl_close (hak_t* hak, void* handle)
{
#if defined(USE_LTDL) || defined(USE_DLFCN) || defined(USE_SHL) || defined(USE_MACH_O_DYLD) || defined(USE_WIN_DLL)
	HAK_DEBUG1(hak, "Closed DL handle %p\n", handle);
	sys_dl_close(handle);

#else
	/* TODO: implemenent this */
	HAK_DEBUG1(hak, "Dynamic loading not implemented - cannot close handle %p\n", handle);
#endif
}

static void* dl_getsym (hak_t* hak, void* handle, const hak_ooch_t* name)
{
#if defined(USE_LTDL) || defined(USE_DLFCN) || defined(USE_SHL) || defined(USE_MACH_O_DYLD) || defined(USE_WIN_DLL)
	hak_bch_t stabuf[64], * bufptr;
	hak_oow_t bufcapa, ucslen, bcslen, i;
	const hak_bch_t* symname;
	void* sym;

	#if defined(HAK_OOCH_IS_UCH)
	if (hak_convootobcstr(hak, name, &ucslen, HAK_NULL, &bcslen) <= -1) return HAK_NULL;
	#else
	bcslen = hak_count_bcstr(name);
	#endif

	if (bcslen >= HAK_COUNTOF(stabuf) - 2)
	{
		bufcapa = bcslen + 3;
		bufptr = (hak_bch_t*)hak_allocmem(hak, bufcapa * HAK_SIZEOF(*bufptr));
		if (!bufptr) return HAK_NULL;
	}
	else
	{
		bufcapa = HAK_COUNTOF(stabuf);
		bufptr = stabuf;
	}

	bcslen = bufcapa - 1;
	#if defined(HAK_OOCH_IS_UCH)
	hak_convootobcstr(hak, name, &ucslen, &bufptr[1], &bcslen);
	#else
	bcslen = hak_copy_bcstr(&bufptr[1], bcslen, name);
	#endif

	/* convert a period(.) to an underscore(_) */
	for (i = 1; i <= bcslen; i++) if (bufptr[i] == '.') bufptr[i] = '_';

	symname = &bufptr[1]; /* try the name as it is */
	sym = sys_dl_getsym(handle, symname);
	if (!sym)
	{
		bufptr[0] = '_';
		symname = &bufptr[0]; /* try _name */
		sym = sys_dl_getsym(handle, symname);
		if (!sym)
		{
			bufptr[bcslen + 1] = '_';
			bufptr[bcslen + 2] = '\0';

			symname = &bufptr[1]; /* try name_ */
			sym = sys_dl_getsym(handle, symname);

			if (!sym)
			{
				symname = &bufptr[0]; /* try _name_ */
				sym = sys_dl_getsym(handle, symname);
				if (!sym)
				{
					const hak_bch_t* dl_errstr;
					dl_errstr = sys_dl_error();
					HAK_DEBUG3(hak, "Failed to get module symbol %js from handle %p - %hs\n", name, handle, dl_errstr);
					hak_seterrbfmt(hak, HAK_ENOENT, "unable to get module symbol %hs - %hs", symname, dl_errstr);

				}
			}
		}
	}

	if (sym) HAK_DEBUG3(hak, "Loaded module symbol %js from handle %p - %hs\n", name, handle, symname);
	if (bufptr != stabuf) hak_freemem(hak, bufptr);
	return sym;

#else
	/* TODO: IMPLEMENT THIS */
	HAK_DEBUG2(hak, "Dynamic loading not implemented - Cannot load module symbol %js from handle %p\n", name, handle);
	hak_seterrbfmt(hak, HAK_ENOIMPL, "dynamic loading not implemented - Cannot load module symbol %js from handle %p", name, handle);
	return HAK_NULL;
#endif
}

/* -----------------------------------------------------------------
 * EVENT CALLBACKS
 * ----------------------------------------------------------------- */

/*#define ENABLE_LOG_INITIALLY*/

static HAK_INLINE void reset_log_to_default (xtn_t* xtn)
{
#if defined(ENABLE_LOG_INITIALLY)
	xtn->log.fd = STDERR_FILENO;
	xtn->log.fd_flags = 0;
	#if defined(HAVE_ISATTY)
	if (isatty(xtn->log.fd)) xtn->log.fd_flags |= LOGFD_TTY;
	#endif
#else
	xtn->log.fd = -1;
	xtn->log.fd_flags = 0;
#endif

#if defined(HAVE_ISATTY)
	if (isatty(STDERR_FILENO)) xtn->log.fd_flags |= LOGFD_STDERR_TTY;
	if (isatty(STDOUT_FILENO)) xtn->log.fd_flags |= LOGFD_STDOUT_TTY;
#endif
}

static HAK_INLINE void chain (hak_t* hak)
{
	xtn_t* xtn = GET_XTN(hak);

	GLOBAL_LOCK();
	xtn->prev = HAK_NULL;
	xtn->next = g_hak;

	if (g_hak) GET_XTN(g_hak)->prev = hak;
	g_hak = hak; /* the new node is the head whether or not the list was empty */
	GLOBAL_UNLOCK();
}

static HAK_INLINE void unchain (hak_t* hak)
{
	xtn_t* xtn = GET_XTN(hak);

	GLOBAL_LOCK();
	if (xtn->prev) GET_XTN(xtn->prev)->next = xtn->next;
	else g_hak = xtn->next;
	if (xtn->next) GET_XTN(xtn->next)->prev = xtn->prev;
	xtn->prev = HAK_NULL;
	xtn->next = HAK_NULL;
	GLOBAL_UNLOCK();
}

static void cb_on_fini (hak_t* hak)
{
	xtn_t* xtn = GET_XTN(hak);
	if ((xtn->log.fd_flags & LOGFD_OPENED_HERE) && xtn->log.fd >= 0) close(xtn->log.fd);
	reset_log_to_default(xtn);
	unchain(hak);
}

static void cb_halting (hak_t* hak)
{
	xtn_t* xtn = GET_XTN(hak);
	xtn->ev.halting = 1; /* once set, vm_sleep() is supposed to return without waiting */
}

static void cb_on_option (hak_t* hak, hak_option_t id, const void* value)
{
	xtn_t* xtn = GET_XTN(hak);
	int fd;

	if (id != HAK_OPT_LOG_TARGET_BCSTR && id != HAK_OPT_LOG_TARGET_UCSTR &&
	    id != HAK_OPT_LOG_TARGET_BCS && id != HAK_OPT_LOG_TARGET_UCS) return; /* return success. not interested */

#if defined(_WIN32)
	#if defined(HAK_OOCH_IS_UCH) && (HAK_SIZEOF_UCH_T == HAK_SIZEOF_WCHAR_T)
	fd = _wopen((const wchar_t*)hak->option.log_target_u, _O_CREAT | _O_WRONLY | _O_APPEND | _O_BINARY , 0644);
	#else
	fd = _open(hak->option.log_target_b, _O_CREAT | _O_WRONLY | _O_APPEND | _O_BINARY , 0644);
	#endif
#else
	fd = open(hak->option.log_target_b, O_CREAT | O_WRONLY | O_APPEND , 0644);
#endif
	if (fd == -1)
	{
		/* TODO: any warning that log file not opened??? */
	}
	else
	{
		if ((xtn->log.fd_flags & LOGFD_OPENED_HERE) && xtn->log.fd >= 0) close(xtn->log.fd);

		xtn->log.fd = fd;
		xtn->log.fd_flags &= ~LOGFD_TTY;
		xtn->log.fd_flags |= LOGFD_OPENED_HERE;
	#if defined(HAVE_ISATTY)
		if (isatty(xtn->log.fd))
		{
			xtn->log.fd_flags |= LOGFD_TTY;
			if (fd == STDERR_FILENO) xtn->log.fd_flags |= LOGFD_STDERR_TTY;
			else if (fd == STDOUT_FILENO) xtn->log.fd_flags |= LOGFD_STDOUT_TTY;
		}
	#endif
	}
}

#if defined(__OS2__) && defined(TCPV40HDRS)
static int os2_socket_pair (int p[2])
{
	int x = -1, y = -1, z;
	struct sockaddr_un sa;
	PTIB tib;
	PPIB pib;
	ULONG msec, idx;

	DosGetInfoBlocks(&tib, &pib);
	DosQuerySysInfo(QSV_MS_COUNT, QSV_MS_COUNT, &msec, HAK_SIZEOF(msec));

	x = socket(PF_OS2, SOCK_STREAM, 0);
	if (x <= -1) goto oops;

	idx = msec;

attempt_to_bind:
	HAK_MEMSET(&sa, 0, HAK_SIZEOF(sa));
	sa.sun_family = AF_OS2;

	/* OS/2 mandates the socket name should begin with \socket\ */
	sprintf (sa.sun_path, "\\socket\\hak-%08lx-%08lx-%08lx", (unsigned long int)pib->pib_ulpid, (unsigned long int)tib->tib_ptib2->tib2_ultid, (unsigned long int)idx);

	if (bind(x, (struct sockaddr*)&sa, HAK_SIZEOF(sa)) <= -1)
	{
		if (sock_errno() != SOCEADDRINUSE) goto oops;
		if (idx - msec > 9999) goto oops; /* failure after many attempts */

		idx++;
		goto attempt_to_bind;
	}
	if (listen(x, 1) <= -1) goto oops;

	y = socket(PF_OS2, SOCK_STREAM, 0);
	if (y <= -1) goto oops;
	if (connect(y, (struct sockaddr*)&sa, HAK_SIZEOF(sa)) <= -1) goto oops;
	z = accept(x, HAK_NULL, HAK_NULL);
	if (z <= -1) goto oops;

	soclose(x);
	p[0] = z;
	p[1] = y;
	return 0;

oops:
	if (y >= 0) soclose(y);
	if (x >= 0) soclose(x);
	return -1;
}
#endif

static int open_pipes (hak_t* hak, int p[2])
{
#if defined(_WIN32)
	if (_pipe(p, 256, _O_BINARY | _O_NOINHERIT) == -1)
	{
		hak_seterrbfmtwithsyserr(hak, 0, errno, "unable to create pipes");
		return -1;
	}

#elif defined(__OS2__)
	#if defined(TCPV40HDRS)
	/* neither pipe nor socketpair available */
	if (os2_socket_pair(p) == -1)
	#else
	if (socketpair(AF_LOCAL, SOCK_STREAM, 0, p) == -1)
	#endif
	{
		hak_seterrbfmtwithsyserr(hak, 2, sock_errno(), "unable to create pipes");
		return -1;
	}
#elif defined(__DOS__)
	hak_seterrbfmt(hak, HAK_ENOIMPL, "unable to create pipes - not supported");
	return -1;
#elif defined(HAVE_PIPE2) && defined(O_CLOEXEC) && defined(O_NONBLOCK)
	if (pipe2(p, O_CLOEXEC | O_NONBLOCK) == -1)
	{
		hak_seterrbfmtwithsyserr(hak, 0, errno, "unable to create pipes");
		return -1;
	}

#else
	if (pipe(p) == -1)
	{
		hak_seterrbfmtwithsyserr(hak, 0, errno, "unable to create pipes");
		return -1;
	}
#endif

#if defined(_WIN32)
	/* Any equivalent in _WIN32?
	{
		u_long flags;
		flags = 1;
		ioctl(p[0], FIONBIO, &flags);
		ioctl(p[1], FIONBIO, &flags);
	}
	*/
#elif defined(__OS2__)
	{
		int flags = 1; /* don't block */
		ioctl(p[0], FIONBIO, (char*)&flags, HAK_SIZEOF(flags));
		ioctl(p[1], FIONBIO, (char*)&flags, HAK_SIZEOF(flags));
	}
#elif defined(HAVE_PIPE2) && defined(O_CLOEXEC) && defined(O_NONBLOCK)
	/* do nothing */
#else
	{
		int flags;
	#if defined(FD_CLOEXEC) && defined(F_GETFD) && defined(F_SETFD)
		flags = fcntl(p[0], F_GETFD);
		if (flags >= 0) fcntl(p[0], F_SETFD, flags | FD_CLOEXEC);
		flags = fcntl(p[1], F_GETFD);
		if (flags >= 0) fcntl(p[1], F_SETFD, flags | FD_CLOEXEC);
	#endif
	#if defined(O_NONBLOCK) && defined(F_GETFL) && defined(F_SETFL)
		flags = fcntl(p[0], F_GETFL);
		if (flags >= 0) fcntl(p[0], F_SETFL, flags | O_NONBLOCK);
		flags = fcntl(p[1], F_GETFL);
		if (flags >= 0) fcntl(p[1], F_SETFL, flags | O_NONBLOCK);
	#endif
	}
#endif

	return 0;
}

static void close_pipes (hak_t* hak, int p[2])
{
#if defined(_WIN32)
	_close(p[0]);
	_close(p[1]);
#elif defined(__OS2__)
	soclose(p[0]);
	soclose(p[1]);
#else
	close(p[0]);
	close(p[1]);
#endif
	p[0] = -1;
	p[1] = -1;
}

static int cb_vm_startup (hak_t* hak)
{
	xtn_t* xtn = GET_XTN(hak);
	int sigfd_pcount = 0;
	int iothr_pcount = 0, flags;
#if defined(USE_POLL)
	int pollctx_inited = 0;
#endif

#if defined(_WIN32)
	xtn->waitable_timer = CreateWaitableTimer(HAK_NULL, TRUE, HAK_NULL);
#endif

#if defined(USE_DEVPOLL)
	xtn->ep = open("/dev/poll", O_RDWR);
	if (xtn->ep == -1)
	{
		hak_seterrwithsyserr(hak, 0, errno);
		HAK_DEBUG1(hak, "Cannot create devpoll - %hs\n", strerror(errno));
		goto oops;
	}

	#if defined(FD_CLOEXEC)
	flags = fcntl(xtn->ep, F_GETFD);
	if (flags >= 0) fcntl(xtn->ep, F_SETFD, flags | FD_CLOEXEC);
	#endif

#elif defined(USE_KQUEUE)
	#if defined(HAVE_KQUEUE1) && defined(O_CLOEXEC)
	xtn->ep = kqueue1(O_CLOEXEC);
	if (xtn->ep == -1) xtn->ep = kqueue();
	#else
	xtn->ep = kqueue();
	#endif
	if (xtn->ep == -1)
	{
		hak_seterrwithsyserr(hak, 0, errno);
		HAK_DEBUG1(hak, "Cannot create kqueue - %hs\n", strerror(errno));
		goto oops;
	}

	#if defined(FD_CLOEXEC)
	flags = fcntl(xtn->ep, F_GETFD);
	if (flags >= 0 && !(flags & FD_CLOEXEC)) fcntl(xtn->ep, F_SETFD, flags | FD_CLOEXEC);
	#endif

#elif defined(USE_EPOLL)
	#if defined(HAVE_EPOLL_CREATE1) && defined(EPOLL_CLOEXEC)
	xtn->ep = epoll_create1(EPOLL_CLOEXEC);
	if (xtn->ep == -1) xtn->ep = epoll_create(1024);
	#else
	xtn->ep = epoll_create(1024);
	#endif
	if (xtn->ep == -1)
	{
		hak_seterrwithsyserr(hak, 0, errno);
		HAK_DEBUG1(hak, "Cannot create epoll - %hs\n", strerror(errno));
		goto oops;
	}

	#if defined(FD_CLOEXEC)
	flags = fcntl(xtn->ep, F_GETFD);
	if (flags >= 0 && !(flags & FD_CLOEXEC)) fcntl(xtn->ep, F_SETFD, flags | FD_CLOEXEC);
	#endif

#elif defined(USE_POLL)

	if (hak_sys_poll_ctx_init(&xtn->pollctx) <= -1)
	{
		hak_seterrwithsyserr(hak, 0, errno);
		HAK_DEBUG1(hak, "Cannot create poll context - %hs\n", strerror(errno));
		goto oops;
	}
	pollctx_inited = 1;

	MUTEX_INIT(&xtn->ev.reg.pmtx);

#elif defined(USE_SELECT)
	FD_ZERO(&xtn->ev.reg.rfds);
	FD_ZERO(&xtn->ev.reg.wfds);
	xtn->ev.reg.maxfd = -1;
	xtn->ev.reg.epoch = 0;
	MUTEX_INIT(&xtn->ev.reg.smtx);
#endif /* USE_DEVPOLL */

	if (open_pipes(hak, xtn->sigfd.p) <= -1) goto oops;
	sigfd_pcount = 2;

#if defined(USE_THREAD)
	if (open_pipes(hak, xtn->iothr.p) <= -1) goto oops;
	iothr_pcount = 2;

	if (_add_poll_fd(hak, xtn->iothr.p[0], XPOLLIN) <= -1) goto oops;

	pthread_mutex_init(&xtn->ev.mtx, HAK_NULL);
	pthread_cond_init(&xtn->ev.cnd, HAK_NULL);
	pthread_cond_init(&xtn->ev.cnd2, HAK_NULL);
	xtn->ev.halting = 0;

	xtn->iothr.abort = 0;
	xtn->iothr.up = 0;
	/*pthread_create (&xtn->iothr, HAK_NULL, iothr_main, hak);*/

#endif /* USE_THREAD */

	xtn->vm_running = 1;
	return 0;

oops:
#if defined(USE_THREAD)
	if (iothr_pcount > 0) close_pipes(hak, xtn->iothr.p);
#endif

	if (sigfd_pcount > 0) close_pipes(hak, xtn->sigfd.p);

#if defined(USE_DEVPOLL) || defined(USE_EPOLL)
	if (xtn->ep >= 0)
	{
		close(xtn->ep);
		xtn->ep = -1;
	}
#endif
#if defined(USE_POLL)
	if (pollctx_inited) hak_sys_poll_ctx_fini(&xtn->pollctx);
#endif

	return -1;
}

static void cb_vm_cleanup (hak_t* hak)
{
	xtn_t* xtn = GET_XTN(hak);

	xtn->vm_running = 0;

#if defined(_WIN32)
	if (xtn->waitable_timer)
	{
		CloseHandle(xtn->waitable_timer);
		xtn->waitable_timer = HAK_NULL;
	}
#endif

#if defined(USE_THREAD)
	if (xtn->iothr.up)
	{
		xtn->iothr.abort = 1;
		write(xtn->iothr.p[1], "Q", 1);
		pthread_cond_signal(&xtn->ev.cnd);
		pthread_join(xtn->iothr.thr, HAK_NULL);
		xtn->iothr.up = 0;
	}
	pthread_cond_destroy(&xtn->ev.cnd);
	pthread_cond_destroy(&xtn->ev.cnd2);
	pthread_mutex_destroy(&xtn->ev.mtx);

	_del_poll_fd(hak, xtn->iothr.p[0]);
	close_pipes(hak, xtn->iothr.p);
#endif /* USE_THREAD */

	close_pipes(hak, xtn->sigfd.p);

#if defined(USE_DEVPOLL)
	if (xtn->ep >= 0)
	{
		close(xtn->ep);
		xtn->ep = -1;
	}
	/*destroy_poll_data_space(hak);*/
#elif defined(USE_KQUEUE)
	if (xtn->ep >= 0)
	{
		close(xtn->ep);
		xtn->ep = -1;
	}
#elif defined(USE_EPOLL)
	if (xtn->ep >= 0)
	{
		close(xtn->ep);
		xtn->ep = -1;
	}
#elif defined(USE_POLL)
	if (xtn->ev.reg.ptr)
	{
		hak_freemem(hak, xtn->ev.reg.ptr);
		xtn->ev.reg.ptr = HAK_NULL;
		xtn->ev.reg.len = 0;
		xtn->ev.reg.capa = 0;
	}
	if (xtn->ev.buf)
	{
		hak_freemem(hak, xtn->ev.buf);
		xtn->ev.buf = HAK_NULL;
	}
	/*destroy_poll_data_space(hak);*/
	MUTEX_DESTROY(&xtn->ev.reg.pmtx);
	hak_sys_poll_ctx_fini(&xtn->pollctx);
#elif defined(USE_SELECT)
	FD_ZERO(&xtn->ev.reg.rfds);
	FD_ZERO(&xtn->ev.reg.wfds);
	xtn->ev.reg.maxfd = -1;
	MUTEX_DESTROY(&xtn->ev.reg.smtx);
#endif
}

/* -----------------------------------------------------------------
 * STANDARD HAK
 * ----------------------------------------------------------------- */
#if defined(_WIN32)
static const wchar_t* msw_exception_name (DWORD excode)
{
	switch (excode)
	{
		case EXCEPTION_ACCESS_VIOLATION:          return L"Access violation exception";
		case EXCEPTION_ARRAY_BOUNDS_EXCEEDED:     return L"Array bounds exceeded";
		case EXCEPTION_BREAKPOINT:                return L"Breakpoint";
		case EXCEPTION_DATATYPE_MISALIGNMENT:     return L"Float datatype misalignment";
		case EXCEPTION_FLT_DENORMAL_OPERAND:      return L"Float denormal operand";
		case EXCEPTION_FLT_DIVIDE_BY_ZERO:        return L"Float divide by zero";
		case EXCEPTION_FLT_INEXACT_RESULT:        return L"Float inexact result";
		case EXCEPTION_FLT_OVERFLOW:              return L"Float overflow";
		case EXCEPTION_FLT_STACK_CHECK:           return L"Float stack check";
		case EXCEPTION_FLT_UNDERFLOW:             return L"Float underflow";
		case EXCEPTION_ILLEGAL_INSTRUCTION:       return L"Illegal instruction";
		case EXCEPTION_IN_PAGE_ERROR:             return L"In page error";
		case EXCEPTION_INT_DIVIDE_BY_ZERO:        return L"Integer divide by zero";
		case EXCEPTION_INT_OVERFLOW:              return L"Integer overflow";
		case EXCEPTION_INVALID_DISPOSITION:       return L"Invalid disposition";
		case EXCEPTION_NONCONTINUABLE_EXCEPTION:  return L"Noncontinuable exception";
		case EXCEPTION_PRIV_INSTRUCTION:          return L"Priv instruction";
		case EXCEPTION_SINGLE_STEP:               return L"Single step";
		case EXCEPTION_STACK_OVERFLOW:            return L"Stack overflow";
		default:                                  return L"Unknown exception";
	}
}

static const wchar_t* msw_exception_opname (const ULONG opcode)
{
	switch (opcode)
	{
		case 0: return L"Read attempt from inaccessible data";
		case 1: return L"Write attempt to inaccessible data";
		case 8: return L"User-mode data execution prevention violation";
		default: return L"Unknown exception operation";
	}
}

static LONG WINAPI msw_exception_filter (struct _EXCEPTION_POINTERS* exinfo)
{
	DWORD excode;
	static wchar_t exmsg[256];
	static wchar_t expath[128];

#if 0
#if defined(_WIN32_WINNT) && (_WIN32_WINNT >= 0x0601)
	{
		HMODULE mod;
	#if defined(_WIN32_WINNT) && (_WIN32_WINNT >= 0x0501)
		/*MODULEINFO modinfo;*/
	#endif
		GetModuleHandleExW(GET_MODULE_HANDLE_EX_FLAG_FROM_ADDRESS, exinfo->ExceptionRecord->ExceptionAddress, &mod);
		/*GetModuleInformation (GetCurrentProcess(), mod, &modinfo, HAK_SIZEOF(modinfo));*/
		GetModuleFileNameExW(GetCurrentProcess(), mod, expath, HAK_COUNTOF(expath));

		/* on windows 7 or later GetModuleFileNameExW is actually K32GetModuleFileNameExW residing in kernel32.dll.
		 * on windows xp/vista, it's inside psapi.dll. i don't want to care to selectively link psapi.lib or load psapi.dll.
		 * if you set _WIN32_WINNT <= 0x0600, it just fall back to GetModuleFileNameW */
	}
#else
	GetModuleFileNameW(HAK_NULL, expath, HAK_COUNTOF(expath));
#endif
#else
	/* never mind. just use the old GetMOduleFileNameW... */
	GetModuleFileNameW(HAK_NULL, expath, HAK_COUNTOF(expath));
#endif

	excode = exinfo->ExceptionRecord->ExceptionCode;
	if (excode == EXCEPTION_BREAKPOINT) return EXCEPTION_CONTINUE_SEARCH;

	if (excode == EXCEPTION_ACCESS_VIOLATION || excode == EXCEPTION_IN_PAGE_ERROR)
	{
		_snwprintf(exmsg, HAK_COUNTOF(exmsg), L"Exception %s(%u) at 0x%p - Invalid operation at 0x%p - %s",
			msw_exception_name(excode), (unsigned int)excode,
			exinfo->ExceptionRecord->ExceptionAddress,
			(PVOID)exinfo->ExceptionRecord->ExceptionInformation[1],
			msw_exception_opname(exinfo->ExceptionRecord->ExceptionInformation[0])
		);
	}
	else
	{
		_snwprintf(exmsg, HAK_COUNTOF(exmsg), L"Exception %s(%u) at 0x%p",
			msw_exception_name(excode), (unsigned int)excode,
			exinfo->ExceptionRecord->ExceptionAddress
		);
	}

	/* TODO: use a global output callback like vmprim.assertfail().
	 *       vmprim.assertfail() requires 'hak'. so i need another global level callback for this */
	MessageBoxW(NULL, exmsg, expath, MB_OK | MB_ICONERROR);

	/*return EXCEPTION_CONTINUE_SEARCH;*/
	/*return EXCEPTION_CONTINUE_EXECUTION;*/
	return EXCEPTION_EXECUTE_HANDLER;
}
#endif

hak_t* hak_openstdwithmmgr (hak_mmgr_t* mmgr, hak_oow_t xtnsize, hak_errinf_t* errinf)
{
	hak_t* hak;
	hak_vmprim_t vmprim;
	hak_cb_t cb;
#if defined(_WIN32)
	HINSTANCE k32;
#endif

	HAK_MEMSET(&vmprim, 0, HAK_SIZEOF(vmprim));
	vmprim.alloc_heap = alloc_heap;
	vmprim.free_heap = free_heap;
	vmprim.log_write = log_write;
	vmprim.syserrstrb = hak_syserrstrb;
	vmprim.assertfail = _assertfail;
	vmprim.dl_startup = dl_startup;
	vmprim.dl_cleanup = dl_cleanup;
	vmprim.dl_open = dl_open;
	vmprim.dl_close = dl_close;
	vmprim.dl_getsym = dl_getsym;
	vmprim.vm_gettime = vm_gettime;
	vmprim.vm_muxadd = vm_muxadd;
	vmprim.vm_muxdel = vm_muxdel;
	vmprim.vm_muxmod = vm_muxmod;
	vmprim.vm_muxwait = vm_muxwait;
	vmprim.vm_sleep = vm_sleep;
	vmprim.vm_getsigfd = vm_getsigfd;
	vmprim.vm_getsig = vm_getsig;
	vmprim.vm_setsig = vm_setsig;
	vmprim.vm_catchsig = vm_catchsig;

	hak = hak_open(mmgr, HAK_SIZEOF(xtn_t) + xtnsize, &vmprim, errinf);
	if (HAK_UNLIKELY(!hak)) return HAK_NULL;

	/* adjust the object size by the sizeof xtn_t so that hak_getxtn() returns the right pointer. */
	hak->_instsize += HAK_SIZEOF(xtn_t);

	chain(hak); /* call chian() before hak_regcb() as fini_hak() calls unchain() */
	reset_log_to_default (GET_XTN(hak));

	HAK_MEMSET(&cb, 0, HAK_SIZEOF(cb));
	cb.on_fini   = cb_on_fini;
	cb.halting   = cb_halting;
	cb.on_option = cb_on_option;
	cb.vm_startup = cb_vm_startup;
	cb.vm_cleanup = cb_vm_cleanup;
	if (!hak_regcb(hak, &cb))
	{
		if (errinf) hak_geterrinf(hak, errinf);
		unchain(hak); /* if registered properly, this would not be needed. but registration failed */
		hak_close(hak);
		return HAK_NULL;
	}

#if defined(_WIN32)
	SetUnhandledExceptionFilter(msw_exception_filter);

	k32 = LoadLibrary(TEXT("kernel32.dll"));
	if (k32)
	{
		xtn_t* xtn = GET_XTN(hak);
		xtn->get_large_page_minimum = (WINAPI SIZE_T (*)(void))GetProcAddress(k32, "GetLargePageMinimum");
		xtn->get_tick_count64 = (WINAPI ULONGLONG (*)(void))GetProcAddress(k32, "GetTickCount64");
		FreeLibrary(k32);
	}
#endif

	return hak;
}

hak_t* hak_openstd (hak_oow_t xtnsize, hak_errinf_t* errinf)
{
	return hak_openstdwithmmgr(&sys_mmgr, xtnsize, errinf);
}

/* --------------------------------------------------------------------- */

/* The type a file name is held in.
 *
 * Windows' narrow entry points convert a path through the process ANSI code
 * page, so a name outside that code page cannot be opened at all. On a wide
 * build hak_uch_t is UTF-16 there, which is what the W entry points want, so
 * the name is kept in that form and handed to them unconverted. Everywhere
 * else a byte string is what the platform takes.
 *
 * The FN_xxx macros below let the body of open_cci_stream() be written once
 * rather than twice. */
#if defined(HAK_OOCH_IS_UCH) && defined(_WIN32)
typedef hak_uch_t fn_char_t;
#	define FN_CHAR_IS_UCH        (1)
#	define FN_COUNT(p)           hak_count_ucstr(p)
#	define FN_COPY_CHARS(d,s,l)  hak_copy_uchars(d,s,l)
#	define FN_COPY_NAME(d,c,s)   hak_copy_ucstr(d,c,s)
#	define FN_FIND_CHAR(p,l,c)   hak_find_uchar(p,l,c)
#	define FN_FIND_CHAR_IN_STR(p,c) hak_find_uchar_in_ucstr(p,c)
#	define FN_BASE_NAME(p)       hak_get_base_name_from_ucstr_path(p)
#	define FN_INCDIRS(hak)       ((hak)->option.incdirs_u)
	/* the mode string has to be wide for _wfopen() as well. this arm is
	 * windows only, so it matches the "rb" FOPEN_R_FLAGS uses there. */
#	define FN_FOPEN(p)           _wfopen(p, L"rb")
#	define FN_FMT                "%ls"
#else
typedef hak_bch_t fn_char_t;
#	define FN_CHAR_IS_BCH        (1)
#	define FN_COUNT(p)           hak_count_bcstr(p)
#	define FN_COPY_CHARS(d,s,l)  hak_copy_bchars(d,s,l)
#	define FN_COPY_NAME(d,c,s)   hak_copy_bcstr(d,c,s)
#	define FN_FIND_CHAR(p,l,c)   hak_find_bchar(p,l,c)
#	define FN_FIND_CHAR_IN_STR(p,c) hak_find_bchar_in_bcstr(p,c)
#	define FN_BASE_NAME(p)       hak_get_base_name_from_bcstr_path(p)
#	define FN_INCDIRS(hak)       ((hak)->option.incdirs_b)
#	define FN_FOPEN(p)           fopen(p, FOPEN_R_FLAGS)
#	define FN_FMT                "%hs"
#endif

typedef struct bb_t bb_t;
struct bb_t
{
	char buf[4096]; /* read buffer */
	hak_oow_t pos;
	hak_oow_t len;

	FILE* fp;
	fn_char_t* fn;
	int no_dir; /* fn carries no directory to resolve an include against */
};

#if defined(__DOS__) || defined(_WIN32) || defined(__OS2__)
#define FOPEN_R_FLAGS "rb"
#else
#define FOPEN_R_FLAGS "r"
#endif

static HAK_INLINE void _fill_cciarg_unique_id (hak_t* hak, hak_io_cciarg_t* arg, const void* dptr, hak_oow_t dlen)
{
	if (dlen > HAK_SIZEOF(arg->unique_id))
	{
		HAK_ASSERT(hak, HAK_SIZEOF(arg->unique_id) >= HAK_SHA256_DIGEST_LEN);
		hak_sha256_digest(arg->unique_id, dptr, dlen);
		arg->unique_id_len = HAK_SHA256_DIGEST_LEN;
	}
	else
	{
		HAK_MEMCPY(arg->unique_id, dptr, dlen);
		arg->unique_id_len = dlen;
	}
}

static void fill_cciarg_unique_id (hak_t* hak, hak_io_cciarg_t* arg, const fn_char_t* path)
{
#if defined(_WIN32)
	/* the volume serial number plus the file index is what windows offers in
	 * place of dev+ino. it is the same for every spelling of a path and for
	 * every hard link to one file, which is exactly the property wanted. */
	HANDLE h;
	bb_t* bb;

	bb = (bb_t*)arg->handle;
	if (bb->fp)
	{
		int fd = fileno(bb->fp);
		if (fd >= 0)
		{
			h = (HANDLE)_get_osfhandle(fd);
			if (h != INVALID_HANDLE_VALUE && h != (HANDLE)-2)
			{
				BY_HANDLE_FILE_INFORMATION bhfi;
				struct
				{
					DWORD vol;
					DWORD idxhi;
					DWORD idxlo;
				} tmp;
				if (GetFileInformationByHandle(h, &bhfi))
				{
					HAK_MEMSET(&tmp, 0, HAK_SIZEOF(tmp));
					tmp.vol = bhfi.dwVolumeSerialNumber;
					tmp.idxhi = bhfi.nFileIndexHigh;
					tmp.idxlo = bhfi.nFileIndexLow;
					_fill_cciarg_unique_id(hak, arg, &tmp, HAK_SIZEOF(tmp));
					return;
				}
			}
		}
	}

#elif defined(__VMS)
	/* st_dev is a POINTER to the device name here, not an inline array, and
	 * st_ino is the three-word file id. The two together identify the file
	 * exactly, but the device name is variable length, so the pair is hashed
	 * rather than stored raw. */
	struct stat st;
	if (stat(path, &st) >= 0)
	{
		hak_sha256_ctx_t ctx;
		hak_sha256_init(&ctx);
		if (st.st_dev) hak_sha256_update(&ctx, st.st_dev, hak_count_bcstr(st.st_dev));
		hak_sha256_update(&ctx, &st.st_ino, HAK_SIZEOF(st.st_ino));
		hak_sha256_final(&ctx, arg->unique_id);
		arg->unique_id_len = HAK_SHA256_DIGEST_LEN;
		return;
	}

#elif defined(__OS2__) || defined(__DOS__)
	/* These file systems offer no usable inode, so the path itself has to be
	 * the identity. It is upper-cased and its separators normalised first,
	 * because the file systems are case insensitive and accept either slash.
	 *
	 * [NOTE] this cannot tell that two different paths name the same file, so
	 * such a file is included more than once. That is the safe direction to
	 * be wrong in - it never reports two DIFFERENT files as the same, which
	 * would silently drop one of them. */
	hak_sha256_ctx_t ctx;
	const fn_char_t* p;

	hak_sha256_init(&ctx);
	for (p = path; *p != '\0'; p++)
	{
		fn_char_t c;
	#if defined(__VMS)
		/* only the bracket forms may be folded together. '<' and '>' are
		 * interchangeable with '[' and ']', but ':' is interchangeable with
		 * neither - "dnfs1:x.hak" and "[dnfs1]x.hak" are different files, so
		 * mapping them onto one character would give two files one id and let
		 * include-once silently drop one of them. */
		c = (*p == '<')? '[': ((*p == '>')? ']': ((*p >= 'a' && *p <= 'z')? (*p - 'a' + 'A'): *p));
	#else
		c = HAK_IS_PATH_SEP(*p)? HAK_DFL_PATH_SEP: ((*p >= 'a' && *p <= 'z')? (*p - 'a' + 'A'): *p);
	#endif
		hak_sha256_update(&ctx, &c, HAK_SIZEOF(c));
	}
	HAK_ASSERT(hak, HAK_SIZEOF(arg->unique_id) >= HAK_SHA256_DIGEST_LEN);
	hak_sha256_final(&ctx, arg->unique_id);
	arg->unique_id_len = HAK_SHA256_DIGEST_LEN;
	return;

#else
	struct stat st;
	int x;
	struct
	{
		hak_foff_t ino; /* note hak_foff_t is usually signed while ino_t or dev_t are unsigned */
		hak_foff_t dev; /* it should not cause practical problems as we care about equality */
	} tmp;
	bb_t* bb;

	bb = (bb_t*)arg->handle;
	if (bb->fp)
	{
		x = fileno(bb->fp);
		if (x >= 0)
		{
			x = fstat(x, &st);
			if (x >= 0) goto stat_ok;
		}
	}

	x = stat(path, &st);
	if (x >= 0)
	{
		HAK_STATIC_ASSERT(HAK_SIZEOF(tmp.ino) >= HAK_SIZEOF(st.st_ino));
		HAK_STATIC_ASSERT(HAK_SIZEOF(tmp.dev) >= HAK_SIZEOF(st.st_dev));

	stat_ok:
		/* [NOTE]
		 *   i move ino and dev to a struct because _fill_cciarg_unique_id()
		 *   uses the entire value without message digestion if it's small enough.
		 *   this is different implementation from the VMS path above where
		 *   individual fiels are hashed in. */
		HAK_MEMSET(&tmp, 0, HAK_SIZEOF(tmp));
		tmp.ino = st.st_ino;
		tmp.dev = st.st_dev;
		_fill_cciarg_unique_id(hak, arg, &tmp, HAK_SIZEOF(tmp));
		return;
	}
#endif

	/* fallback */
	hak_sha256_digest(arg->unique_id, path, FN_COUNT(path) * HAK_SIZEOF(fn_char_t));
	arg->unique_id_len = HAK_SHA256_DIGEST_LEN;
}

#if defined(__VMS)
static void merge_vms_dir_spec (fn_char_t* fn, hak_oow_t parlen)
{
	/* "dnfs1:[hak.vms]" and "[.obj]x.hak" do not concatenate - RMS cannot parse
	 * two bracketed groups in a row. the two directory parts have to be spliced
	 * into one:
	 *
	 *   "dnfs1:[hak.vms]" + "[.obj]x.hak"   -> "dnfs1:[hak.vms.obj]x.hak"
	 *   "dnfs1:[hak.vms]" + "[-]x.hak"      -> "dnfs1:[hak.vms.-]x.hak"
	 *   "dnfs1:[hak.vms]" + "[-.sib]x.hak"  -> "dnfs1:[hak.vms.-.sib]x.hak"
	 *
	 * "[a.b.-]" is how VMS spells the parent of "[a.b]", so the '-' forms need a
	 * '.' put in where the brackets are taken out. the result is never longer
	 * than the input, so this rewrites in place.
	 *
	 * nothing happens unless the two parts really do meet bracket to bracket -
	 * "dnfs1:" + "[.obj]x.hak" is already a valid spec, and a rooted "[hak.src]"
	 * name never reaches here because it counts as absolute. */
	fn_char_t* j;
	hak_oow_t drop;

	if (parlen == 0) return;
	if (fn[parlen - 1] != ']' && fn[parlen - 1] != '>') return;
	if (fn[parlen] != '[' && fn[parlen] != '<') return;

	if (fn[parlen + 1] == '.')
	{
		/* the name brings its own '.', so both brackets simply go away */
		j = &fn[parlen - 1];
		drop = 2;
	}
	else if (fn[parlen + 1] == '-')
	{
		/* no '.' in the name - the closing bracket becomes the joint */
		fn[parlen - 1] = '.';
		j = &fn[parlen];
		drop = 1;
	}
	else return;

	while ((j[0] = j[drop]) != '\0') j++;
}
#endif

/* Does this name carry no directory for a relative include to resolve against?
 *
 * The question is about the NAME, not about the file at the other end of it.
 * "/dev/stdin" is shaped like a directory plus a file, but "/dev/" is not a
 * place: $include "../inc/x.hak" from it would build "/dev/../inc/x.hak", which
 * names nothing. Such a name is treated as having no directory part at all, so
 * the include resolves against the current directory and --incdirs instead.
 *
 * [NOTE] asking the FILE what it is - stat() plus S_ISCHR/S_ISBLK - cannot
 * answer this. stat() follows /dev/stdin through to whatever standard input is
 * attached to, so it reports a regular file under a redirection and a fifo
 * under a pipe, and only a terminal comes back as a character device.
 */
static int path_has_no_dir (const hak_bch_t* path)
{
#if defined(_WIN32) || defined(__OS2__) || defined(__DOS__)
	/* the device namespace - "\\.\pipe\x", "\\.\CON". everything below it is a
	 * device rather than a directory.
	 *
	 * [NOTE] the test is for "\\.\" exactly, NOT for a leading "\\". a UNC path
	 * ("\\server\share\dir\x.hak") and an extended-length path ("\\?\C:\dir\x.hak")
	 * also begin with two separators but are real paths whose directory part is
	 * meaningful - matching "\\" would break them to fix the device case. */
	if ((path[0] == '\\' || path[0] == '/') &&
	    (path[1] == '\\' || path[1] == '/') &&
	    path[2] == '.' &&
	    (path[3] == '\\' || path[3] == '/')) return 1;
#elif !defined(__VMS)
	/* the names a program carries when its source arrived on a stream rather
	 * than from a file sitting somewhere. */
	if (hak_comp_bcstr(path, "/dev/stdin") == 0) return 1;
	if (hak_comp_bcstr_limited(path, "/dev/fd/", 8) == 0) return 1;
	if (hak_comp_bcstr_limited(path, "/proc/self/fd/", 14) == 0) return 1;
	if (hak_comp_bcstr_limited(path, "/proc/", 6) == 0)
	{
		/* "/proc/<pid>/fd/..." - what a shell writes for a process substitution
		 * when it has no /dev/fd */
		const hak_bch_t* p = path + 6;
		if (*p >= '0' && *p <= '9')
		{
			while (*p >= '0' && *p <= '9') p++;
			if (hak_comp_bcstr_limited(p, "/fd/", 4) == 0) return 1;
		}
	}
#endif
	return 0;
}

static HAK_INLINE int open_cci_stream (hak_t* hak, hak_io_cciarg_t* arg)
{
	xtn_t* xtn = GET_XTN(hak);
	bb_t* bb = HAK_NULL;

	if (arg->includer)
	{
		/* includee */
		hak_oow_t ucslen, namelen, parlen;
		const fn_char_t* fn, * fb;
		int attempt_incdirs;
		const fn_char_t* incdirs_ptr;

	#if defined(HAK_OOCH_IS_UCH) && defined(_WIN32)
		/* the name is already in the form the file system wants */
		namelen = hak_count_ucstr(arg->name);
	#elif defined(HAK_OOCH_IS_UCH)
		if (hak_convootobcstr(hak, arg->name, &ucslen, HAK_NULL, &namelen) <= -1) goto oops;
	#else
		namelen = hak_count_bcstr(arg->name);
	#endif

		fn = ((bb_t*)arg->includer->handle)->fn;

/* TODO: openvms - map a unix-style path to the native form: e.g. ".." to "[-]".
 *       a name already written the native way ("[.sub]x.hak") is handled - see
 *       merge_vms_dir_spec() - but a unix-style one is not translated. */
		/* arg->name is an ooch string, not fn_char_t - the conversion to the
		 * file-system form happens further down - so this is the ooch-dispatching
		 * macro rather than an FN_ one */
		if (HAK_IS_PATH_ABSOLUTE(arg->name))
		{
			fb = HAK_NULL;
			parlen = 0;
			attempt_incdirs = 0;
		}
		else
		{
			if (((bb_t*)arg->includer->handle)->no_dir)
			{
				/* the includer has no directory of its own - see path_has_no_dir().
				 * the name resolves as if written against the current directory. */
				fb = HAK_NULL;
				parlen = 0;
			}
			else
			{
				fb = FN_BASE_NAME(fn);
				parlen = fb - fn;
			}

			/* an explicitly relative name still bypasses --incdirs whether or not the
			 * includer had a directory, so this is shared by both cases above. */
		#if defined(__VMS)
			/* "[.sub]x.hak" and "[-]x.hak" are what "./x.hak" and "../x.hak" are
			 * elsewhere - explicitly relative to the includer, so the include
			 * directories must not be consulted. '<' is an accepted spelling of '['. */
			attempt_incdirs = !((arg->name[0] == '[' || arg->name[0] == '<') &&
			                    (arg->name[1] == '.' || arg->name[1] == '-'));
		#elif defined(HAK_HAVE_ALT_PATH_SEP)
			attempt_incdirs = !((arg->name[0] == '.' && (arg->name[1] == HAK_DFL_PATH_SEP || arg->name[1] == HAK_ALT_PATH_SEP)) ||
			                    (arg->name[0] == '.' && arg->name[1] == '.' && (arg->name[2] == HAK_DFL_PATH_SEP || arg->name[2] == HAK_ALT_PATH_SEP)));
		#else
			attempt_incdirs = !((arg->name[0] == '.' && arg->name[1] == HAK_DFL_PATH_SEP) ||
			                    (arg->name[0] == '.' && arg->name[1] == '.' && arg->name[2] == HAK_DFL_PATH_SEP));
		#endif
		}

		bb = (bb_t*)hak_callocmem(hak, HAK_SIZEOF(*bb) + (HAK_SIZEOF(fn_char_t) * (parlen + namelen + 1)));
		if (HAK_UNLIKELY(!bb)) goto oops;

		bb->fn = (fn_char_t*)(bb + 1);
		FN_COPY_CHARS(bb->fn, fn, parlen);
	#if defined(HAK_OOCH_IS_UCH) && defined(_WIN32)
		FN_COPY_NAME(&bb->fn[parlen], namelen + 1, arg->name);
	#elif defined(HAK_OOCH_IS_UCH)
		hak_convootobcstr(hak, arg->name, &ucslen, &bb->fn[parlen], &namelen);
	#else
		FN_COPY_NAME(&bb->fn[parlen], namelen + 1, arg->name);
	#endif
	#if defined(__VMS)
		/* only the first attempt can need this. the incdirs retry below is reached
		 * only when attempt_incdirs is set, which a "[.sub]" or "[-]" name clears. */
		merge_vms_dir_spec(bb->fn, parlen);
	#endif

		incdirs_ptr = FN_INCDIRS(hak);
retry:
		bb->fp = FN_FOPEN(bb->fn);
		if (!bb->fp)
		{
			if ((errno == ENOENT || errno == ENOTDIR) && attempt_incdirs && incdirs_ptr && incdirs_ptr[0] != '\0')
			{
				hak_oow_t incdir_len;
				const fn_char_t* sep;

				hak_freemem(hak, bb); bb = HAK_NULL;

				/* incdirs is kept in the same form as the name, so the
				 * directory part needs no conversion here - only the include
				 * name does, and only where the two forms differ. */
				sep = FN_FIND_CHAR_IN_STR(incdirs_ptr, INCDIR_SEP);
				incdir_len = sep? (hak_oow_t)(sep - incdirs_ptr): FN_COUNT(incdirs_ptr);

				bb = (bb_t*)hak_callocmem(hak, HAK_SIZEOF(*bb) + (HAK_SIZEOF(fn_char_t) * (incdir_len + namelen + 2)));
				if (HAK_UNLIKELY(!bb)) goto oops;

				bb->fn = (fn_char_t*)(bb + 1);

				FN_COPY_CHARS(bb->fn, incdirs_ptr, incdir_len);

				if (incdir_len > 0)
				{
				#if defined(__VMS)
					/* do nothing */
					/* a VMS directory spec already ends with ']' or ':', so the
					 * name follows it directly - "dnfs1:[hak.src]" + "kernel.hak"
					 * is the complete file spec. inserting a separator would make
					 * it "dnfs1:[hak.src]/kernel.hak", which RMS cannot parse. */
				#elif defined(HAK_HAVE_ALT_PATH_SEP)
					if (FN_FIND_CHAR(bb->fn, incdir_len, HAK_ALT_PATH_SEP) &&
					    !FN_FIND_CHAR(bb->fn, incdir_len, HAK_DFL_PATH_SEP))
					{
						if (bb->fn[incdir_len - 1] != HAK_ALT_PATH_SEP)
							bb->fn[incdir_len++] = HAK_ALT_PATH_SEP;
					}
					else
					{
						if (bb->fn[incdir_len - 1] != HAK_DFL_PATH_SEP)
							bb->fn[incdir_len++] = HAK_DFL_PATH_SEP;
					}
				#else
					if (bb->fn[incdir_len - 1] != HAK_DFL_PATH_SEP)
						bb->fn[incdir_len++] = HAK_DFL_PATH_SEP;
				#endif
				}

			#if defined(HAK_OOCH_IS_UCH) && defined(_WIN32)
				FN_COPY_NAME(&bb->fn[incdir_len], namelen + 1, arg->name);
			#elif defined(HAK_OOCH_IS_UCH)
				hak_convootobcstr(hak, arg->name, &ucslen, &bb->fn[incdir_len], &namelen);
			#else
				FN_COPY_NAME(&bb->fn[incdir_len], namelen + 1, arg->name);
			#endif

				incdirs_ptr = sep? sep + 1: HAK_NULL;

/*printf("RETRYING bb->fn [%s]\n", bb->fn);*/
				goto retry;
			}

			hak_seterrbfmt(hak, HAK_EIOERR, "unable to open " FN_FMT, bb->fn);
			goto oops;
		}
	}
	else
	{
		/* main stream  */

		/* [NOTE]
		 *   in the current implementation, the main stream is rarely used read
		 *   because the input the the reader/compiler is fed via hak_feed() and its relatives.
		 *   this part doesn't really open the specified file.
		 */

		/* TODO: make if hak_feed() is going to be used or not.
		 *       if it's not used, it can open it as usual as xtn->cci_path point to the file name anyways */
		hak_oow_t pathlen;

		/* xtn->cci_path is a byte string however fn_char_t is defined, so it
		 * is converted where the two forms differ. */
		pathlen = xtn->cci_path? hak_count_bcstr(xtn->cci_path): 0;

		bb = (bb_t*)hak_callocmem(hak, HAK_SIZEOF(*bb) + (HAK_SIZEOF(fn_char_t) * (pathlen + 1)));
		if (!bb) goto oops;

		bb->fn = (fn_char_t*)(bb + 1);

		/* decided once, here, from the name the program was given - every include
		 * below reads the answer off the stream instead of working it out again.
		 * an included file always has a real path of its own, so the bb_t made for
		 * one keeps the zero that hak_callocmem() left. */
		bb->no_dir = (pathlen <= 0 || !xtn->cci_path || path_has_no_dir(xtn->cci_path));

		if (pathlen > 0 && xtn->cci_path)
		{
		#if defined(HAK_OOCH_IS_UCH) && defined(_WIN32)
			hak_oow_t bl, ul;
			bl = pathlen;
			ul = pathlen + 1;
			if (hak_conv_bcstr_to_ucstr_with_cmgr(xtn->cci_path, &bl, bb->fn, &ul, hak_getcmgr(hak), 1) <= -1) goto oops;
		#else
			FN_COPY_NAME(bb->fn, pathlen + 1, xtn->cci_path);
		#endif
			/*bb->fp = FN_FOPEN(bb->fn);*/
		}
		else
		{
			bb->fn[0] = '\0';
			/*bb->fp = stdin;*/
		}

	/* HACK */
		HAK_ASSERT(hak, arg->name == HAK_NULL);
	#if defined(HAK_OOCH_IS_UCH) && defined(_WIN32)
		/* fn_char_t is already the ooch type here */
		arg->name = hak_dupoocstr(hak, bb->fn, HAK_NULL);
	#else
		arg->name = hak_dupbtooocstr(hak, bb->fn, HAK_NULL);
	#endif
		/* ignore duplication failure */
/* TODO: change the type of arg->name from const hak_ooch_t* to hak_ooch_t*.
 *       change its specification from [IN] only to [INOUT] in hak_io_cciarg_t. */
	/* END HACK */
	}

	arg->handle = bb;
	fill_cciarg_unique_id(hak, arg, bb->fn);
	return 0;

oops:
	if (bb)
	{
		if (bb->fp && bb->fp != stdin) fclose(bb->fp);
		hak_freemem(hak, bb);
	}
	return -1;
}

static HAK_INLINE int close_cci_stream (hak_t* hak, hak_io_cciarg_t* arg)
{
	/*xtn_t* xtn = GET_XTN(hak);*/
	bb_t* bb;

	bb = (bb_t*)arg->handle;
	HAK_ASSERT(hak, bb != HAK_NULL /*&& bb->fp != HAK_NULL*/);

/* HACK */
	if (!arg->includer && arg->name)
	{
		/* main stream closing */
		hak_freemem(hak, (hak_ooch_t*)arg->name);
		arg->name = HAK_NULL;
	}
/* END HACK */

	if (bb->fp /*&& bb->fp != stdin*/) fclose(bb->fp);
	hak_freemem(hak, bb);

	arg->handle = HAK_NULL;
	return 0;
}

static HAK_INLINE int read_cci_stream (hak_t* hak, hak_io_cciarg_t* arg)
{
	/*xtn_t* xtn = GET_XTN(hak);*/
	bb_t* bb;
	hak_oow_t bcslen, ucslen, remlen;
	int x;

	bb = (bb_t*)arg->handle;
	HAK_ASSERT(hak, bb != HAK_NULL);

	if (!bb->fp)
	{
		HAK_ASSERT(hak, arg->includer == HAK_NULL);
		/* the main stream is opened with no associated file in open_cci_stream(). return no data */
		arg->xlen = 0;
		return 0;
	}

	do
	{
		x = fgetc(bb->fp);
		if (x == EOF)
		{
			if (ferror((FILE*)bb->fp))
			{
				hak_seterrbfmt(hak, HAK_EIOERR, "I/O error - %hs", strerror(errno));
				return -1;
			}
			break;
		}

		bb->buf[bb->len++] = x;
	}
	while (bb->len < HAK_COUNTOF(bb->buf) && x != '\r' && x != '\n');

#if defined(HAK_OOCH_IS_UCH)
	bcslen = bb->len;
	ucslen = HAK_COUNTOF(arg->buf.c);
	x = hak_convbtooochars(hak, bb->buf, &bcslen, arg->buf.c, &ucslen);
	if (x <= -1 && ucslen <= 0) return -1;
	/* if ucslen is greater than 0, i assume that some characters have been
	 * converted properly. as the loop above reads an entire line if not too
	 * large, the incomplete sequence error (x == -3) must happen after
	 * successful conversion of at least 1 ooch character. so no explicit
	 * check for the incomplete sequence error is required */
#else
	bcslen = (bb->len < HAK_COUNTOF(arg->buf.c))? bb->len: HAK_COUNTOF(arg->buf.c);
	ucslen = bcslen;
	hak_copy_bchars(arg->buf.c, bb->buf, bcslen);
#endif

	remlen = bb->len - bcslen;
	if (remlen > 0) HAK_MEMMOVE(bb->buf, &bb->buf[bcslen], remlen);
	bb->len = remlen;

	arg->xlen = ucslen;
	return 0;
}

/* source code input handler */
static int cci_handler (hak_t* hak, hak_io_cmd_t cmd, void* arg)
{
	switch (cmd)
	{
		case HAK_IO_OPEN:
			return open_cci_stream(hak, (hak_io_cciarg_t*)arg);

		case HAK_IO_CLOSE:
			return close_cci_stream(hak, (hak_io_cciarg_t*)arg);

		case HAK_IO_READ:
			return read_cci_stream(hak, (hak_io_cciarg_t*)arg);

		case HAK_IO_FLUSH:
			/* no effect on an input stream */
			return 0;

		case HAK_IO_READ_BYTES: /* byte input prohibited */
		case HAK_IO_WRITE: /*  character output prohibited */
		case HAK_IO_WRITE_BYTES: /* byte output prohibited */
		default:
			hak_seterrnum(hak, HAK_EINTERN);
			return -1;
	}
}

/* --------------------------------------------------------------------- */
static HAK_INLINE int open_udi_stream (hak_t* hak, hak_io_udiarg_t* arg)
{
	xtn_t* xtn = GET_XTN(hak);
	bb_t* bb = HAK_NULL;

	hak_oow_t pathlen;

	/* udi_path is a byte string however fn_char_t is defined, so it is
	 * converted where the two forms differ - same as the main cci stream. */
	pathlen = xtn->udi_path? hak_count_bcstr(xtn->udi_path): 0;

	bb = (bb_t*)hak_callocmem(hak, HAK_SIZEOF(*bb) + (HAK_SIZEOF(fn_char_t) * (pathlen + 1)));
	if (!bb) goto oops;

	bb->fn = (fn_char_t*)(bb + 1);
	if (pathlen > 0 && xtn->udi_path)
	{
	#if defined(HAK_OOCH_IS_UCH) && defined(_WIN32)
		hak_oow_t bl, ul;
		bl = pathlen;
		ul = pathlen + 1;
		if (hak_conv_bcstr_to_ucstr_with_cmgr(xtn->udi_path, &bl, bb->fn, &ul, hak_getcmgr(hak), 1) <= -1) goto oops;
	#else
		FN_COPY_NAME(bb->fn, pathlen + 1, xtn->udi_path);
	#endif
		bb->fp = FN_FOPEN(bb->fn);
	}
	else
	{
		bb->fn[0] = '\0';
		bb->fp = stdin;
	}

	if (!bb->fp)
	{
		hak_seterrbfmtwithsyserr(hak, 0, errno, "unable to open udi stream '%hs'", xtn->udi_path);
		goto oops;
	}

	arg->byte_oriented = 1;
	arg->handle = bb;
	return 0;

oops:
	if (bb)
	{
		if (bb->fp && bb->fp != stdin) fclose(bb->fp);
		hak_freemem(hak, bb);
	}
	return -1;
}

static HAK_INLINE int close_udi_stream (hak_t* hak, hak_io_udiarg_t* arg)
{
	/*xtn_t* xtn = GET_XTN(hak);*/
	bb_t* bb;

	bb = (bb_t*)arg->handle;
	HAK_ASSERT(hak, bb != HAK_NULL && bb->fp != HAK_NULL);

	if (bb->fp != stdin) fclose(bb->fp);
	hak_freemem(hak, bb);

	arg->handle = HAK_NULL;
	return 0;
}

static HAK_INLINE int read_udi_stream (hak_t* hak, hak_io_udiarg_t* arg)
{
	/*xtn_t* xtn = GET_XTN(hak);*/
	bb_t* bb;
	hak_oow_t bcslen, ucslen, remlen;
	int x;
#if defined(HAK_OOCH_IS_UCH)
	int fetched = 0;
#endif

	bb = (bb_t*)arg->handle;
	HAK_ASSERT(hak, bb != HAK_NULL && bb->fp != HAK_NULL);

	if (bb->len > 0)
	{
#if defined(HAK_OOCH_IS_UCH)
	real_fetch:
		fetched = 1;
#endif
		do
		{
			x = fgetc(bb->fp);
			if (x == EOF)
			{
				if (ferror((FILE*)bb->fp))
				{
					hak_seterrbfmtwithsyserr(hak, 0, errno, "unable to read udi stream");
					return -1;
				}
				break;
			}

			bb->buf[bb->len++] = x;
		}
		while (bb->len < HAK_COUNTOF(bb->buf) && x != '\r' && x != '\n');
	}

#if defined(HAK_OOCH_IS_UCH)
	bcslen = bb->len;
	ucslen = HAK_COUNTOF(arg->buf.c);
	x = hak_convbtooochars(hak, bb->buf, &bcslen, arg->buf.c, &ucslen);
	if (x <= -1 && ucslen <= 0)
	{
		if (x == -3 && !fetched) goto real_fetch;
		return -1;
	}
	/* if ucslen is greater than 0, i assume that some characters have been
	 * converted properly. as the loop above reads an entire line if not too
	 * large, the incomplete sequence error (x == -3) must happen after
	 * successful conversion of at least 1 ooch character. so no explicit
	 * check for the incomplete sequence error is required */
#else
	bcslen = (bb->len < HAK_COUNTOF(arg->buf.c))? bb->len: HAK_COUNTOF(arg->buf.c);
	ucslen = bcslen;
	hak_copy_bchars(arg->buf.c, bb->buf, bcslen);
#endif

	remlen = bb->len - bcslen;
	if (remlen > 0) HAK_MEMMOVE(bb->buf, &bb->buf[bcslen], remlen);
	bb->len = remlen;

	arg->xlen = ucslen;
	return 0;
}

static HAK_INLINE int read_udi_stream_bytes (hak_t* hak, hak_io_udiarg_t* arg)
{
	/*xtn_t* xtn = GET_XTN(hak);*/
	bb_t* bb;
	hak_oow_t bcslen, ucslen, remlen;
	int x;

	bb = (bb_t*)arg->handle;
	HAK_ASSERT(hak, bb != HAK_NULL && bb->fp != HAK_NULL);

	if (bb->len <= 0)
	{
		do
		{
			x = fgetc(bb->fp);
			if (x == EOF)
			{
				if (ferror((FILE*)bb->fp))
					{
					hak_seterrbfmtwithsyserr(hak, 0, errno, "unable to read udi stream");
					return -1;
				}
				break;
			}

			bb->buf[bb->len++] = x;
		}
		while (bb->len < HAK_COUNTOF(bb->buf) && x != '\r' && x != '\n');
	}

	bcslen = (bb->len < HAK_COUNTOF(arg->buf.b))? bb->len: HAK_COUNTOF(arg->buf.b);
	ucslen = bcslen;
	hak_copy_bchars((hak_bch_t*)arg->buf.b, bb->buf, bcslen);

	remlen = bb->len - bcslen;
	if (remlen > 0) HAK_MEMMOVE(bb->buf, &bb->buf[bcslen], remlen);
	bb->len = remlen;

	arg->xlen = ucslen;
	return 0;
}

static int udi_handler (hak_t* hak, hak_io_cmd_t cmd, void* arg)
{
	switch (cmd)
	{
		case HAK_IO_OPEN:
			return open_udi_stream(hak, (hak_io_udiarg_t*)arg);

		case HAK_IO_CLOSE:
			return close_udi_stream(hak, (hak_io_udiarg_t*)arg);

		case HAK_IO_READ:
			return read_udi_stream(hak, (hak_io_udiarg_t*)arg);

		case HAK_IO_READ_BYTES:
			return read_udi_stream_bytes(hak, (hak_io_udiarg_t*)arg);

		case HAK_IO_FLUSH:
			/* no effect on an input stream */
			return 0;

		default:
			hak_seterrnum(hak, HAK_EINTERN);
			return -1;
	}
}

/* --------------------------------------------------------------------- */

static HAK_INLINE int open_udo_stream (hak_t* hak, hak_io_udoarg_t* arg)
{
	xtn_t* xtn = GET_XTN(hak);
	FILE* fp;
#if defined(__DOS__) || defined(_WIN32) || defined(__OS2__)
#define FOPEN_W_FLAGS "wb"
#else
#define FOPEN_W_FLAGS "w"
#endif

	fp = (xtn->udo_path && xtn->udo_path[0] != '\0'? fopen(xtn->udo_path, FOPEN_W_FLAGS): stdout);
	if (!fp)
	{
		if (xtn->udo_path)
			hak_seterrbfmtwithsyserr(hak, 0, errno, "unable to open udo stream '%hs'", xtn->udo_path);
		else
			hak_seterrbfmtwithsyserr(hak, 0, errno, "unable to open udo stream");
		return -1;
	}

#if defined(__VMS)
	xtn->udo_rec.len = 0; /* see write_udo_stream() */
#endif

	arg->handle = fp;
	return 0;
}

static HAK_INLINE int close_udo_stream (hak_t* hak, hak_io_udoarg_t* arg)
{
	/*xtn_t* xtn = GET_XTN(hak);*/
	FILE* fp;

	fp = (FILE*)arg->handle;
	HAK_ASSERT(hak, fp != HAK_NULL);
#if defined(__VMS)
	flush_udo_rec(hak, fp); /* do not lose a line that has no trailing newline */
#endif
	if (fp != stdout) fclose(fp);
	arg->handle = HAK_NULL;
	return 0;
}

#if defined(__VMS)
/* push whatever has been gathered so far out as one record.
 *
 * [IMPORTANT] the argument order is not the usual fwrite(ptr, 1, len, fp).
 * this c rtl turns each ITEM into its own record on a record oriented stream,
 * so writing len items of one byte produces len separate lines, while writing
 * one item of len bytes produces the single line that is wanted. */
static int flush_udo_rec (hak_t* hak, FILE* fp)
{
	xtn_t* xtn = GET_XTN(hak);

	if (xtn->udo_rec.len <= 0) return 0;

	if (fwrite(xtn->udo_rec.buf, xtn->udo_rec.len, 1, fp) < 1)
	{
		xtn->udo_rec.len = 0; /* drop it rather than write it twice */
		hak_seterrbfmtwithsyserr(hak, 0, errno, "unable to write udo stream");
		return -1;
	}

	xtn->udo_rec.len = 0;
	return 0;
}

/* gather bytes until a newline or until the buffer is full, then emit. the
 * newline itself goes out with the record it terminates, because the c rtl
 * supplies the record separator. */
static int put_udo_rec (hak_t* hak, FILE* fp, const hak_bch_t* ptr, hak_oow_t len)
{
	xtn_t* xtn = GET_XTN(hak);
	hak_oow_t i;

	for (i = 0; i < len; i++)
	{
		xtn->udo_rec.buf[xtn->udo_rec.len++] = ptr[i];
		if (ptr[i] == '\n' || xtn->udo_rec.len >= HAK_COUNTOF(xtn->udo_rec.buf))
		{
			/* a line longer than the buffer simply spans several records */
			if (flush_udo_rec(hak, fp) <= -1) return -1;
		}
	}

	return 0;
}
#endif

static HAK_INLINE int write_udo_stream (hak_t* hak, hak_io_udoarg_t* arg)
{
	/*xtn_t* xtn = GET_XTN(hak);*/
	const hak_ooch_t* ptr;
	hak_bch_t bcsbuf[1024];
	hak_oow_t bcslen, ucslen, donelen;
	int x;

	ptr = (const hak_ooch_t*)arg->ptr;
	donelen = 0;

	do
	{
	#if defined(HAK_OOCH_IS_UCH)
		bcslen = HAK_COUNTOF(bcsbuf);
		ucslen = arg->len - donelen;
		x = hak_convootobchars(hak, &ptr[donelen], &ucslen, bcsbuf, &bcslen);
		if (x <= -1 && ucslen <= 0) return -1;
	#else
		bcslen = HAK_COUNTOF(bcsbuf);
		ucslen = arg->len - donelen;
		if (ucslen > bcslen) ucslen = bcslen;
		else if (ucslen < bcslen) bcslen = ucslen;
		hak_copy_bchars(bcsbuf, &ptr[donelen], bcslen);
	#endif

#if defined(__VMS)
		if (put_udo_rec(hak, (FILE*)arg->handle, bcsbuf, bcslen) <= -1) return -1;
#else
		if (fwrite(bcsbuf, HAK_SIZEOF(bcsbuf[0]), bcslen, (FILE*)arg->handle) < bcslen)
		{
			hak_seterrbfmtwithsyserr(hak, 0, errno, "unable to write udo stream");
			return -1;
		}
#endif

		donelen += ucslen;
	}
	while (donelen < arg->len);

	arg->xlen = arg->len;
	return 0;
}

static HAK_INLINE int write_udo_stream_bytes (hak_t* hak, hak_io_udoarg_t* arg)
{
	/*xtn_t* xtn = GET_XTN(hak);*/
	const hak_uint8_t* ptr;

	ptr = (const hak_uint8_t*)arg->ptr; /* take the buffer as a byte series */

#if defined(__VMS)
	if (put_udo_rec(hak, (FILE*)arg->handle, (const hak_bch_t*)ptr, arg->len) <= -1) return -1;
#else
	if (fwrite(ptr, HAK_SIZEOF(*ptr), arg->len, (FILE*)arg->handle) < arg->len)
	{
		hak_seterrbfmtwithsyserr(hak, 0, errno, "unable to write udo stream");
		return -1;
	}
#endif

	arg->xlen = arg->len;
	return 0;
}

static HAK_INLINE int flush_udo_stream (hak_t* hak, hak_io_udoarg_t* arg)
{
	FILE* fp;

	fp = (FILE*)arg->handle;
	HAK_ASSERT(hak, fp != HAK_NULL);

#if defined(__VMS)
	if (flush_udo_rec(hak, fp) <= -1) return -1;
#endif

	fflush(fp);
	return 0;
}

static int udo_handler (hak_t* hak, hak_io_cmd_t cmd, void* arg)
{
	switch (cmd)
	{
		case HAK_IO_OPEN:
			return open_udo_stream(hak, (hak_io_udoarg_t*)arg);

		case HAK_IO_CLOSE:
			return close_udo_stream(hak, (hak_io_udoarg_t*)arg);

		case HAK_IO_WRITE:
			return write_udo_stream(hak, (hak_io_udoarg_t*)arg);

		case HAK_IO_WRITE_BYTES:
			return write_udo_stream_bytes(hak, (hak_io_udoarg_t*)arg);

		case HAK_IO_FLUSH:
			return flush_udo_stream(hak, (hak_io_udoarg_t*)arg);

		default:
			hak_seterrnum(hak, HAK_EINTERN);
			return -1;
	}
}

/* --------------------------------------------------------------------- */

int hak_attachcciostdwithbcstr (hak_t* hak, const hak_bch_t* cci_file)
{
	xtn_t* xtn = GET_XTN(hak);
	int n;

	HAK_ASSERT(hak, xtn->cci_path == HAK_NULL);

	xtn->cci_path = cci_file;

	n = hak_attachccio(hak, cci_handler);

	xtn->cci_path = HAK_NULL;

	return n;
}

int hak_attachcciostdwithucstr (hak_t* hak, const hak_uch_t* cci_file)
{
	xtn_t* xtn = GET_XTN(hak);
	int n;

	HAK_ASSERT(hak, xtn->cci_path == HAK_NULL);

	xtn->cci_path = hak_duputobcstr(hak, cci_file, HAK_NULL);
	if (HAK_UNLIKELY(!xtn->cci_path)) return -1;

	n = hak_attachccio(hak, cci_handler);

	hak_freemem(hak, (void*)xtn->cci_path);
	xtn->cci_path = HAK_NULL;

	return n;
}

/* --------------------------------------------------------------------- */

int hak_attachudiostdwithbcstr (hak_t* hak, const hak_bch_t* udi_file, const hak_bch_t* udo_file)
{
	xtn_t* xtn = GET_XTN(hak);
	int n;

	HAK_ASSERT(hak, xtn->udi_path == HAK_NULL);
	HAK_ASSERT(hak, xtn->udo_path == HAK_NULL);

	xtn->udi_path = udi_file;
	xtn->udo_path = udo_file;

	n = hak_attachudio(hak, udi_handler, udo_handler);

	xtn->udi_path = HAK_NULL;
	xtn->udo_path = HAK_NULL;

	return n;
}

int hak_attachudiostdwithucstr (hak_t* hak, const hak_uch_t* udi_file, const hak_uch_t* udo_file)
{
	xtn_t* xtn = GET_XTN(hak);
	int n;

	HAK_ASSERT(hak, xtn->udi_path == HAK_NULL);
	HAK_ASSERT(hak, xtn->udo_path == HAK_NULL);

	xtn->udi_path = hak_duputobcstr(hak, udi_file, HAK_NULL);
	if (HAK_UNLIKELY(!xtn->udi_path))
	{
		hak_freemem(hak, (void*)xtn->cci_path);
		return -1;
	}

	xtn->udo_path = hak_duputobcstr(hak, udo_file, HAK_NULL);
	if (HAK_UNLIKELY(!xtn->udo_path))
	{
		hak_freemem(hak, (void*)xtn->udi_path);
		xtn->udi_path = HAK_NULL;
		return -1;
	}

	n = hak_attachudio(hak, udi_handler, udo_handler);

	hak_freemem(hak, (void*)xtn->udi_path);
	hak_freemem(hak, (void*)xtn->udo_path);

	xtn->udi_path = HAK_NULL;
	xtn->udo_path = HAK_NULL;

	return n;
}




/* ========================================================================= */

#if defined(HAK_ATOMIC_LOAD) && defined(HAK_ATOMIC_ADD_FETCH) && \
    defined(HAK_ATOMIC_SUB_FETCH) && defined(HAK_ATOMIC_CAS_BOOL)
#	define USE_TICKER_ATOMICS
#endif

static hak_uint32_t ticker_started = 0;

int hak_start_ticker (void)
{
#if defined(USE_TICKER_ATOMICS)
	hak_uint32_t x;
	/* ACQ_REL rather than RELAXED - this counter gates the one-time
	 * start_ticker() call, so it must carry ordering and not merely be
	 * indivisible. The __sync_* fallbacks ignore the memory order argument
	 * and are already sequentially consistent. */
	x = HAK_ATOMIC_ADD_FETCH(&ticker_started, 1, HAK_ATOMIC_ACQ_REL);
	if (x == 1)
#else
	if (++ticker_started == 1)
#endif
	{
		int n;
		n = start_ticker();
		if (n <= -1)
		{
			/* roll the claim back, so a retry can take it again and an
			 * unbalanced hak_stop_ticker() cannot tear down a ticker that was
			 * never installed. */
		#if defined(USE_TICKER_ATOMICS)
			HAK_ATOMIC_SUB_FETCH(&ticker_started, 1, HAK_ATOMIC_ACQ_REL);
		#else
			ticker_started--;
		#endif

			return -1;
		}

		return 1;
	}

	/* [NOTE] potentially this answer of 0 could be misleading if hak_start_ticker()
	 *        is called in parallel without a guard/mutex and start_ticker() fails mid-loop. */
	return 0; /* ok. already started */
}

void hak_stop_ticker (void)
{
#if defined(USE_TICKER_ATOMICS)
	hak_uint32_t old;

	/* decrement only if non-zero - ticker_started is unsigned, so an
	 * unbalanced stop would otherwise wrap it round to its maximum. no single
	 * atomic operation expresses "decrement if greater than zero". */
	old = HAK_ATOMIC_LOAD(&ticker_started, HAK_ATOMIC_ACQUIRE);
	while (old > 0)
	{
		if (HAK_ATOMIC_CAS_BOOL(&ticker_started, &old, old - 1, HAK_ATOMIC_ACQ_REL, HAK_ATOMIC_ACQUIRE)) break;
	#if !defined(HAK_ATOMIC_CAS_BOOL_YIELD_OLDVAL)
		/* __sync_bool_compare_and_swap() does not write the observed value
		 * back into old on failure, so reload it before retrying. */
		old = HAK_ATOMIC_LOAD(&ticker_started, HAK_ATOMIC_ACQUIRE);
	#endif
	}

	if (old == 1) stop_ticker();
#else
	if (ticker_started > 0 && --ticker_started == 0) stop_ticker();
#endif
}

/* ========================================================================== */

#if defined(_WIN32)
static BOOL WINAPI handle_term (DWORD ctrl_type)
{
	if (ctrl_type == CTRL_C_EVENT || ctrl_type == CTRL_CLOSE_EVENT)
	{
		post_sig_to_all_haks(SIGINT);
		return TRUE;
	}

	return FALSE;
}

void hak_catch_termreq (void)
{
	SetConsoleCtrlHandler(handle_term, TRUE);
}

void hak_uncatch_termreq (void)
{
	SetConsoleCtrlHandler(handle_term, FALSE);
}

#elif defined(__OS2__)

static EXCEPTIONREGISTRATIONRECORD os2_excrr = { 0 };

static ULONG APIENTRY handle_term (
	PEXCEPTIONREPORTRECORD p1,
	PEXCEPTIONREGISTRATIONRECORD p2,
	PCONTEXTRECORD p3,
	PVOID pv)
{
	if (p1->ExceptionNum == XCPT_SIGNAL)
	{
		if (p1->ExceptionInfo[0] == XCPT_SIGNAL_INTR ||
		    p1->ExceptionInfo[0] == XCPT_SIGNAL_KILLPROC ||
		    p1->ExceptionInfo[0] == XCPT_SIGNAL_BREAK)
		{
			post_sig_to_all_haks(SIGINT);
			return (DosAcknowledgeSignalException(p1->ExceptionInfo[0]) != NO_ERROR)? 1: XCPT_CONTINUE_EXECUTION;
		}
	}

	return XCPT_CONTINUE_SEARCH; /* exception not resolved */
}

void hak_catch_termreq (void)
{
	os2_excrr.ExceptionHandler = (ERR)handle_term;
	DosSetExceptionHandler(&os2_excrr); /* TODO: check if NO_ERROR is returned */
}

void hak_uncatch_termreq (void)
{
	DosUnsetExceptionHandler(&os2_excrr);
}

#elif defined(__DOS__)

/*#define IRQ_TERM 0x23*/
/*#define IRQ_TERM 0x1B*/
#define IRQ_TERM 0x9

#if defined(_INTELC32_)
static void (*dos_prev_int23_handler) (void);
#pragma interrupt(dos_int23_handler)
static void dos_int23_handler (void)
#else
static void (__interrupt *dos_prev_int23_handler) (void);
static void __interrupt dos_int23_handler (void)
#endif
{
	/* dos int23 - ctrl-c handler */

#if (IRQ_TERM == 0x23) && defined(_INTELC32_)
	/* note this code for _INTELC32_ doesn't seem to work properly
	 * unless the program is waiting on getch() or something similar */
	/* prevent the DOS interrupt handler from being called */
	_XSTACK* stk = (_XSTACK*)_get_stk_frame();
	stk->opts |= _STK_NOINT;
	post_sig_to_all_haks(SIGINT);
	/* if i call the previous handler, it's likely to kill the application.
	 * so i don't chain-call the previous handler. but another call could
	 * have changed the handler already to something else. then it would be
	 * better to chain-call it. TODO: find a way to chain-call it safely */
	/*_chain_intr (dos_prev_int23_handler);*/
#else


	#if 0
	static int extended = 0;
	static int keyboard[255] = { 0, };
	hak_uint8_t sc, status;
	/* TODO: determine if the key pressed is ctrl-C or ctrl-break ... */

	sc = inp(0x60);
	/*status = inp(0x61);*/
	if (sc == 0xE0)
	{
		/* extended key prefix */
		extended = 1;
	}
	else if (sc == 0xE1)
	{
		/* pause key */
	}
	else
	{
		if (sc & 0x80)
		{
			/* key release */
			sc = sc & 0x7F;
			keyboard[sc] = 0;
			/*printf ("%key released ... %x\n", sc);*/
		}
		else
		{
			keyboard[sc] = 1;
			/*printf ("%key pressed ... %x %c\n", sc, sc);*/
			post_sig_to_all_haks(SIGINT);
		}

		extended = 0;
	}

	/*_chain_intr (dos_prev_int23_handler);*/
	outp (0x20, 0x20);
	#else
	post_sig_to_all_haks(SIGINT);
	_chain_intr(dos_prev_int23_handler);
	#endif
#endif
}

void hak_catch_termreq (void)
{
	dos_prev_int23_handler = _dos_getvect(IRQ_TERM);
	_dos_setvect(IRQ_TERM, dos_int23_handler);
}

void hak_uncatch_termreq (void)
{
	_dos_setvect(IRQ_TERM, dos_prev_int23_handler);
	dos_prev_int23_handler = HAK_NULL;
}

#else

void hak_catch_termreq (void)
{
	/* SA_RESTART, as vm_catchsig() passes for a script-requested catch. the
	 * request to stop is published through hak_abort(), which the vm polls, so
	 * there is nothing to gain from interrupting a system call to deliver it. */
	set_signal_handler(SIGTERM, SH_HOW_UPSERT, post_sig_to_all_haks, SA_RESTART);
	set_signal_handler(SIGHUP, SH_HOW_UPSERT, post_sig_to_all_haks, SA_RESTART);
	set_signal_handler(SIGINT, SH_HOW_UPSERT, post_sig_to_all_haks, SA_RESTART);

	g_sig_state[SIGTERM].termreq_caught = 1;
	g_sig_state[SIGHUP].termreq_caught = 1;
	g_sig_state[SIGINT].termreq_caught = 1;
}

void hak_uncatch_termreq (void)
{
	g_sig_state[SIGTERM].termreq_caught = 0;
	g_sig_state[SIGHUP].termreq_caught = 0;
	g_sig_state[SIGINT].termreq_caught = 0;

	if (!g_sig_state[SIGTERM].script_caught) unset_signal_handler(SIGTERM);
	if (!g_sig_state[SIGHUP].script_caught) unset_signal_handler(SIGHUP);
	if (!g_sig_state[SIGINT].script_caught) unset_signal_handler(SIGINT);
	/*unset_signal_handler(SIGPIPE);*/
}

#endif
