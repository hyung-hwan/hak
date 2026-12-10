package main

import (
	"flag"
	"fmt"
	"hak"
	"io"
	"os"
	"os/signal"
	"runtime"
	"strings"
	"sync/atomic"
	"syscall"
	"time"
)

/*
		var src []uint16 = utf16.Encode(([]rune)(
			`(printf ">>>>>>>>> [%d]\n" (+ 30 455))

(printf ">>>>>>>>> [%d]\n" (+ 11 455))
#include "a.hak"
(printf ">>>>>>>>> [%d]\n" (+ 20 455))
`))
*/

/* 0 means no pre-allocated heap, as in bin/hak.c */
const DEFAULT_HEAPSIZE uint = 0

/* to be set in build time */
var PACKAGE_NAME = "hakgo"
var PACKAGE_VERSION = "0.0.0"

var BINDIR = "."
var SBINDIR = "."
var LIBDIR = "."
var SYSCONFDIR = "."

type Param struct {
	log_target     string
	log_mask       hak.BitMask
	input_file     string
	input_is_stdin bool
	heapsize       uint
	modlibdirs     string
	incdirs        string
	verbose        bool
	/* a level rather than a flag, as show_info is in bin/hak.c: 0 asks for
	 * nothing, 1 the version line alone, 2 that plus the build information. */
	show_info      int
	fs_usage       func()
}


func empty_usage() {

}

/* the filter names accepted after the comma in --log, mirroring the xtab
 * table in handle_logopt() of bin/hak.c. 'and' marks the entries that clear
 * bits instead of setting them. */
type log_filter struct {
	name string
	and  bool
	mask hak.BitMask
}

var log_filters = []log_filter{
	{"", false, 0},

	{"app", false, hak.LOG_APP},
	{"compiler", false, hak.LOG_COMPILER},
	{"vm", false, hak.LOG_VM},
	{"mnemonic", false, hak.LOG_MNEMONIC},
	{"gc", false, hak.LOG_GC},
	{"ic", false, hak.LOG_IC},
	{"primitive", false, hak.LOG_PRIMITIVE},

	/* a specific level */
	{"fatal", false, hak.LOG_FATAL},
	{"error", false, hak.LOG_ERROR},
	{"warn", false, hak.LOG_WARN},
	{"info", false, hak.LOG_INFO},
	{"debug", false, hak.LOG_DEBUG},

	/* a specific level or higher */
	{"fatal+", false, hak.LOG_FATAL},
	{"error+", false, hak.LOG_FATAL | hak.LOG_ERROR},
	{"warn+", false, hak.LOG_FATAL | hak.LOG_ERROR | hak.LOG_WARN},
	{"info+", false, hak.LOG_FATAL | hak.LOG_ERROR | hak.LOG_WARN | hak.LOG_INFO},
	{"debug+", false, hak.LOG_FATAL | hak.LOG_ERROR | hak.LOG_WARN | hak.LOG_INFO | hak.LOG_DEBUG},

	/* a specific level or lower */
	{"fatal-", false, hak.LOG_FATAL | hak.LOG_ERROR | hak.LOG_WARN | hak.LOG_INFO | hak.LOG_DEBUG},
	{"error-", false, hak.LOG_ERROR | hak.LOG_WARN | hak.LOG_INFO | hak.LOG_DEBUG},
	{"warn-", false, hak.LOG_WARN | hak.LOG_INFO | hak.LOG_DEBUG},
	{"info-", false, hak.LOG_INFO | hak.LOG_DEBUG},
	{"debug-", false, hak.LOG_DEBUG},

	/* exclude a specific level */
	{"-fatal", true, ^hak.LOG_FATAL},
	{"-error", true, ^hak.LOG_ERROR},
	{"-warn", true, ^hak.LOG_WARN},
	{"-info", true, ^hak.LOG_INFO},
	{"-debug", true, ^hak.LOG_DEBUG},
}

/* split "path,filter,filter" into a target and a log mask. with no comma the
 * whole string is the target and every level and type is enabled. */
func parse_logopt(logstr string) (string, hak.BitMask, error) {
	var comma int = strings.Index(logstr, ",")
	var mask hak.BitMask

	if comma < 0 {
		return logstr, hak.LOG_ALL_LEVELS | hak.LOG_ALL_TYPES, nil
	}

	for _, f := range strings.Split(logstr[comma+1:], ",") {
		var i int
		for i = 0; i < len(log_filters); i++ {
			if log_filters[i].name == f {
				if log_filters[i].and {
					mask &= log_filters[i].mask
				} else {
					mask |= log_filters[i].mask
				}
				break
			}
		}
		if i >= len(log_filters) {
			return "", 0, fmt.Errorf("unrecognized log filter - %s - in %s", f, logstr)
		}
	}

	/* nothing selected in a category means everything in that category */
	if (mask & hak.LOG_ALL_TYPES) == 0 {
		mask |= hak.LOG_ALL_TYPES
	}
	if (mask & hak.LOG_ALL_LEVELS) == 0 {
		mask |= hak.LOG_ALL_LEVELS
	}

	return logstr[0:comma], mask, nil
}

func handle_arguments(param *Param) error {
	/*
	var nargs int = len(os.Args)
	var i int

	for i = 1; i < nargs; i++ {
		if strings.HasPrefix(os.Args[i], "--log=") {
			param.log_file = os.Args[i][6:]
		} else if os.Args[i] == "--log" {
			i++
			param.log_file = os.Args[i]
		} else if strings.HasPrefix(os.Args[i], "--") || strings.HasPrefix(os.Args[i], "-") {
			return fmt.Errorf("unknown option - %s", os.Args[i])
		} else {
			break
		}
	}

	if i >= nargs {
		return fmt.Errorf("no input file specified")
	}

	param.input_file = os.Args[i]
	return nil
	*/
	var fs *flag.FlagSet
	var heapsize *uint
	var modlibdirs *string
	var incdirs *string
	var log *string
	var verbose *bool
	var show_info *bool
	var show_version *bool
	var err error

	fs = flag.NewFlagSet(os.Args[0], flag.ContinueOnError)

	/* the same set bin/hak.c accepts. the flag package treats -x and --x
	 * alike, so registering both spellings of a short option is enough to
	 * give -I and --incdirs the same destination. */
	heapsize = fs.Uint("heapsize", DEFAULT_HEAPSIZE, "specify the heap size in bytes")
	incdirs = fs.String("incdirs", "", "specify the list of include directories")
	fs.StringVar(incdirs, "I", "", "specify the list of include directories")
	log = fs.String("log", "", "specify the log file path and options")
	fs.StringVar(log, "l", "", "specify the log file path and options")
	modlibdirs = fs.String("modlibdirs", "", "specify directories to load modules from")
	verbose = fs.Bool("v", false, "show verbose messages")
	show_info = fs.Bool("info", false, "show build information")
	show_version = fs.Bool("version", false, "show version information")

	param.fs_usage = fs.Usage
	fs.Usage = empty_usage  // i don't want fs.Parse() print the usage
	fs.SetOutput(io.Discard) // nor its own copy of the error, which we report ourselves
	err = fs.Parse(os.Args[1:])
	fs.Usage = param.fs_usage // restore it
	fs.SetOutput(os.Stderr)   // so the restored usage still prints
	if err != nil {
		return fmt.Errorf("command line error - %s", err.Error())
	}

	param.heapsize = *heapsize
	param.incdirs = *incdirs
	param.modlibdirs = *modlibdirs
	param.verbose = *verbose

	/* --info implies --version and shows more, so it wins when both are given */
	if *show_info {
		param.show_info = 2
	} else if *show_version {
		param.show_info = 1
	} else {
		param.show_info = 0
	}

	if *log != "" {
		param.log_target, param.log_mask, err = parse_logopt(*log)
		if err != nil {
			return err
		}
	}

	/* --info and --version answer on their own and need no script */
	if param.show_info > 0 {
		return nil
	}

	if fs.NArg() < 1 {
		/* no script file given - read the program from the standard input,
		 * as bin/hak.c does. the name is only a label here: it is what the
		 * error messages show and what an #include resolves against, and
		 * having no directory part in it makes a relative include resolve
		 * against the current directory. */
		param.input_file = "<stdin>"
		param.input_is_stdin = true
		return nil
	} else if fs.NArg() > 1 {
		/* bin/hak.c also takes an optional output file as the second
		 * argument, but the go binding attaches the user data streams
		 * through handler objects rather than a path, so there is nothing
		 * to pass it to yet. */
		return fmt.Errorf("too many input files specified")
	}

	param.input_file = fs.Arg(0)
	return nil
}

/* how far main() has got, as seen by the signal-watching goroutine. it stands
 * in for g_hak_termreq_caught in bin/hak.c, but it is a phase rather than a
 * flag, and it only ever moves forward.
 *
 * The c program can afford a flag because handle_sigint() reads it inside the
 * delivery, and because SIGTERM and SIGHUP are left at SIG_DFL outside
 * hak_catch_termreq() - the kernel decides those atomically, at the instant
 * the signal lands. Nothing here can do either. signal.Notify() cannot be
 * switched off for the duration (see start_signal_handler), so the decision
 * moves into the goroutine, which sees the signal only after the runtime and
 * the os/signal forwarder have each had a scheduling turn. A flag cleared
 * when Execute() returns can therefore read false for a signal that arrived
 * while it was still running - and the goroutine would then kill a process
 * that had already stopped cleanly. A phase that never goes backwards cannot
 * be misread that way. */
const (
	sig_phase_before = iota /* execution has not started */
	sig_phase_during        /* hak_catch_termreq() is in effect */
	sig_phase_after         /* execution is over, main is on its way out */
)

var g_sig_phase atomic.Int32

/* start_signal_handler stands in for set_signal(SIGINT, handle_sigint) in
 * bin/hak.c, and for the SIGPIPE disposition set beside it.
 *
 * The go runtime installs handlers of its own for SIGINT, SIGTERM and SIGHUP
 * at startup and kills the process from them. hak_catch_termreq() chains
 * whatever handler it finds behind its own - see dispatch_siginfo() in
 * lib/std.c - so the runtime handler still runs after the vm has been told
 * about the signal, and the process dies before the vm, or a script that
 * caught the signal with sys.sig-catch, ever gets a turn. signal.Notify()
 * tells the runtime that these signals are spoken for, which is what stops
 * it killing us; the channel is what we act on.
 *
 * Notify() is done once and never undone. signal.Stop() and signal.Reset()
 * call sigaction() to put the runtime's own disposition back, which would
 * tear out whatever handler hak has installed by then. */
func start_signal_handler(x *hak.Hak) {
	var ch chan os.Signal

	ch = make(chan os.Signal, 1)
	signal.Notify(ch, syscall.SIGINT, syscall.SIGTERM, syscall.SIGHUP)

	/* Writing to a pipe whose reader has gone raises SIGPIPE. the go runtime
	 * turns it into EPIPE for the writes it makes itself, but hak writes
	 * through the c library, where the default disposition still kills the
	 * process. this is the counterpart of set_signal_to_ignore(SIGPIPE). */
	signal.Ignore(syscall.SIGPIPE)

	go func() {
		for s := range ch {
			/* A signal a script claimed with sys.sig-catch never reaches this
			 * channel at all: dispatch_siginfo() does not chain to the go
			 * runtime's handler while the claim stands, and that handler is
			 * what forwards to signal.Notify(). So everything arriving here is
			 * unclaimed, and the only question left is whether the vm has it.
			 *
			 * Past sig_phase_before these three belong to hak_catch_termreq(),
			 * and post_sig_to_all_haks() has already asked the vm to stop -
			 * the same reason handle_sigint() in bin/hak.c skips hak_abort(). */
			if g_sig_phase.Load() != sig_phase_before { continue }

			if s == syscall.SIGINT {
				/* before execution this is all handle_sigint() does */
				x.Abort()
			} else {
				/* bin/hak.c leaves SIGTERM and SIGHUP at their default
				 * disposition outside execution, so reproduce that instead of
				 * swallowing them. safe only on this side of the branch: no
				 * hak handler is installed for them in this phase, so there is
				 * none for signal.Stop() to tear out. */
				signal.Stop(ch)
				syscall.Kill(syscall.Getpid(), s.(syscall.Signal))
			}
		}
	}()
}

func start_ticker(x *hak.Hak) func() {
	var ticker *time.Ticker
	var ticker_stop chan bool
	var ticker_done chan bool
	var stopper func()

	ticker = time.NewTicker(20 * time.Millisecond)
	ticker_done = make(chan bool)
	ticker_stop = make(chan bool)

	go func() {
		for {
			select {
				case <- ticker_stop:
					goto done
				case <- ticker.C:
					x.RaiseTick()
			}
		}

	done:
		ticker.Stop()
		ticker_done <- true
	}()
	x.RcvTick(true)

	stopper = func() {
		x.RcvTick(false)
		ticker_stop <- true
		<- ticker_done // wait for the ticker to stop

		// if i don't close the the two channels below, the multiple calls to the
		// returned stopper function wouldn't cause immediate panic for writing
		// on a closed channel. but i would still close them as i don't want to
		// cater for generic use of this function and this function wasn't
		// written to be generic. i don't care to use any other more advanced
		// mechanisms. the caller must ensure to call this stopper only once.
		close(ticker_stop)
		close(ticker_done)
	}

	return stopper
}

func main() {

	var x *hak.Hak = nil
	var err error = nil
	var param Param
	var stop_ticker func()

	var rfh hak.CciFileHandler
	var sfh hak.UdiFileHandler
	var pfh hak.UdoFileHandler

	err = handle_arguments(&param)
	if err != nil {
		fmt.Printf("ERROR: %s\n", err.Error())
		param.fs_usage()
		os.Exit(1)
	}

	if param.show_info > 0 {
		fmt.Printf("%s %s (%s,%s)\n", PACKAGE_NAME, PACKAGE_VERSION, runtime.GOARCH, runtime.GOOS);
		if param.show_info > 1 {
			fmt.Println(hak.BuildInfo())
		}
		os.Exit(0)
	}

	x, err = hak.New()
	if err != nil {
		fmt.Printf("ERROR: failed to instantiate hak - %s\n", err.Error())
		os.Exit(1)
	}

	/* no teardown counterpart - the watcher lives as long as the process,
	 * and main() leaves through os.Exit() in every path anyway. */
	start_signal_handler(x)

	if param.log_target != "" {
		/* honour both halves of --log. the previous code discarded the path
		 * and always logged everything to /dev/stderr. */
		x.SetLogMask(param.log_mask)
		err = x.SetLogTarget(param.log_target)
		if err != nil {
			fmt.Printf("ERROR: failed to set log target - %s\n", err.Error())
			os.Exit(1)
		}
	}

	if param.incdirs != "" {
		x.SetIncDirs(param.incdirs)
	}

	if param.modlibdirs != "" {
		x.SetModLibDirs(param.modlibdirs)
	}

	x.SetTrait(x.GetTrait() | hak.TRAIT_LANG_ENABLE_EOL)

	err = x.Ignite(uintptr(param.heapsize))
	if err != nil {
		fmt.Printf("ERROR: failed to ignite - %s\n", err.Error())
		goto oops
	}
	err = x.AddBuiltinPrims()
	if err != nil {
		fmt.Printf("ERROR: failed to add builtin primitives - %s\n", err.Error())
		goto oops
	}

	err = x.AttachCCIO(&rfh, param.input_file)
	if err != nil {
		fmt.Printf("ERROR: failed to attach input file handler - %s\n", err.Error())
		goto oops
	}

	err = x.AttachUDIO(&sfh, &pfh)
	if err != nil {
		fmt.Printf("ERROR: failed to attach the user I/O handler - %s\n", err.Error())
		goto oops
	}

	err = x.BeginFeed()
	if err != nil {
		fmt.Printf("ERROR: %s\n", err.Error())
		goto oops
	}

	if param.input_is_stdin {
		err = x.FeedFromReader(os.Stdin)
	} else {
		err = x.FeedFromFile(param.input_file)
	}
	//err = x.FeedString(`(printf ">>>>>>>>> [%d]\n" (+ 30 455))
	//   (printf ">>>>>>>>> [%d]\n" (+ 11 455))
	//   #include "a.hak"
	//   (printf ">>>>>>>>> [%d]\n" (+ 20 455))`)
	if err != nil {
		fmt.Printf("ERROR: %s\n", err.Error())
		goto oops
	}

	err = x.EndFeed()
	if err != nil {
		fmt.Printf("ERROR: %s\n", err.Error())
		goto oops
	}

	/* Decode() writes the bytecode mnemonics through the log, so it only
	 * produces anything when --log selects the mnemonic type. the log mask
	 * is no longer cleared afterwards - doing that silenced --log for the
	 * whole of Execute(). */
	x.Decode()

	stop_ticker = start_ticker(x)
	hak.CatchTermreq()
	g_sig_phase.Store(sig_phase_during)
	err = x.Execute()
	g_sig_phase.Store(sig_phase_after)
	hak.UncatchTermreq()
	stop_ticker()
	if err != nil {
		//fmt.Printf("ERROR: %s[%d:%d] - %s\n", herr.File, herr.Line, herr.Colm, herr.Msg)
		fmt.Printf("ERROR: %s\n", err.Error())
		goto oops
	}

	if param.verbose {
		fmt.Printf("EXECUTION OK - %s\n", param.input_file)
	}

	x.Close()
	os.Exit(0)

oops:
	if x != nil {
		x.Close()
		x = nil
	}
	os.Exit(1)
}
