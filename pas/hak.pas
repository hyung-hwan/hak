unit Hak;

{$mode objfpc}{$H+}
{$macro on}
{$linklib hak}
{$linklib c}
{$linklib dl}
{$linklib gcc}

{$if defined(HAK_LIB_QUADMATH_REQUIRED)}
{$linklib quadmath}
{$endif}

interface

uses SysUtils, Sha1;

type
	BitMask = longword; (* this must match hak_bitmask_t in hak.h *)

(*const
	TRAIT_LANG_ENABLE_EOL = (BitMask(1) shl 14); *)

type
	Bchar = System.AnsiChar;
	PBchar = System.PAnsiChar;

{$if defined(HAK_WIDE_CHAR_SIZE_IS_4)}
	Uchar = System.UCS4Char;
	PUchar = System.PUCS4Char;
{$else}
	Uchar = System.WideChar;
	PUchar = System.PWideChar;
{$endif}

	TraitBit = ( (* this enum must follow hak_trait_t in hak.h *)
		LANG_ENABLE_EOL = (BitMask(1) shl 14)
	);

	ErrNum = ( (* this enum must follow hak_errnum_t in hak.h *)

		ENOERR,
		EGENERIC,
		ENOIMPL,
		ESYSERR,
		EINTERN,

		ESYSMEM,
		EOOMEM,
		ETYPE,
		EINVAL,
		ENOENT,

		EEXIST,
		EBUSY,
		EACCES,
		EPERM,
		ENOTDIR,

		EINTR,
		EPIPE,
		EAGAIN,
		EBADHND,
		EFRMFLOOD,

		EMSGRCV,
		EMSGSND,
		ENUMARGS,
		ERANGE,
		EBCFULL,

		EDFULL,
		EPFULL,
		EFINIS,
		EFLOOD,
		EDIVBY0,

		EIOERR,
		EECERR,
		EBUFFULL,
		ESYNERR,
		ECALL,
		ECALLARG,
		ECALLRET,
		ESEMFLOOD,
		EEXCEPT,
		ESTKOVRFLW,
		ESTKUNDFLW
	);

	Option = ( (* this enum must follow hak_option_t in hak.h *)
		TRAIT,
		LOG_MASK,
		LOG_MAXCAPA,

		LOG_TARGET_BCSTR,
		LOG_TARGET_UCSTR,
		LOG_TARGET_BCS,
		LOG_TARGET_UCS,

		SYMTAB_SIZE,
		SYSDIC_SIZE,
		PROCSTK_SIZE,
		EXSTK_SZIE,
		CLSTK_SIZE,

		MODLIBDIRS_BCSTR,
		MODLIBDIRS_UCSTR,
		MODPREFIX,
		MODPOSTFIX,
		MODINCTX,

		INCDIRS_BCSTR,
		INCDIRS_UCSTR
	);

	IoCmd = ( (* this enum must follow hak_io_cmd_t in hak.h *)
		IO_OPEN,
		IO_CLOSE,
		IO_READ,
		IO_READ_BYTES,
		IO_WRITE,
		IO_WRITE_BYTES,
		IO_FLUSH
	);

	LocationB = record
		line: System.SizeUint;
		colm: System.SizeUint;
		filp: PBchar;
	end;

	LocationU = record
		line: System.SizeUint;
		colm: System.SizeUint;
		filp: PUchar;
	end;

	ErrorException = class(SysUtils.Exception)
	private
		error_code: integer;
		error_file: string;
		error_line: System.SizeUint;
		error_colm: System.SizeUint;

	public
		constructor Create(const msg: string); overload;
		constructor Create(const msg: string; cod: integer; const fil: string; lin: System.SizeUint; col: System.SizeUint); overload;

		property Code: integer read error_code;
		property Line: System.SizeUint read error_line;
		property Column: System.SizeUint read error_colm;
		property FileName: string read error_file;
	end;

{$ifndef HAK_CCI_BUF_LEN}
{$define HAK_CCI_BUF_LEN := 2048}
{$endif}

//{$packrecords c}
	CciArgPtr = ^CciArg;
	CciArg = record (* this record must follow the public part of hak_io_cciarg_t in hak.h *)
		name: PUchar;
		handle: pointer;
		unique_id: array[0..31] of Byte;
		unique_id_len: Byte;
		byte_oriented: integer;
		buf: array[0..(HAK_CCI_BUF_LEN - 1)] of Uchar;
		xlen: System.SizeUint;
		includer: CciArgPtr;
	end;
//{$packrecords normal}

	Interp = class
	protected
		handle: pointer;
		basefile: string;

	public
		constructor Create(x: integer);
		destructor Destroy(); override;
		function GetIncDirs(): System.RawByteString;
		procedure SetIncDirs(dirs: System.PAnsiChar);
		procedure SetIncDirs(dirs: PUchar);
		procedure SetModLibDirs(dirs: System.PAnsiChar);
		procedure SetModLibDirs(dirs: PUchar);
		procedure Ignite(heapsize: System.SizeUint);
		procedure AddBuiltinPrims();
		procedure CompileFile(filename: System.PAnsiChar);
		procedure CompileText(text: System.PAnsiChar);
		procedure CompileText(text: System.PAnsiChar; len: System.SizeUint);
		procedure CompileText(text: PUchar);
		procedure CompileText(text: PUchar; len: System.SizeUint);
{$if defined(HAK_WIDE_CHAR_SIZE_IS_4)}
		procedure CompileText(text: PWideChar);
		procedure CompileText(text: PWideChar; len: System.SizeUint);
{$endif}
		procedure Execute();
		procedure Abort();

	protected
		function FetchException(const hdr: string): Exception;
	end;

	InterpExt = record
		self: Interp;
	end;

	InterpExtPtr = ^InterpExt;

	IO = class
	public
		procedure Open(); virtual; abstract;
		procedure Close(); virtual; abstract;
		function Read(): System.SizeUint; virtual; abstract;
	end;

	SynerrBPtr = ^SynerrB;
	SynerrB = record
		num: integer;
		loc: LocationB;
	end;

	ErrbinfPtr = ^Errbinf;
	Errbinf = record
		num: integer;
		msg: array[0..2047] of Bchar;
		loc: LocationB;
	end;

	ErruinfPtr = ^Errbinf;
	Erruinf = record
		num: integer;
		msg: array[0..2047] of Uchar;
		loc: LocationU;
	end;

	Errinf = Erruinf;
	ErrinfPtr = ErruinfPtr;


(*----- external hak function -----*)
function hak_errnum_to_errbcstr(errnum: integer; errbuf: pointer; errbufsz: System.SizeUint): pointer; cdecl; external;
function hak_errnum_is_synerr(errnum: integer): boolean; cdecl; external;

function hak_openstd(xtnsize: System.SizeUint; errinf: pointer): pointer; cdecl; external;
procedure hak_close(handle: pointer); cdecl; external;
function hak_getxtn(handle: pointer): InterpExtPtr; cdecl; external;

function hak_setoption(handle: pointer; option: Option; value: pointer): integer; cdecl; external;
function hak_getoption(handle: pointer; option: Option; value: pointer): integer; cdecl; external;

procedure hak_seterrnum(handle: pointer; errnum: integer); cdecl; external;
function hak_geterrnum(handle: pointer): integer; cdecl; external;

procedure hak_seterrbmsg(handle: pointer; errnum: integer; errmsg: PBchar); cdecl; external;
function hak_geterrbmsg(handle: pointer): PBchar; cdecl; external;

procedure hak_geterrbinf(handle: pointer; errinf: pointer); cdecl; external;
procedure hak_geterruinf(handle: pointer; errinf: pointer); cdecl; external;

function hak_ignite(handle: pointer; heapsize: System.SizeUint): integer; cdecl; external;
function hak_addbuiltinprims(handle: pointer): integer; cdecl; external;
function hak_beginfeed(handle: pointer; on_cnode: pointer): integer; cdecl; external;
function hak_feedbchars(handle: pointer; data: PBchar; len: System.SizeUint): integer; cdecl; external;
function hak_feeduchars(handle: pointer; data: PUchar; len: System.SizeUint): integer; cdecl; external; (* this is wrong in deed - hak_uchar_t may not been Uchar ..*)
function hak_endfeed(handle: pointer): integer; cdecl; external;

function hak_attachccio(handle: pointer; cci: pointer): integer; cdecl; external;
function hak_attachcciostdwithbcstr(handle: pointer; cci: PBchar): integer; cdecl; external;
procedure hak_detachccio(handle: pointer); cdecl; external;
function hak_attachudiostdwithbcstr(handle: pointer; udi: PBchar; udo: PBchar): integer; cdecl; external;
procedure hak_detachudio(handle: pointer); cdecl; external;
function hak_compile(handle: pointer; cnode: pointer; flags: integer): integer; cdecl; external;
function hak_execute(handle: pointer): pointer; cdecl; external;

(* process switching is driven by a global tick counter that only advances
 * while the ticker runs. without it a process that never yields is never
 * preempted - see t/tick-01.hak. these are process-global, so they are
 * started and stopped around each execution, as bin/hak.c does. *)
function hak_start_ticker(): integer; cdecl; external;
procedure hak_stop_ticker(); cdecl; external;
procedure hak_catch_termreq(); cdecl; external;
procedure hak_uncatch_termreq(); cdecl; external;

(* the ticker is process-global, but reception is per instance: an instance
 * ignores every tick until hak_rcvtick(handle, 1) has been called on it. *)
procedure hak_rcvtick(handle: pointer; enabled: integer); cdecl; external;
procedure hak_abort(handle: pointer) cdecl; external;

procedure hak_getsynerrb(handle: pointer; synerr: SynerrBPtr) cdecl; external;
function hak_syserrstrb(handle: pointer; syserr_type: integer; syserr_code: integer; buf: PBchar; len: System.SizeUint): integer; cdecl; external;
function hak_count_ucstr(ptr: PUchar): System.SizeUint; cdecl; external;
(*----- end external hak function -----*)

(* True between hak_catch_termreq() and hak_uncatch_termreq() in Execute(),
 * so that an application signal handler can tell whether the vm already has
 * the signal. It is the counterpart of g_hak_termreq_caught in bin/hak.c,
 * which lives in the application there because the application brackets the
 * execution; here Execute() does, so it has to live in this unit. *)
function TermreqCaught(): Boolean;

implementation

uses Math, Classes;

type
	NamedHandle = record
		handle: THandle;
		name: System.RawByteString;
	end;

	NamedHandlePtr = ^NamedHandle;


function PUCS4CharLength(p: PUCS4Char): System.SizeUint;
var
	len: System.SizeUint;
begin
	len := 0;
	while p[len] <> 0 do Inc(len);
	exit(len);
end;

function PUCS4CharToWideString(p: PUCS4Char): System.WideString;
var
	len: System.SizeUint;
	arr: System.UCS4String;
begin
	len := PUCS4CharLength(p);

	(* len + 1 for SetLength because UCS4StringToWideString() skips the last character in RTL.
	   https://gitlab.com/freepascal.org/fpc/source/-/blob/main/rtl/inc/ustrings.inc
  function UCS4StringToUnicodeString(const s : UCS4String) : UnicodeString;
  var
    i        : SizeInt;
    reslen   : SizeInt;
  begin
    reslen:=0;
    for i:=0 to length(s)-2 do
      Inc(reslen,1+ord((s[i]>$ffff) and (cardinal(s[i])<=$10ffff)));
    SetLength(result,reslen);
    UCS4Decode(s,pointer(result));
  end;
	*)

	SetLength(arr, len + 1);
	System.Move(p^, arr[0], len * SizeOf(UCS4Char));

	exit(UCS4StringToWideString(arr));
end;

(* read from a signal handler, written by Execute(). a plain integer is enough
 * for a flag that only ever holds 0 or 1 - the same reasoning as the
 * sig_atomic_t in bin/hak.c, which is about range rather than atomicity. *)
var
	termreq_caught: System.LongInt = 0;

function TermreqCaught(): Boolean;
begin
	exit(termreq_caught <> 0);
end;

constructor ErrorException.Create (const msg: string);
begin
	inherited Create(msg);
end;

constructor ErrorException.Create (const msg: string; cod: integer; const fil: string; lin: System.SizeUint; col: System.SizeUint);
begin
	inherited Create(msg);
	self.error_code := cod;
	self.error_file := fil;
	self.error_line := lin;
	self.error_colm := col;
end;

constructor Interp.Create(x: integer);
var
	h: pointer;
	ei: Errinf;
	ebi: Errbinf;
	tb: BitMask;
	ext: InterpExtPtr;
begin
	h := hak_openstd(System.SizeOf(Interp), @ei);
	if h = nil then begin
{$if defined(HAK_WIDE_CHAR_SIZE_IS_4)}
		raise Exception.Create(System.UTF8Encode(PUCS4CharToWideString(ei.msg)));
{$else}
		raise Exception.Create(System.UTF8Encode(ei.msg));
{$endif}
	end;

	if hak_getoption(h, Option.TRAIT, @tb) <= -1 then tb := 0;

	tb := tb or BitMask(TraitBit.LANG_ENABLE_EOL);
	if hak_setoption(h, Option.TRAIT, @tb) <= -1 then begin
		hak_geterrbinf(h, @ebi);
		hak_close(h);
		raise Exception.Create(ebi.msg);
	end;

	self.handle := h;

	ext := hak_getxtn(h);
	ext^.self := self;
end;

destructor Interp.Destroy;
begin
	if self.handle <> nil then
	begin
		hak_close(self.handle);
		self.handle := nil;
	end;
	inherited;
end;

function Interp.FetchException(const hdr: string): Exception;
var
	ebi: Errbinf;
	serr: SynerrB;
	filp: PBchar;
	xmsg: string;
begin
	hak_geterrbinf(self.handle, @ebi);
	if hak_errnum_is_synerr(ebi.num) then begin
		hak_getsynerrb(self.handle, @serr);
		filp := PBchar('');
		if serr.loc.filp <> nil then filp := serr.loc.filp;
		exit(ErrorException.Create(string(ebi.msg), ebi.num, string(filp), serr.loc.line, serr.loc.colm));
	end
	else if ebi.loc.line > 0 then begin
		exit(ErrorException.Create(string(ebi.msg), ebi.num, string(ebi.loc.filp), ebi.loc.line, ebi.loc.colm));
	end
	else begin
		if hdr = '' then
			xmsg := string(ebi.msg)
		else
			xmsg := SysUtils.Format('%s - %s', [hdr, string(ebi.msg)]);
		exit(Exception.Create(xmsg));
	end;
end;

function Interp.GetIncDirs(): System.RawByteString;
var
	p: System.PAnsiChar;
begin
	(* the option holds a pointer to the interpreter's own copy, so nothing is
	 * freed here. it is empty unless SetIncDirs() has been called. *)
	p := nil;
	if hak_getoption(self.handle, Option.INCDIRS_BCSTR, @p) <= -1 then exit('');
	if p = nil then exit('');
	exit(System.RawByteString(p));
end;

procedure Interp.SetIncDirs(dirs: System.PAnsiChar);
begin
	if hak_setoption(self.handle, Option.INCDIRS_BCSTR, dirs) <= -1 then
	begin
		raise self.FetchException('failed to set incdirs');
	end;
end;

procedure Interp.SetIncDirs(dirs: PUchar);
begin
	if hak_setoption(self.handle, Option.INCDIRS_UCSTR, dirs) <= -1 then
	begin
		raise self.FetchException('failed to set incdirs');
	end;
end;

procedure Interp.SetModLibDirs(dirs: System.PAnsiChar);
begin
	if hak_setoption(self.handle, Option.MODLIBDIRS_BCSTR, dirs) <= -1 then
	begin
		raise self.FetchException('failed to set modlibdirs');
	end;
end;

procedure Interp.SetModLibDirs(dirs: PUchar);
begin
	if hak_setoption(self.handle, Option.MODLIBDIRS_UCSTR, dirs) <= -1 then
	begin
		raise self.FetchException('failed to set modlibdirs');
	end;
end;

procedure Interp.Ignite(heapsize: System.SizeUint);
begin
	if hak_ignite(self.handle, heapsize) <= -1 then
	begin
		raise self.FetchException('failed to ignite');
	end;
end;

procedure Interp.AddBuiltinPrims();
begin
	if hak_addbuiltinprims(self.handle) <= -1 then
	begin
		raise self.FetchException('failed to add builtin primitives');
	end;
end;

function handle_to_self(handle: pointer): Interp;
var
	ext: InterpExtPtr;
begin
	ext := hak_getxtn(handle);
	exit(ext^.self);
end;

(* report why an open failed.
 *
 * errno cannot be trusted on its own here. FileOpen() rejects a directory on
 * its own account, without any syscall failing, so it neither sets errno nor
 * clears it - the value left over from an earlier failed attempt is still
 * there, and the include search makes earlier failed attempts the norm. Asking
 * whether the name is a directory is therefore the reliable test, and it has
 * to come first; errno is only consulted once that is ruled out.
 *
 * (when errno has never been set at all it reads 0, and SysErrorMessage(0)
 * says "Success", which is the other way this used to mislead.) *)
procedure set_open_error(handle: pointer; const name: System.RawByteString);
var
	err: System.Integer;
begin
	err := SysUtils.GetLastOSError();
	if SysUtils.DirectoryExists(name) then
		hak_seterrbmsg(handle, System.Ord(ErrNum.EIOERR), PBchar('Is a directory'))
	else if err <> 0 then
		hak_seterrbmsg(handle, hak_syserrstrb(handle, 0, err, nil, 0), PBchar(SysUtils.SysErrorMessage(err)))
	else
		hak_seterrbmsg(handle, System.Ord(ErrNum.EIOERR), PBchar('cannot open file'));
end;

function cci_handler(handle: pointer; cmd: IoCmd; arg: CciArgPtr): integer; cdecl;
var
	nf: NamedHandlePtr;
	len: System.LongInt;
	err: System.Integer;
	name: System.RawByteString;
	raw: System.RawByteString;
	basedir: System.RawByteString;
	cand: System.RawByteString;
	rest: System.RawByteString;
	dir: System.RawByteString;
	sep: System.Integer;
	try_incdirs: System.Boolean;
	self: Interp;
	dgst: Sha1.TSHA1Digest;
begin
	case cmd of
		IO_OPEN: begin
			self := handle_to_self(handle);

			try_incdirs := false;

			if arg^.includer = nil then begin
				(* main stream *)
				name := self.basefile;
			end
			else begin
				(* included file *)
				nf := NamedHandlePtr(arg^.includer^.handle);
				basedir := SysUtils.ExtractFilePath(nf^.name);
				raw := System.UTF8Encode(WideString(arg^.name));
				name := raw;
				if SysUtils.CompareStr(basedir, '') <> 0 then
					name := SysUtils.ConcatPaths([basedir, name]);

				(* a name the author anchored - absolute, or written with an
				 * explicit ./ or ../ - is meant to resolve against the includer
				 * alone. anything else may fall back to the include directories.
				 * this mirrors open_cci_stream() in lib/std.c and the go
				 * handler in hak-cb.go.
				 *
				 * [NOTE] a windows drive-qualified name such as c:\x.hak is not
				 * recognised as absolute here. lib/std.c carries the same
				 * limitation and the same TODO, so the two stay in step. *)
				try_incdirs :=
					(System.Copy(raw, 1, 1) <> '/') and
					(System.Copy(raw, 1, 1) <> PathDelim) and
					(System.Copy(raw, 1, 2) <> './') and
					(System.Copy(raw, 1, 3) <> '../');
			end;

			System.New(nf);
			if nf = nil then begin
				err := SysUtils.GetLastOSError();
				hak_seterrbmsg(handle, hak_syserrstrb(handle, 0, err, nil, 0), PBchar(SysUtils.SysErrorMessage(err)));
				exit(-1);
			end;

			if arg^.includer <> nil then begin
				(* included file *)
				nf^.handle := SysUtils.FileOpen(name, SysUtils.fmOpenRead);

				if (nf^.handle = System.THandle(-1)) and try_incdirs then begin
					(* walk the include directories in turn. PathSep is ':' on
					 * unix and ';' on windows, matching INCDIR_SEP in lib/std.c.
					 * an empty entry means the current directory. *)
					rest := self.GetIncDirs();
					while (nf^.handle = System.THandle(-1)) and (rest <> '') do begin
						sep := System.Pos(SysUtils.PathSep, rest);
						if sep > 0 then begin
							dir := System.Copy(rest, 1, sep - 1);
							rest := System.Copy(rest, sep + 1, System.Length(rest));
						end
						else begin
							dir := rest;
							rest := '';
						end;

						if dir = '' then cand := raw
						else cand := SysUtils.ConcatPaths([dir, raw]);

						(* record every attempt, not just a successful one. on
						 * success this is the path that opened, and it becomes
						 * the includer path for anything this file includes in
						 * turn. on final failure it is the last candidate tried,
						 * which is what the error should name - open_cci_stream()
						 * in lib/std.c reports its last candidate too. *)
						name := cand;
						nf^.handle := SysUtils.FileOpen(cand, SysUtils.fmOpenRead);
					end;
				end;

				if nf^.handle = System.THandle(-1) then begin
					set_open_error(handle, name);
					System.Dispose(nf);
					exit(-1);
				end;
			end
			else begin
				nf^.handle := THandle(-1);
			end;

			nf^.name := name;
			arg^.handle := pointer(nf);
			dgst := Sha1.SHA1String(SysUtils.ExpandFileName(name));
			System.Move(dgst, arg^.unique_id, System.SizeOf(dgst));
			arg^.unique_id_len := System.SizeOf(dgst);
			arg^.byte_oriented := 1;
		end;

		IO_CLOSE: begin
			nf := NamedHandlePtr(arg^.handle);
			if nf^.handle <> System.THandle(-1) then SysUtils.FileClose(nf^.handle);
			System.Dispose(nf);
		end;

		IO_READ_BYTES: begin
			nf := NamedHandlePtr(arg^.handle);
			len := SysUtils.FileRead(nf^.handle, arg^.buf, System.SizeOf(arg^.buf)); (* use SizeOf a Uchar buffer as it needs to fill it with bytes *)
			if len <= -1 then begin
				err := SysUtils.GetLastOSError(); (* must be read before anything else can overwrite it *)
				hak_seterrbmsg(handle, hak_syserrstrb(handle, 0, err, nil, 0), PBchar(SysUtils.SysErrorMessage(err)));
				exit(-1);
			end;
			arg^.xlen := len;
		end;

		IO_FLUSH:
			(* no effect on an input stream *)
			;

		(* the following operations are prohibited on the code input stream:
		IO_READ:
		IO_WRITE:
		IO_WRITE_BYTES:
		*)
		else begin
			hak_seterrnum(handle, 999); (* TODO: change error code *)
			exit(-1);
		end;
	end;

	exit(0);
end;

(* a nil or empty filename means the standard input, mirroring bin/hak.c when
 * it is given no script file. '<stdin>' is only a label: it is what an error
 * message names, and what an #include resolves against - carrying no directory
 * part, it makes a relative include resolve against the current directory. *)
procedure Interp.CompileFile(filename: System.PAnsiChar);
var
	f: System.THandle = -1;
	is_stdin: boolean = false;
	name: string;
	attached: boolean = false;
	feed_ongoing: boolean = false;
	buf: array[0..1023] of System.AnsiChar;
	len: System.LongInt;
	excpt: SysUtils.Exception;
label
	oops;
begin
	if (filename = nil) or (filename^ = #0) then begin
		is_stdin := true;
		name := '<stdin>';
		f := System.StdInputHandle;
	end
	else begin
		name := filename;
		f := SysUtils.FileOpen(filename, SysUtils.fmOpenRead);
		if f = System.THandle(-1) then begin
			excpt := Exception.Create('failed to open ' + name + ' - ' +  SysUtils.SysErrorMessage(SysUtils.GetLastOSError()));
			goto oops;
		end;
	end;

	self.basefile := name;
	if hak_attachccio(self.handle, @cci_handler) <= -1 then begin
		excpt := self.FetchException('failed to attach ccio handler');
		goto oops;
	end;
	attached := true;

	if hak_beginfeed(self.handle, nil) <= -1 then begin
		excpt := self.FetchException('failed to begin feeding');
		goto oops;
	end;
	feed_ongoing := true;

	while true do begin
		len := SysUtils.FileRead(f, buf, System.SizeOf(buf));
		if len <= -1 then begin
			excpt := Exception.Create('failed to read ' + name + ' - ' +  SysUtils.SysErrorMessage(SysUtils.GetLastOSError()));
			goto oops;
		end;
		if len = 0 then break;

		if hak_feedbchars(self.handle, buf, len) <= -1 then begin
			excpt := self.FetchException('failed to feed text');
			goto oops;
		end;
	end;

	if hak_endfeed(self.handle) <= -1 then begin
		excpt := self.FetchException('failed to end feeding');
		goto oops;
	end;
	feed_ongoing := false;

	hak_detachccio(self.handle);
	self.basefile := '';
	if not is_stdin then SysUtils.FileClose(f);
	exit();

oops:
	if feed_ongoing then hak_endfeed(self.handle);
	if attached then hak_detachccio(self.handle);
	self.basefile := '';
	if (not is_stdin) and (f <> System.THandle(-1)) then SysUtils.FileClose(f);
	raise excpt;
end;

procedure Interp.CompileText(text: System.PAnsiChar);
begin
	self.CompileText(text, SysUtils.Strlen(text));
end;

procedure Interp.CompileText(text: System.PAnsiChar; len: System.SizeUint);
var
	excpt: Exception;
begin
	if hak_attachcciostdwithbcstr(self.handle, nil) <= -1 then begin
		excpt := self.FetchException('failed to attach ccio handler');
		raise excpt;
	end;

	if hak_beginfeed(self.handle, nil) <= -1 then begin
		excpt := self.FetchException('failed to begin feeding');
		hak_detachccio(self.handle);
		raise excpt;
	end;

	if hak_feedbchars(self.handle, text, len) <= -1 then begin
		excpt := self.FetchException('failed to feed text');
		hak_endfeed(self.handle);
		hak_detachccio(self.handle);
		raise excpt;
	end;

	if hak_endfeed(self.handle) <= -1 then begin
		excpt := self.FetchException('failed to end feeding');
		hak_detachccio(self.handle);
		raise excpt;
	end;

	hak_detachccio(self.handle);
end;

{$if defined(HAK_WIDE_CHAR_SIZE_IS_4)}
procedure Interp.CompileText(text: PWideChar);
var
	x: UCS4String;
begin
	x := WideStringToUcs4String(text);
	self.CompileText(PUchar(x));
end;

procedure Interp.CompileText(text: PWideChar; len: System.SizeUint);
var

	x_text: PBchar;
	x_capa: System.SizeUint;
	x_len: System.SizeUint;
begin
	x_capa := len * 4 + 1; (* allocation sizing for the worst case *)
	System.GetMem(x_text, x_capa);
	try
		x_len := System.UnicodeToUtf8(x_text, x_capa, text, len);
		self.CompileText(x_text, x_len);
	finally
		FreeMem(x_text);
	end;
end;
{$endif}

procedure Interp.CompileText(text: PUchar);
begin
	(*self.CompileText(text, SysUtils.Strlen(text));*)
	self.CompileText(text, hak_count_ucstr(text));
end;

procedure Interp.CompileText(text: PUchar; len: System.SizeUint);
var
	excpt: Exception;
begin
	if hak_attachcciostdwithbcstr(self.handle, nil) <= -1 then begin
		excpt := self.FetchException('failed to attach ccio handler');
		raise excpt;
	end;

	if hak_beginfeed(self.handle, nil) <= -1 then begin
		excpt := self.FetchException('failed to begin feeding');
		hak_detachccio(self.handle);
		raise excpt;
	end;

	if hak_feeduchars(self.handle, text, len) <= -1 then begin
		excpt := self.FetchException('failed to feed text');
		hak_endfeed(self.handle);
		hak_detachccio(self.handle);
		raise excpt;
	end;

	if hak_endfeed(self.handle) <= -1 then begin
		excpt := self.FetchException('failed to end feeding');
		hak_detachccio(self.handle);
		raise excpt;
	end;

	hak_detachccio(self.handle);
end;


procedure Interp.Execute();
var
	excpt: Exception;
begin
	if hak_attachudiostdwithbcstr(self.handle, nil, nil) <= -1 then begin
		excpt := self.FetchException('failed to attach udio handlers');
		raise excpt;
	end;

	(* same order as bin/hak.c: install the ticker, then let this instance
	 * receive from it, and unwind in reverse *)
	hak_catch_termreq();
	(* set after the catch and cleared before the uncatch, as in bin/hak.c.
	 * the other order would leave a window in which a signal is handled by
	 * neither the vm nor the application handler. *)
	termreq_caught := 1;
	hak_start_ticker();
	hak_rcvtick(self.handle, 1);

	if hak_execute(self.handle) = nil then begin
		excpt := self.FetchException(''); (* no header message used to make the error format the same as bin/hak *)
		hak_rcvtick(self.handle, 0);
		hak_stop_ticker();
		termreq_caught := 0;
		hak_uncatch_termreq();
		hak_detachudio(self.handle);
		raise excpt;
	end;

	hak_rcvtick(self.handle, 0);
	hak_stop_ticker();
	termreq_caught := 0;
	hak_uncatch_termreq();
	hak_detachudio(self.handle);
end;

(* Abort() mirrors hak_abort(). it only stores into a field that the vm polls,
 * so it is safe to call from a signal handler. *)
procedure Interp.Abort();
begin
	hak_abort(self.handle);
end;

end. (* unit *)
