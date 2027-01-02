{
  This file is a part of the Open Source Synopse mORMot framework 2,
  licensed under a MPL/GPL/LGPL three license - see LICENSE.md

  Define a centralized set of conditional defines, included in all our
  framework units, and could be used also for your own private units.
}


(********************** User-Triggered Conditionals **********************)

{  Those conditionals below can be enabled in your project Options,
   to tune the compilation depending your setup or your project expectations. }

{.$define USEPACKAGES}
// define this if you compile the unit within a Delphi package
// - it will enable {$IMPORTEDDATA ON} ($G+) for all our units at once, as
// older Delphi compilers required it to access data from another package, e.g.
// "[DCC Error] E2201 Need imported data reference ($G) to access 'VarCopyProc'"
// - note: $G+ is the compiler default, and on Delphi 13.1 (compiler 37.0) this
// error is not affected by the switch any more, so defining this conditional
// has no observable effect on such a recent compiler
// - shall be set at the package options level, and left untouched by default
// - note: you should probably also set "Generate DCUs only" in Project Options
// -> Delphi Compiler -> Output C/C++ -> C/C++ output file generation

{.$define PUREMORMOT2}
// if defined, no mORMot 1.18 compatibility types nor functions would be enabled
// - by default, existing projects should (almost) compile with mORMot 2
// - you should eventually define this conditional to make a perfect code
// conversion to the new types and methods definitions

{.$define NEWRTTINOTUSED}
// if defined, the new RTTI (available since Delphi 2010) won't be linked to
// the executable: resulting file size will be much smaller, and mORMot won't
// be affected (unless you use the enhanced RTTI for record/dynamic array JSON
// serialization) - left undefined by default to ensure minimal impact

{.$define FPCUSEVERSIONINFO}
// link POSIX fileinfo/machoreader/elfreader units to call TFileVersion.Create()
// on any TFileName and not only the local executable resource

{.$define NOSETTHREADNAME}
// Delphi Wintel only: if defined, SetThreadName() would not raise the "thread
// name set" fake exception, and DebuggerBreak won't call the "int 3" opcode:
// could be set on issue when debugging your application in the Delphi IDE

{.$define NODIRECTTHREADMANAGER}
// on POSIX, omit direct GetThreadManager() API calls and just use RTL functions

{.$define NOEXCEPTIONINTERCEPT}
// if defined, exceptions shall not be intercepted nor logged

{.$define KEEP_STACKFRAMES}
// if defined, {$W-} won't be forced and stack frames will follow project options
// - useful mostly with FPC POSIX targets where unwinding info is not available
// - should NOT be defined for Delphi Win32 which has its own x86 asm
// - not set by default since has a measurable performance cost

{.$define NOCOMPRESSEDTABLE}
// disable compressed tables e.g. UU_COMPRESSED or BIGINT_PRIMES[] which may
// trigger some weak anti-virus heuristic

{.$define NOPATCHVMT}
// disable the vmtAutoTable slot runtime patch, replacing it with Rtti.FindType
// - is likely to be defined with the NOPATCHRTL conditional
// - could be used e.g. when in-memory executables can't be patched (e.g. on
// security constrained systems, or on OS without any mmap support)

{.$define NOPATCHRTL}
// if defined, FPC RTL won't be patched on x86_64 with optimized asm
// - is likely to be defined with the NOPATCHVMT conditional
// - you can enable it if you find out some compatibility problem

{$ifdef CPUX86}
  {.$define HASNOSSE2}
  // if defined, bypass SSE2 asm on i386 and fallback to pascal code or x87 asm
  // - SSE2 was introduced with Intel's Pentium 4 (2000) so we assume it
  // - Windows requires SSE2 since XP SP2, and FireFox/Chrome since 2017
  // - we keep this possibility for specific applications on deprecated HW
{$endif CPUX86}

{.$define NOSYNDBZEOS}
// make mormot.db.sql.zeos.pas a "void" unit - defined for FPC/Lazarus packages only

{.$define NOSYNDBIBX}
// make mormot.db.sql.ibx.pas a "void" unit - defined for FPC/Lazarus packages only

{.$define MONGO_OLDPROTOCOL}
// may be used with old MongoDB instances < 3.6 with no OP_MSG in Wire protocol

{.$define DISABLEAPPSQL}
// mormot.db.sql external DB won't be linked to the executable by mormot.app

{.$define DISABLEAPPNOSQL}
// Mongo DB client won't be linked to the executable by mormot.app

{.$define NOSSPIAUTH}
// disable Windows mormot.lib.sspi support in mormot.rest.client/server units

{.$define NOGSSAPIAUTH}
// disable POSIX mormot.lib.gsssapi support in mormot.rest.client/server units

{.$define NOKERBEROSCLIENT}
// disable SSPI/GSSAPI support in mormot.net.client.pas

{.$define NOPOINTEROFFSET}
// disable TOrmTable offsets on 64-bit for JSON > 2GB

{.$define NOTORMTABLELEN}
// disable TOrmTable internal fLen[] pre-computed table - slower but less memory

{.$define NOSQLITE3STATIC}
// disable static SQLite3 linking - to force use external dll/so library

{.$define NOLIBCSTATIC}
// disable bundled C static libraries on FPC

{.$define NOLIBDEFLATESTATIC}
// disable static libdeflate (keep zlib streaming support)

{.$define NOLIBQUICKJSSTATIC}
// disable static QuickJS linking

{.$define NOSQLITE3FPUSAVE}
// disable SetFpuFlags() calls during SQLite3 engine - may enhance performance

{.$define DEBUGSTORAGELOCK}
// could be defined to force verbose log of StorageLock/StorageUnLock

{.$define DEBUGSQLVIRTUALTABLE}
// could be defined to force verbose log of SQLite3 virtual table query planner costs

{.$define ONLYUSEHTTPSOCKET}
// is defined on POSIX but may be enabled on Windows if socket+SChannel is enough

{.$define OLDLIBC}
// use only oldest libc API, e.g. accept() instead of accept4()

{.$define OLDLINUXKERNEL}
// use only oldest Linux syscalls - as in FPC RTL

{.$define USE_OPENSSL}
// is defined on POSIX (with late binding) but may be enabled on Windows too

{.$define USELIBCURL}
// define cross-platform libcurl for https
// (when our native socket+OpenSSL/SChannel doesn't seem to be good enough)

{.$define LIBCURLMULTI}
// enable the more advanced "multi session" API functions of mormot.lib.curl
// see https://curl.haxx.se/libcurl/c/libcurl-multi.html interface

(********************** Conditionals **********************

 In mORMot code, we expect the following cross-compiler conditionals:

  common:
    UNICODE FPC_OR_UNICODE FPC_OR_DELPHIxxx USERECORDWITHMETHODS
    HASINLINE HASSAFEINLINE HASSAFEFPCINLINE HASINLINEFPC
    HASCODEPAGE HASVARUSTRING STRCNT32 DACNT32 HASDYNARRAYTYPE HASQWORD
    HASITERATORS HASIMPLICITOPERATOR HASDBFTWIDE HASDBFNEW
    HASTTHREADSTART HASTTHREADTERMINATESET HASINTERFACEASTOBJECT
    HASEXTRECORDRTTI HASSLOWMUL64 HASBITINTRINSICS
    HAS_UI HAS_UI_VCL_LCL HAS_UI_PDF
    CPU32 CPU64
    CPUINTEL CPUX86 CPUX64 CPUARM3264 CPUARM CPUAARCH64 CPUX86NOTPIC
    NOASMBLOCK KEEP_STACKFRAMES
    ASMINTEL ASMINTELNOTPIC ASMSSE2 ASMAESNI ASMARM ASMARM64 ASMINTELARM
    ASMX86 ASMX86NOTPIC ASMX64 ASMX64NOTPIC ASMX64AVX0 ASMX64AVX1
    ABIX86 ABIX64 ABIWINX64 ABISYSVX64 ABIA32 ABIA64 ABIWINA64 ABISYSVA64
    TSYNEXTENDED80 EXTENDEDTOSHORT_USESTR DOUBLETOSHORT_USEGRISU
    OSWINDOWS OSWINTEL OSWINX86 OSWINX64 OSWINARM
    OSPOSIX OSBSD OSDARWIN OSDARWINARM OSBSDDARWIN OSOPENBSD OSFREEBSD
    OSLINUX OSANDROID OSLINUXINTEL OSLINUXX64 OSLINUXX86
    OSLINUXANDROID OSANDROIDARM64 OSELF OSFUTEX
    PUREMORMOT2

  FPC only:
    FPC FPC_HAS_CONSTREF FPC_32 FPC_64 FPC_X86 FPC_CPUX64 FPC_PIC FPC_INTEL
    FPC_REQUIRES_PROPER_ALIGNMENT HASINLINEWINAPI HASDIRECTTYPEINFO
    FPCPOSIX FPCBSD FPCDARWIN FPCLINUX FPCANDROID
    FPC_X64MM

  Delphi only:
    ISDELPHI ISDELPHIUNICODE ISDELPHIxxx
    WINDELPHI WIN32DELPHI WIN64DELPHI WINTELDELPHI WINARMDELPHI DELPHIPOSIX

********************** Conditionals **********************)


{$ifdef FPC}

(********************** FPC Conditionals **********************)

  // -----------
  // -- global code generation conditionals

  {$ifndef FPC_DELPHI}
    {$MODE DELPHI} // e.g. for asm syntax - disabled for FPC 2.6 compatibility
  {$endif FPC_DELPHI}

  {$INLINE ON}
  {$MINENUMSIZE 1}
  {$PACKRECORDS DEFAULT} // force normal alignment
  {$PACKSET 1}
  {$PACKENUM 1}
  {$CODEPAGE UTF8} // otherwise unexpected behavior occurs in most cases
  {$OBJECTCHECKS OFF} // as expected e.g. when hooking classes

  {$define HASINLINE}
  {$define HASINLINEFPC}      // Delphi can't inline local constants
  {$define HASINLINEWINAPI}   // Delphi has troubles inlining Windows API calls
  {$define HASSAFEINLINE}     // Delphi 2007-2010 have troubles inlining
  {$define HASSAFEFPCINLINE}  // FPC 3.2.0 specific inlining troubles
  {$define NODELPHIASM}       // avoid e.g. low-level System.@LStrFromPCharLen
  {$define HASDYNARRAYTYPE}   // eltype2 field, used e.g. for T*ObjArray
  {$define HASQWORD}
  {$define HASBITINTRINSICS}  // e.g. BsfDWord()
  {$define HASITERATORS}
  {$define HASSAFEITERATORS}
  {$define HASIMPLICITOPERATOR}
  {$define HASDBFTWIDE}
  {$define HASTTHREADSTART}
  {$define HASTTHREADFINISHED}
  {$define HASINTERFACEASTOBJECT}
  {$define EXTENDEDTOSHORT_USESTR} // FloatToText uses str() in FPC
  {$define DOUBLETOSHORT_USEGRISU} // fast DoubleToAscii()
  {$define USERECORDWITHMETHODS}   // use "object" only for Delphi 7/2007
  {$define USERECORDWITHMETHODSSAFE}
  {$define FPC_OR_UNICODE}
  {$define FPC_OR_DELPHIXE4}       // circumvent Delphi < XE4 internal errors

  { warnings are defined below, after FPC versions identification }

  // -----------
  // -- identify FPC compiler revisions

  // $if FPC_FULLVERSION>20700 breaks Delphi 6-7 and SynProject :(
  {$ifdef VER2_7}
    {$define ISFPC27}
  {$endif VER2_7}
  {$ifdef VER3_0}
    {$define ISFPC27}
    {$define ISFPC30}
    {$define HASDIRECTTYPEINFO}
    // PTypeInfo would be stored with no pointer de-reference
    // => Delphi and newer FPC uses a pointer reference to ease exe linking
  {$endif VER3_0}
  {$ifdef VER3_1} // trunk before 3.2
    {$define ISFPC27}
    {$define ISFPC30}
    {.$define HASDIRECTTYPEINFO}
    // define this for trunk revisions older than June 2016 - see
    // http://wiki.freepascal.org/User_Changes_Trunk#RTTI_Binary_format_change
  {$endif VER3_1}
  {$ifdef VER3_1_1}
    {$define ISFPC32}
  {$endif VER3_1_1}
  {$ifdef VER3_2}
    {$define ISFPC27}
    {$define ISFPC30}
    {$define ISFPC32}
    {$define HASGETTYPEKIND}
    {$ifdef VER3_2_0}
      {$undef HASSAFEFPCINLINE} // synopse.info/forum/viewtopic.php?id=7259
    {$endif VER3_2_0}
    {$ifdef VER3_2_2}
      {$define HASTTHREADTERMINATESET} // introduced TThread.TerminatedSet
    {$endif VER3_2_2}
    {$ifdef VER3_2_3}
      {$define HASTTHREADTERMINATESET} // has TThread.TerminatedSet
      {$define HASDBFNEW} // ftOraTimeStamp,ftShortInt,ftLongWord,ftExtended
      // https://gitlab.com/freepascal.org/fpc/source/-/commit/254c175b9f7627c92
    {$endif VER3_2_3}
    {$ifdef VER3_2_4}
      {$define HASTTHREADTERMINATESET} // has TThread.TerminatedSet
      {$define HASDBFNEW}    // ftOraTimeStamp,ftShortInt,ftLongWord,ftExtended
      {$define HASDBFSINGLE} // ftSingle
    {$endif VER3_2_4}
  {$endif VER3_2}
  {$ifdef VER3_3} // trunk before 3.4
    {$define ISFPC27}
    {$define ISFPC30}
    {$define ISFPC32}
    {$define ISFPC33}
    {$define HASTTHREADTERMINATESET} // introduced TThread.TerminatedSet
    {$define HASEXTRECORDRTTI}       // latest trunk has extended record RTTI
    {$define HASDBFNEW} // ftOraTimeStamp,ftShortInt,ftLongWord,ftExtended
    // https://gitlab.com/freepascal.org/fpc/source/-/commit/d68ce429ab6d94c8ffb
  {$endif VER3_3}
  {$ifdef VER3_4}
    {$define ISFPC27}
    {$define ISFPC30}
    {$define ISFPC32}
    {$define ISFPC33}
    {$define ISFPC34}
    {$define FPC_PROVIDE_ATTR_TABLE} // introducing TTypeData.AttributeTable
    {$define STRCNT32}               // 32-bit TAnsiRec.Ref even on 64-bit CPU
    // see https://gitlab.com/freepascal.org/fpc/source/-/issues/38018
    {$define HASTTHREADTERMINATESET} // introduced TThread.TerminatedSet
    {$define HASEXTRECORDRTTI}       // extended record RTTI
    {$define HASDBFNEW}    // ftOraTimeStamp,ftShortInt,ftLongWord,ftExtended
    {$define HASDBFSINGLE} // ftSingle
    // https://gitlab.com/freepascal.org/fpc/source/-/commit/b907920ef392d6b3a2a
  {$endif VER3_4}
  {$if not defined(VER3_0) and not defined(VER3_2) and not defined(VER2)}
    {$define FPC_PROVIDE_ATTR_TABLE} // to be defined since SVN 42356-42411
    // on GetEnumNameRtti() error in mormot.core.os, undefine the above conditional
    // see https://lists.freepascal.org/pipermail/fpc-announce/2019-July/000612.html
    {$define STRCNT32} // new trunk feature: 32-bit TAnsiRec.Ref even on 64-bit CPU
  {$ifend}

  {$ifdef NEWRTTINOTUSED}
    {$undef HASEXTRECORDRTTI}  // explictly disabled
  {$else}
    {$ifdef HASEXTRECORDRTTI}
      //{$modeswitch advancedrecords} // not needed
      {$define FPC_EXTRECORDRTTI}
    {$endif HASEXTRECORDRTTI}
  {$endif NEWRTTINOTUSED}


  // -----------
  // -- identify Operating Systems

  // mainly OSWINDOWS or OSPOSIX (OSLINUX, OSBSD, OSDARWIN, OSANDROID)

  {$ifdef MSWINDOWS}
    // conditionals for Windows
    {$define OSWINDOWS}
    {$define FPCWINDOWS}
  {$else}
    {$define OSPOSIX} // a POSIX/BSD system
    {$define FPCPOSIX}
    {$ifdef BSD}
      // conditionals for Darwin and BSD family like OpenBSD/FreeBSD
      {$define SOCK_HAS_SINLEN}
      {$ifdef DARWIN}
        {$define OSDARWIN}
        {$define FPCDARWIN}
        {$ifdef CPUX86}
          {$define FPC_PIC}     // may have not be defined in compiler options
        {$endif CPUX86}
        {$define NOPATCHRTL}    // don't mess with asm stuff
        {$define DISABLE_SSE42} // circumvent clang asm bugs
      {$else}
        {$define OSBSD}         // OSX has some non-standard API calls
        {$define FPCBSD}
        {$ifdef OPENBSD}
          {$define OSOPENBSD}   // OSBDS = OSOPENBSD + OSFREEBSD
          {$ifdef CPUX86}
            {$define FPC_PIC}
          {$endif CPUX86}
          {$define NOPATCHVMT}  // the vmtAutoTable tricks seems to fail
        {$endif OPENBSD}
        {$ifdef FREEBSD}
          {$define OSFREEBSD}
        {$endif FREEBSD}
      {$endif DARWIN}
    {$else}
      {$ifdef LINUX}
        // conditionals for Linux
        {$define OSLINUX}       // e.g. to disable epoll API
        {$define FPCLINUX}
        {$define FPCLINUXANDROID}
      {$else}
        {$ifdef ANDROID}
          // conditionals for Android
          {$define OSANDROID}
          {$define FPCANDROID}
          {$define FPCLINUXANDROID}
          {$define NOPATCHRTL}  // don't mess with asm stuff
          {$ifdef CPUX86}
            {$define FPC_PIC}
          {$endif CPUX86}
        {$else}
        'Unsupported Operating System - yet'
        {$endif ANDROID}
      {$endif LINUX}
    {$endif BSD}
  {$endif MSWINDOWS}


  // -----------
  // -- identify CPU Architectures

  {$define FPC_SINGLEABI}      // only on i386 default ABI <> cdecl
  {$undef ASMAESNI}            // AES-NI is an Intel-specific feature
  {$ifndef CPUX64}
    {$undef FPC_X64MM}         // x86_64 only unit
  {$endif CPUX64}
  {$ifdef CPU64}
    // 64-bit Architecture
    {$define FPC_64}
    {$ifdef CPUX64}
      {$define FPC_INTEL}
      {$ASMMODE INTEL}         // as Delphi requires
      {$define CPUINTEL}
      {$define ASMINTEL}
      {$define ASMINTELARM}
      {$define ASMINTELARM64}
      {$define ASMX64}
      {$define FPC_CODEALIGN}  // we can use {$CODEALIGN LOOP=16} conditional
      {$define FPC_CPUX64}
      {$ifndef OSDARWIN}       // MachOS has troubles with our asm
        {$define ASMINTELNOTPIC}
        {$define ASMAESNI}     // mormot.crypt.core AES-NI rejected by Darwin asm
        {$define ASMX64NOTPIC} // supports asm with globals
        {$define ASMX64AVX0}   // basic AVX/AVX2 support (not Delphi prior XE7)
        {$define ASMX64AVX1}   // enhanced AVX/AVX2 support
        {$ifdef OSLINUX}
          {$define ASMX64LINUX} // some specifically tuned asm for FPC x64-linux
        {$endif OSLINUX}
        {.$define FPC_PICX64}
        // FPC_PIC seems always defined on Linux x86_64: define this to use GOT
        // in our custom asm when generating a .so library on such platform
      {$endif OSDARWIN}
    {$endif CPUX64}
    {$ifdef CPUAARCH64}
      {$define CPUARM3264}
      {$define FPC_CPUARM}     // circumvent bug e.g. about sets in registers
      {$define FPC_CPUAARCH64}
      {$define ASMARM}         // Locked*() in mormot.core.base.asmarm.inc
      {$define ASMARM64}
      {$define ASMINTELARM}
      {$define ASMINTELARM64}
      {$ifdef OSWINDOWS}       // aarch64-win64 compatibility
        {$undef FPC_SINGLEABI}
        {$define DISPINVOKE_NO_OLESTR} // avoid late binding _ := 'constant'
      {$endif OSWINDOWS}
    {$endif CPUAARCH64}
  {$else}
    // 32-bit Architecture
    {$define FPC_32}
    {$ifdef CPUX86}
      {$define FPC_INTEL}
      {$ASMMODE INTEL}         // as Delphi requires
      {$define ASMINTEL}
      {$define ASMINTELARM}
      {$define ASMINTELARM64}
      {$define ASMX86}
      {$define CPUINTEL}
      {.$define FPC_CODEALIGN} // no need of {$CODEALIGN LOOP=16} conditional
      {$define FPC_X86}
      {$ifndef FPC_PIC}        // MachOS/OpenBSD/Android require PIC on i386
        {$define ASMINTELNOTPIC}
        {$define CPUX86NOTPIC} // use "absolute" instead of local register
        {$define FPCX86NOTPIC}
        {$define ASMX86NOTPIC} // supports asm with globals
        {$define ASMAESNI}
      {$endif FPC_PIC}
      {$ifdef FPUSSE2}
        {$undef TSYNEXTENDED80}  // no "extended" if -dFPC_SSE2 was defined
      {$else}
        {$define TSYNEXTENDED80} // only 32-bit has a true x87 extended type
      {$endif FPUSSE2}
      {$undef FPC_SINGLEABI}   // on i386, cdecl <> register convention
    {$endif CPUX86}
    {$ifdef CPUARM}
      {$define CPUARM3264}
      {$define FPC_CPUARM}
      {$ifdef CPUARM_HAS_DMB}  // ARMv7+
        {$define ASMARM}       // Locked*() in mormot.core.base.asmarm.inc
        {$define ASMINTELARM}
      {$endif CPUARM_HAS_DMB}
    {$endif CPUARM}
    {$define STRCNT32}         // 32-bit TAnsiRec.Ref
    {$define DACNT32}          // 32-bit TDynArrayRec.refCnt
  {$endif CPU64}


  // -----------
  // -- compiler-specific code generation conditionals

  {$ifdef ISFPC32}
    // FPC has its own RTTI layout only since late 3.x
    {$define FPC_NEWRTTI}
    // when http://bugs.freepascal.org/view.php?id=26774 has been fixed
    {$define HASINTERFACERTTI}
    // generics support seems good in FPC 3.2+ but triggers linking issues
    {$define HASGENERICS}
    {$define ORMGENERICS}
    {$define FPCGENERICS}
  {$endif}
  // FPC generics (aka parameterized types) are available since 2.6
  {$define HASGENERICSSYNTAX}

  {$ifdef FPC_NEWRTTI}
    {$define ISDELPHI2010_OR_FPC_NEWRTTI}
  {$else}
    {$define DELPHI_OR_FPC_OLDRTTI}
    {$define FPC_OLDRTTI}
  {$endif}

  {$ifdef UNICODERTL}
    // an FPC Unicode RTL build (-dUNICODERTL) expects UnicodeString=string
    // units, exactly as every unit of that RTL declares for itself
    // see https://wiki.freepascal.org/Unicode_Support_in_Lazarus
    {$MODESWITCH UNICODESTRINGS}
  {$endif UNICODERTL}

  {$ifdef FPC_HAS_CPSTRING}
    // see http://wiki.freepascal.org/FPC_Unicode_support
    {$define HASCODEPAGE} // UNICODE means {$MODESWITCH UNICODESTRINGS}
  {$endif FPC_HAS_CPSTRING}

  {$ifdef ISFPC27}
    {$define ISFPC271}
    {$define HASVARUSTRING}
    {$define HASVARUSTRARG}
    // defined if the http://mantis.freepascal.org/view.php?id=26773 bug is fixed
    // you should use 2.7.1/trunk branch in revision 28995 from 2014-11-05T22:17:54
    // => this will change the TInvokeableVariantType.SetProperty() signature
    {$define FPC_VARIANTSETVAR}
  {$endif ISFPC27}

  {$if defined(FPC_USE_WIN32_SEH) or defined(FPC_USE_WIN64_SEH)}
    {.$define HASFASTTRYFINALLY}
    // FPC SEH is not fully efficient and generate some additional code/calls
  {$ifend}

  // note: you may remove all unexpected hints by setting in your project options
  // -vm11047,3187,3123,3124,4055,4079,4081,5023,5024,5027,5028,5036,5037,5057,5058,5059,5060,5066,5089,5090,5091,5092,5093,5094,6018,6058

  // disable some no-brainer warnings - let FPC align with Delphi in that matter
  {$WARN 4055 off} // conversion between ordinals and pointers
  {$WARN 5023 off} // unit not used
  {$WARN 5026 off} // parameter assigned never used
  {$WARN 5027 off} // local assigned variable never used
  {$WARN 5036 off} // uninitialized local variable 1
  {$WARN 5037 off} // uninitialized local variable 2
  {$WARN 5057 off} // uninitialized local variable 3
  {$WARN 5059 off} // function result variable does not seem to be initialized
  {$WARN 5066 off} // symbol is deprecated
  {$WARN 5089 off} // uninitialized managed variables 1
  {$WARN 5090 off} // uninitialized managed variables 2
  {$WARN 5091 off} // uninitialized managed variables 3
  {$WARN 5093 off} // function result variable of a managed uninitialized 1
  {$WARN 5094 off} // function result variable of a managed uninitialized 2
  {$WARN 6018 off} // unreachable code
  {$WARN 6058 off} // call to subroutine marked as inline is not inlined
  {$ifdef ISFPC33} // this warning appeared in FPC 3.3.1
    {$WARN 6060 off} // case statement does not handle all possible cases
  {$endif ISFPC33}

{$else FPC}

(********************** Delphi Conditionals **********************)

  {$ifndef CONDITIONALEXPRESSIONS}
  'Delphi 2-5 are not supported'
  {$endif CONDITIONALEXPRESSIONS}
  {$ifdef VER140}
  'Delphi 6 is not supported'
  {$endif VER140}

  // -----------
  // -- identify Operating Systems

  {$ifdef MSWINDOWS}

    {$define OSWINDOWS}

  {$else}
    // 'Delphi for MacOS/Linux/Mobile are not officially supported yet'
    // '-> we recommend using FPC for POSIX platforms'

    {$define OSPOSIX}
    {$define DELPHIPOSIX}
    {$ifdef MACOS}
      {$define OSDARWIN} // but not OSBSD
      {$define DELPHIDARWIN}
      {$define SOCK_HAS_SINLEN}
    {$endif MACOS}
    {$ifdef ANDROID}
      {$define OSANDROID}
    {$endif ANDROID}
    {$ifdef LINUX}
      {$define OSLINUX}
    {$endif LINUX}

    {$LEGACYIFEND ON} // hint seems to be emitted only on non-Windows targets

  {$endif MSWINDOWS}

// -----------
  // -- global code generation conditionals

  {$A+} // force normal alignment, as expected by our units

  {$ifdef USEPACKAGES}
    {$IMPORTEDDATA ON} // $G+ is needed when compiled within a Delphi package
  {$endif USEPACKAGES}

  {$ifdef UNICODE}
    {$define HASVARUSTRING}
    {$define HASCODEPAGE}
    {$define ISDELPHIUNICODE}       // FPC trunk has an UNICODE mode too
    {$define FPC_OR_UNICODE}
    {$define USERECORDWITHMETHODS}
    {$define HASGENERICSSYNTAX}     // Delphi 2009+ compiler has TArray<>
    { due to a bug in Delphi 2009+, we need to fake inheritance of record,
      since TDynArrayHashed = object(TDynArray) fails to initialize
      http://blog.synopse.info/post/2011/01/29/record-and-object-issue-in-Delphi-2010 }
    {$define UNDIRECTDYNARRAY}
    {$define HASTTHREADFINISHED}    // Delphi 2009 introduced TThread.Finished
    {$define HASRAISEEXCEPTOBJPROC} // Delphi 2009+ RaiseExceptObjProc() global
  {$else}
    {$define HASNOSTATICRTTI}        // Delphi 7/2007 has no TypeInfo(TGuid)
  {$endif UNICODE}

  {$define ISDELPHI}
  {$define NOPATCHRTL}        // FPC only patches
  {$undef FPC_X64MM}          // FPC only unit
  {$define DELPHI_OR_FPC_OLDRTTI}
  {$define HASINTERFACERTTI}  // interface RTTI (not oldest FPC)
  {$define HASFASTTRYFINALLY} // Delphi Win32/Win64 efficiently uses SEH
  {$define STRCNT32}          // 32-bit TStrRec.refCnt even on 64-bit CPU
  {$define DACNT32}           // 32-bit TDynArrayRec.refCnt even on 64-bit CPU

  {$warn UNSAFE_CODE OFF}     // Delphi for .Net does not exist any more!
  {$warn UNSAFE_TYPE OFF}
  {$warn UNSAFE_CAST OFF}
  {$warn DUPLICATE_CTOR_DTOR OFF} // avoid W1029 unneeded hints
  {$warn SYMBOL_PLATFORM OFF}
  {$warn SYMBOL_DEPRECATED OFF}   // for faVolumeID
  {$warn UNIT_PLATFORM OFF}

  // -----------
  // -- identify CPU Architectures

  {$if CompilerVersion >= 23.0} // = Delphi XE2
    // Delphi XE2 introduced Win64 as the first non i386 target
// https://docwiki.embarcadero.com/RADStudio/en/Conditional_compilation_(Delphi)
    {$ifdef CPUX86}
      {$define CPU32}
      {$define CPUINTEL}
      {$define ASMX86}
    {$endif CPUX86}
    {$ifdef CPUX64}
      {$define CPU64}
      {$define CPUINTEL}
      {$define ASMX64}
    {$endif CPUX64}
    {$undef CPUARM} // not the same meaning on Delphi and FPC/mORMot :(
    {$ifdef CPUARM32}
      {$define CPU32}
      {$define CPUARM3264}
      {$define CPUARM}
    {$endif CPUARM32}
    {$ifdef CPUARM64}
      {$define CPU64}
      {$define CPUARM3264}
      {$define CPUAARCH64}
      {$define CPUAARCH64DELPHI}
    {$endif CPUARM64}
    {$ifdef CPUINTEL}
      {$define ASMINTEL}
      {$define ASMINTELARM}
      {$define ASMINTELARM64}
    {$else}
      {$ifdef CPU64BITS}  // handle non INTEL/AMD Delphi targets
        {$define CPU64}
      {$else}
        {$define CPU32}
      {$endif CPU64BITS}
    {$endif CPUINTEL}
  {$else}
    // before Delphi XE2, all compilers are only x86
    {$define CPU32}
    {$define CPUINTEL}
    {$define CPUX86}
    {$define ASMINTEL}
    {$define ASMINTELARM}
    {$define ASMINTELARM64}
    {$define ASMX86}
  {$ifend}

  // -----------
  // -- identify Delphi compiler revisions

  {$if CompilerVersion >= 17}     // = Delphi 2005
    {$define ISDELPHI2005ANDUP}
    {$if CompilerVersion >= 18}
      {$define ISDELPHI2006ANDUP} // = Delphi 2006
      {$define HASNEWFILEAGE}
      {$define HASINLINE}
      {$define HASINLINEDELPHI}
      {$define HASREGION}
      {$define HASFASTMM4}
      // you can define this so that GetMemoryInfo/TSynMonitorMemory returns
      // low-level FastMM4 information
      {.$define WITH_FASTMM4STATS}
    {$ifend}
    {$ifdef VER180}               // = Delphi 2006
      {$define ISDELPHI20062007}  // to circumvent some specific bugs
    {$endif}
    {$ifdef VER185}               // = Delphi 2007
      {$define ISDELPHI20062007}
    {$endif}
    {$if CompilerVersion > 18}
      {$define ISDELPHI2007ANDUP} // = Delphi 2007 or newer
      {$define HASITERATORS}      // minimal buggy implementation
      {$define HASDBFTWIDE}       // ftWideMemo,ftFixedWideChar
    {$ifend}
    {$if CompilerVersion = 20}    // = Delphi 2009
      {$define ISDELPHI2009}      // to circumvent some specific bugs
      {$define ISDELPHI20092010}
      {$define HASQWORD}          // properly handle and inline UInt64
      {$define HASSAFEITERATORS}  // usable iterators
      {$define HASNOSTATICRTTI}   // has no TypeInfo(TGuid)
    {$ifend}
    {$if CompilerVersion = 21}    // = Delphi 2010
      {$define ISDELPHI20092010}  // to circumvent some specific bugs
    {$ifend}
    {$if CompilerVersion >= 21.0}
      {$define ISDELPHI2010}
      {$define USERECORDWITHMETHODSSAFE} // circumvent Delphi 2009 issue
      {$define HASDYNARRAYTYPE}      // eltype2 field, used e.g. for T*ObjArray
      {$define HASEXTRECORDRTTI}     // Delphi 2010 extended RTTI for records
      {$define HASIMPLICITOPERATOR}  // Delphi 2010+ "implicit operator" is ok
      {$define ISDELPHI2010_OR_FPC_NEWRTTI}
      {$define HASQWORD}          // properly handle and inline UInt64
      {$define HASTTHREADSTART}
      {$define HASINTERFACEASTOBJECT}
      {$define HASDBFNEW}     // ftOraTimeStamp,ftShortInt,ftLongWord,ftExtended
      {$define HASDBFSINGLE}  // ftSingle
      {$ifdef NEWRTTINOTUSED} // to reduce EXE size by disabling some RTTI
        {$WEAKLINKRTTI ON}
        {$RTTI EXPLICIT METHODS([]) PROPERTIES([]) FIELDS([])}
      {$endif NEWRTTINOTUSED}
    {$ifend}
    {$if CompilerVersion >= 22.0} // = Delphi XE
      {$define ISDELPHIXE}
      {$define HASGENERICS}       // somewhat unusable generics (?)
      {$define ORMGENERICS}
      {$define HASSAFEINLINE}     // Delphi 2007-2010 have troubles inlining :(
      {$define HASSAFEFPCINLINE}  // FPC specific inlining troubles
    {$ifend}
    {$if CompilerVersion >= 23.0} // = Delphi XE2
      {$define ISDELPHIXE2}
      // Delphi XE2 has some cross-platform features
      // e.g. {$ifdef NEEDVCLPREFIX}VCL.Graphics{$else}Graphics{$endif}
      {$define NEEDVCLPREFIX}
      {$define HASVARUSTRARG}
      {$define HASTTHREADTERMINATESET} // introduced TThread.TerminatedSet
    {$ifend}
    {$if CompilerVersion >= 24.0} // = Delphi XE3
      {$define ISDELPHIXE3}
      {$define ASMAESNI}
      {$define ASMALIGN}          // .align ### inline assembler directive
    {$ifend}
    {$if CompilerVersion >= 25.0} // = Delphi XE4
      {$define ISDELPHIXE4}
      {$define FPC_OR_DELPHIXE4}  // circumvent Internal Error: C2130 on XE3
    {$ifend}
    {$if CompilerVersion >= 26.0} // = Delphi XE5
      {$define ISDELPHIXE5}
      {$define PUBLISHRECORD}
      // if defined, will handle RTTI available only since Delphi XE5 for
      // record published properties
    {$ifend}
    {$if CompilerVersion >= 27.0} // = Delphi XE6
      {$define ISDELPHIXE6}
    {$ifend}
    {$if (CompilerVersion = 27.0) or
         (CompilerVersion = 28.0)} // = Delphi XE6 or XE7
      // avoid internal error G2515 or F2084 AV0044FF4E-R00000008-0
      {$undef HASGENERICS}
      {$undef ORMGENERICS}
    {$ifend}
    {$if CompilerVersion >= 28.0}
      {$define ISDELPHIXE7}
      {$ifdef CPUINTEL}
        {$ifdef CPU64}
          {$define ASMX64AVX0}     // e.g. XE4 SSE/AVX asm is buggy :(
        {$endif CPU64}
      {$endif CPUINTEL}
    {$ifend}
    {$if CompilerVersion >= 29.0} // = Delphi XE8
      {$define ISDELPHIXE8}
      {$define HASGETTYPEKIND}    // generics intrinsics are buggy before XE8
    {$ifend}
    {$if CompilerVersion >= 30.0} // = Delphi 10
      {$define ISDELPHI10}
      {$define ISDELPHI10_103}    // Delphi 10..10.3 inlinining issues
    {$ifend}
    {$if CompilerVersion >= 31.0} // = Delphi 10.1
      {$define ISDELPHI101}
      {$define ISDELPHI10_103}    // Delphi 10..10.3 inlinining issues
    {$ifend}
    {$if CompilerVersion >= 32.0} // = Delphi 10.2
      {$define ISDELPHI102}
      {$define ISDELPHI10_103}    // Delphi 10..10.3 inlinining issues
      {$ifdef CPUX64}
      {$ifdef VER320withoutAprilUpdate}
        // circumvent early Delphi 10.2 Tokyo Win64 compiler bug
        {$undef HASINLINE}
      {$endif}
      {$endif}
    {$ifend}
    {$if CompilerVersion >= 33.0} // = Delphi 10.3
      {$define ISDELPHI103}
      {$define ISDELPHI10_103}    // Delphi 10..10.3 inlinining issues
    {$ifend}
    {$if CompilerVersion >= 34.0} // = Delphi 10.4
      {$define ISDELPHI104}
      {$define HASCACHEDRESSTRING} // introducing LoadResStringFunc()
      {$define HASBITINTRINSICS}   // introducing CountTrailingZeros32()
    {$ifend}
    {$if CompilerVersion >= 35.0} // = Delphi 11.x Alexandria
      {$define ISDELPHI11}
      {$ifdef CPUX64}
        {$define ASMX64AVX1}      // enhanced AVX/AVX2 support
      {$endif CPUX64}
    {$ifend}
    {$if CompilerVersion >= 36.0} // = Delphi 12 Athens
      {$define ISDELPHI12}
    {$ifend}
    {$if CompilerVersion >= 37.0} // = Delphi 13 Florence
      {$define ISDELPHI13}
      {$define VER370inlinebug} // circumvent Delphi 13 bug
    {$ifend}
    {$if CompilerVersion >= 38.0} // = Delphi 14 Next
      {$define ISDELPHI14}
    {$ifend}
  {$else}
     {$define ISDELPHI7}
  {$ifend CompilerVersion >= 17}

  // -----------
  // -- compiler-specific code generation conditionals

  {$ifdef OSWINDOWS}
    {$define WINDELPHI}           // Delphi on Windows + Intel/AMD or ARM64
    {$ifdef CPUX86}
      {$define WIN32DELPHI}       // Delphi with Win32 inlined asm
      {$define ASMINTELNOTPIC}
      {$define ASMX86NOTPIC}      // supports asm with globals
      {$define CPUX86NOTPIC}      // use "absolute" instead of local register
      {$define TSYNEXTENDED80}    // only Win32 has a true x87 extended type
      {$define DISPINVOKEBYVALUE} // DispInvoke() expects varVariant by value
      {$define WINTELDELPHI}      // Delphi on Windows + Intel/AMD
    {$endif CPUX86}
    {$ifdef CPUX64}
      {$define ASMINTELNOTPIC}
      {$define ASMX64NOTPIC}      // supports asm with globals
      {$define WINTELDELPHI}      // Delphi on Windows + Intel/AMD
    {$endif CPUX64}
    {$ifdef CPU64}
      {$define WIN64DELPHI}       // Delphi with Win64 functions
    {$endif CPU64}
    {$ifdef CPUARM64}
      {$define WINARMDELPHI}
      {$define NOPATCHVMT}          // as with other Delphi LLVM targets
      {$define DISPINVOKE_APPLEA64} // TVarArgList is also a plain pointer here
    {$endif CPUARM64}
  {$else}
    {$define POSIXDELPHI}
    {$define NOASMBLOCK}             // no "asm" block support by LLVM compilers
    {$ifdef CPUX64}
      {$define DISPINVOKE_SYSVAMD64} // use SysV AMD64 va_list layout
    {$endif CPUX64}
    {$ifdef CPUARM64}
      {$ifdef MACOS}
        {$define DISPINVOKE_APPLEA64} // on Apple, TVarArgList is a plain pointer
      {$else}
        {$define DISPINVOKE_AAPCS64}  // use the AAPCS64 va_list layout
      {$endif MACOS}
    {$endif CPUARM64}
    {$ifdef CPUARM32}
      {$define DISPINVOKE_AAPCS32}    // TVarArgList is a plain pointer
    {$endif CPUARM32}
  {$endif OSWINDOWS}
  {$ifdef CPU32}
    {$define HASSLOWMUL64}  // Delphi 32-bit has slow 64-bit mul: favor shl
    {$ifdef CPUARM32} // no x87 there: extended = double
      {$define EXTENDEDTOSHORT_USESTR}
      {$define DOUBLETOSHORT_USEGRISU} // FloatToText() gives 15 digits
      {$define DELPHI_ARM32_UNALIGNED} // packed fields: no VLDR/LDRD fault
    {$endif CPUARM32}
  {$else}
    {$define EXTENDEDTOSHORT_USESTR} // FloatToText() slower in Delphi Win64
    {$ifdef CPUINTEL}
      {$define DOUBLETOSHORT_USEGRISU} // fast DoubleToAscii() - using BSRQWord
    {$endif CPUINTEL}
    {$ifdef CPUAARCH64DELPHI}
      {$define DOUBLETOSHORT_USEGRISU} // str() gives 15 digits and E-0019
    {$endif CPUAARCH64DELPHI}
  {$endif CPU32}

{$endif FPC}


(********************** Shared Conditionals **********************)

// -----------
// -- mORMot specific conditionals

  {$define MORMOT_TRUNK} // this is not a "stable" release point

  {$define MORMOT22}  // defined since mORMot 2.2 stable
  {$define MORMOT23}  // defined since mORMot 2.3 stable
  {$define MORMOT24}  // defined since mORMot 2.4 stable
  {.$define MORMOT25} // defined since mORMot 2.5 stable

// -----------
// -- about pascal code expectations
// DO NOT CHANGE ANYTHING BELOW: our code REQUIRES those values to work properly

  {$H+} // we use long strings
  {$R-} // disable Range checking in our code
  {$S-} // disable Stack checking in our code
  {$X+} // expect extended syntax
  {$Q-} // disable overflow checking in our code
  {$B-} // expect short circuit boolean
  {$V-} // disable Var-String Checking
  {$T-} // Typed @ operator
  {$Z1} // enumerators stored as byte by default
  {$P+} // Open string params
  {$ifndef KEEP_STACKFRAMES}
  {$W-} // disable stack frame generation
  {$endif KEEP_STACKFRAMES}

  {$ifdef DEBUG}
    {$assertions on}   // assert() may be disabled, e.g. on FPC
  {$endif DEBUG}

  // -----------
  // -- Assembly Code specific conditionals

  // ABI* conditionals as needed e.g. by mormot.core.interfaces
  {$undef ASMSSE2}
  {$ifdef CPUINTEL}
    {$ifdef CPUX86}
      {$define ABIINTEL}
      {$define ABIX86}    // with register convention (not stdcall nor c)
      {$ifndef HASNOSSE2} // conditional to compile for oldest CPUs
        {$define ASMSSE2}
      {$endif HASNOSSE2}
    {$endif CPUX86}
    {$ifdef CPUX64}
      {$define ABIINTEL}
      {$define ABIX64}
      {$ifdef OSPOSIX}
        {$define ABISYSVX64}
      {$endif OSPOSIX}
      {$ifdef OSWINDOWS}
        {$define ABIWINX64}
      {$endif OSWINDOWS}
      {$define ASMSSE2} // x86_64 has SSE2
    {$endif CPUX64}
  {$else}
    {$undef ASMAESNI}   // set from the Delphi version, but Intel only
  {$endif CPUINTEL}
  {$ifdef CPUARM3264}
    {$ifdef CPUARM}
      {$define ABIARM}
      {$define ABIA32}
    {$endif CPUARM}
    {$ifdef CPUAARCH64}
      {$define ABIARM}
      {$define ABIA64}
      {$ifdef OSPOSIX}
        {$define ABISYSVA64}
      {$endif OSPOSIX}
      {$ifdef FPCLINUXANDROID}
        {$define ARMV8STATIC}  // link static\aarch64-linux\armv8.o
      {$endif FPCLINUXANDROID}
      {$if defined(FPCDARWIN) and not defined(IOS) and not defined(IPHONESIM)}
        {$define ARMV8STATIC}  // link static\aarch64-darwin\armv8.o
      {$ifend}
      {$ifdef OSWINDOWS}
        {$define ABIWINA64}    // win64-aarch64 target
        {$define NOLIBCSTATIC} // ease linking until stabilized
        {$define ARMV8STATIC}  // link static\aarch64-win64\armv8.o
      {$endif OSWINDOWS}
    {$endif CPUAARCH64}
  {$endif CPUARM3264}

  // trigger pure pascal compilation, e.g. for Delphi LLVM or RISC-V CPUs
  {$ifdef NOASMBLOCK}
    {$undef ASMINTEL}
    {$undef ASMINTELNOTPIC}
    {$undef ASMARM}
    {$undef ASMARM64}
    {$undef ASMINTELARM}
    {$undef ASMINTELARM64}
    {$undef ASMSSE2}
    {$undef ASMAESNI}
    {$undef ASMX86}
    {$undef ASMX86NOTPIC}
    {$undef ASMX64}
    {$undef ASMX64NOTPIC}
    {$undef ASMX64AVX0}
    {$undef ASMX64AVX1}
    {$undef ASMX64LINUX}
    {$undef CPUARM3264}
    {$undef CPUARM}
    {$undef CPUAARCH64}
    {$undef FPC_CPUARM}
    {$undef FPC_X86}
    {$undef FPC_CPUX64}
    {$undef FPC_PICX64}
    {$undef FPC_CPUAARCH64}
    // the vmtAutoTable tricks seems to fail - TODO: check again
    {$define NOPATCHVMT}
    // no static libc linking
    {$define NOLIBCSTATIC}
  {$endif NOASMBLOCK}

// -----------
// -- Operating Systems specific conditionals (e.g. define expected ABI)

{$ifdef OSWINDOWS}
  {$ifdef ABIINTEL}
    {$define OSWINTEL}
    {$ifdef CPUX86}
      {$define OSWINX86}
    {$endif CPUX86}
    {$ifdef CPUX64}
      {$define OSWINX64}
    {$endif CPUX64}
  {$endif ABIINTEL}
  {$ifdef ABIARM}
    {$define OSWINARM}
  {$endif ABIARM}
  {$define THREADID32}    // TThreadID always 32-bit DWORD on all Windows archs
  {$define OSFUTEX}       // WaitForValue() futex-like API appeared with Win8
{$else}
  {$ifdef CPU32}
    {$define THREADID32}  // TThreadID is 32-bit on 32-bit POSIX systems
  {$endif CPU32}
  {$ifdef OSLINUX}
    {$define OSLINUXANDROID}
    {$define HAS_IP_PKTINFO}  // SetPacketInfo/RecvFromIf/SendToIf support
    {$define OSELF}
    {$ifdef FPC}
      {$define OSFUTEX}       // direct futex syscall on FPC Linux
    {$endif FPC}
    {$ifdef ABIX86}
      {$define OSLINUXINTEL}
      {$define OSLINUXX86}
    {$endif ABIX86}
    {$ifdef ABIX64}
      {$define OSLINUXINTEL}
      {$define OSLINUXX64}
    {$endif ABIX64}
    {$ifdef CPU32}
      {$define OSLINUX32}
    {$endif CPU32}
    {$ifdef CPU64}
      {$define OSLINUX64}
    {$endif CPU64}
  {$endif OSLINUX}
  {$ifdef OSANDROID}
    {$define OSLINUXANDROID}
    {$define OSELF}
    {.$define OSFUTEX}        // untested
    {$ifdef ABIA64}
      {$define OSANDROIDARM64}
    {$endif ABIA64}
  {$endif OSANDROID}
  {$ifdef OSDARWIN}
    {$define OSBSDDARWIN}     // OSBSDDARWIN = OSBSD or OSDARWIN
    {$define HAS_IP_PKTINFO}  // SetPacketInfo/RecvFromIf/SendToIf support
    {$ifndef CPUINTEL}
      // Apple ARM64 uses natural stack argument alignment
      {$define OSDARWINARM}
    {$endif CPUINTEL}
  {$endif OSDARWIN}
  {$ifdef OSBSD}
    {$define OSBSDDARWIN}     // OSBSDDARWIN = OSBSD or OSDARWIN
    {$define OSELF}           // OSX has its own macho executable format
    {$ifdef OSNETBSD}         // other BSD (especially OpenBSD) are too diverse
      {$define HAS_IP_PKTINFO}
    {$endif OSNETBSD}
  {$endif OSBSD}
{$endif OSWINDOW}

// -----------
// -- CPU specific conditionals

{$ifdef CPU32}
  {$define NOPOINTEROFFSET} // 32-bit CPU will always store pointers
{$endif CPU32}
{$ifdef ASMINTEL}
  {$define HASCPUFEATURES}  // TIntelCpuFeatures requires inlined asm
{$endif ASMINTEL}
{$ifdef CPUARM3264}
  {$define HASCPUFEATURES}  // CpuFeatures: TArmHwCaps
{$endif CPUARM3264}

  // -----------
  // -- Libraries linking

  // some static linked files are to be downloaded from
  // https://github.com/synopse/mORMot2/releases

{$ifdef FPC}
  // mORMot 2.5: all four archives are supplied for these 17 targets
  {$undef MORMOT_FPC_STATIC}
  {$ifndef NOLIBCSTATIC}
    {$ifdef CPUINTEL}
      // i386/x86_64: Windows, Linux, Android, FreeBSD, OpenBSD and Darwin
      {$if defined(OSWINDOWS) or defined(OSLINUXANDROID) or
           defined(OSFREEBSD) or defined(OSOPENBSD) or defined(OSDARWIN)}
        {$define MORMOT_FPC_STATIC}
      {$ifend}
    {$endif CPUINTEL}
    {$ifdef CPUARM3264}
      // arm/aarch64: Linux and Android
      {$ifdef OSLINUXANDROID}
        {$define MORMOT_FPC_STATIC}
      {$endif OSLINUXANDROID}
      // aarch64: Darwin
      {$ifdef OSDARWINARM}
        {$define MORMOT_FPC_STATIC}
      {$endif OSDARWINARM}
    {$endif CPUARM3264}
  {$endif NOLIBCSTATIC}
  {$ifdef MORMOT_FPC_STATIC}
    {$define LIBDEFLATESTATIC}
    {$define LIBQUICKJSSTATIC}
  {$else}
    {$ifndef OSWINARM}
      {$define NOSQLITE3STATIC} // we have aarch64-win64\sqlite3-winarm.o
    {$endif}
    {$define NOLIBDEFLATESTATIC}
    {$define NOLIBQUICKJSSTATIC}
  {$endif MORMOT_FPC_STATIC}
  {$define LIZARD_EXTERNALONLY}
  {$if (defined(OSLINUX) and (defined(CPUINTEL) or defined(CPUAARCH64))) or
       defined(OSWINTEL)}
    // Lizard static validated only for Linux intel+arm64 and Windows intel
    {$undef LIZARD_EXTERNALONLY}
  {$ifend}
  {$ifdef OSBSD}
    // FreeBSD and OpenBSD fail to cross-compile QuickJS: stabilize first
    {$define NOLIBQUICKJSSTATIC}
  {$endif OSBSD}
{$else}
  {$define LIZARD_EXTERNALONLY}
  {$if defined(OSWINTEL) and not defined(NOLIBCSTATIC)}
    // Delphi Win32/Win64: all four static objects generated by objconv
    {$define LIBDEFLATESTATIC}
    {$define LIBQUICKJSSTATIC}
  {$else}
    // we provide our ARM64EC, Android ARM64 and Linux x64 statics for Delphi
    {$if not defined(OSWINARM) and not defined(OSANDROIDARM64) and
         not defined(OSLINUXX64)}
      {$define NOSQLITE3STATIC}
    {$ifend}
    {$ifdef OSLINUXX64}
      {$define LIBDEFLATESTATIC}
      {$define LIBQUICKJSSTATIC}
    {$else}
      {$define NOLIBDEFLATESTATIC}
      {$define NOLIBQUICKJSSTATIC}
    {$endif OSLINUXX64}
  {$ifend}
{$endif FPC}

// explicit project-level opt-outs take precedence over supported targets
{$ifdef NOLIBDEFLATESTATIC}
  {$undef LIBDEFLATESTATIC}
{$endif NOLIBDEFLATESTATIC}
{$ifdef NOLIBQUICKJSSTATIC}
  {$undef LIBQUICKJSSTATIC}
{$endif NOLIBQUICKJSSTATIC}

{$ifdef OSWINDOWS}
  // on Windows: enable Microsoft AES Cryptographic Provider (XP SP3 and up)
  // - even if those AES engines are slower and closed source (so should better
  // be avoided), we use it for TAesPrng.GetEntropy, as it can't hurt
  {$define USE_PROV_RSA_AES}
  // define at your own risk, praying you have the good libraries ;)
  {$define USE_OPENSSL}
{$else}
  {$ifndef OSANDROID}
    // try OpenSSL on POSIX systems where likely to be unique and maintained
    {$define USE_OPENSSL}
  {$endif OSANDROID}
{$endif OSWINDOWS}
{$ifdef FORCE_OPENSSL}
  {$define USE_OPENSSL} // if you think you are a lucky enough guy
{$endif FORCE_OPENSSL}
{$ifdef DISABLE_OPENSSL} // global conditional
  {$undef USE_OPENSSL}
  {$undef FORCE_OPENSSL}
{$endif DISABLE_OPENSSL}


// -----------
// -- Per-platform Client-Server abilities

{$ifdef OSWINDOWS}

  {$ifndef ONLYUSEHTTPSOCKET}
    {$define USEWININET}      // publish TWinINet/TWinHttp/TWinHttpAPI classes
    {$define USEHTTPSYS}      // enable http.sys kernel-mode Web server
  {$endif ONLYUSEHTTPSOCKET}

  {$define USE_WINIOCP}     // I/O completion ports API is fine under Windows
  // (as used by mormot.core.threads and mormot.net.async)
  // (under Linux/POSIX, we fallback to a classical event-driven pool)
  {$define USE_THREADWINIOCP} // IOCP is needed by the WebSocketsAPI thread pool

  {$ifndef NOSSPIAUTH}        // from mormot.lib.sspi
    {$define DOMAINRESTAUTH}  // enable SSPI in mormot.rest.client/server
  {$endif NOSSPIAUTH}

{$endif OSWINDOWS}

{$ifdef OSPOSIX}

  {$define ONLYUSEHTTPSOCKET} // efficient cross-platform Socket + OpenSSL API
  {$undef USE_WINIOCP}        // disable any Windows-specific code
  {$undef USE_THREADWINIOCP}

  {$ifdef OSANDROID}

    // for Android, consider using https://github.com/gcesarmza/curl-android-ios
    // static libraries and force USELIBCURL in the project conditionals
    {$ifdef CPUARM3264}
      {$define LIBCURLSTATIC}
    {$endif CPUARM3264}

    {$ifdef CPUARM}
      // fpcupdeluxe only publishes the deprecated Android_ARMEL_API_18.zip NDK
      {$undef LIBQUICKJSSTATIC}
      {$undef LIBCURLSTATIC}
      {$undef USELIBCURL}
    {$endif CPUARM}

    {$ifndef FPC}
      {$ifndef USELIBCURL}
        {$ifndef NODELPHINETHTTP}    // HTTPS via the TLS stack of the OS
          {$define USEDELPHINETHTTP} // see TDelphiNetHttp in mormot.net.client
        {$endif NODELPHINETHTTP}
      {$endif USELIBCURL}
    {$endif FPC}

  {$else}

    {$ifdef IOS}
      {$ifndef FPC}
        // Delphi iOS ships neither libcurl nor libgss: use the OS TLS stack
        {$ifndef USELIBCURL}
          {$ifndef NODELPHINETHTTP}
            {$define USEDELPHINETHTTP} // see TDelphiNetHttp in mormot.net.client
          {$endif NODELPHINETHTTP}
        {$endif USELIBCURL}
        {$define NOGSSAPIAUTH}
      {$endif FPC}
    {$endif IOS}

    {$ifndef USE_OPENSSL}       // if OpenSSL is not available on this platform
      {$ifndef USEDELPHINETHTTP}
        {$define USELIBCURL}    // try cross-platform libcurl for https
      {$endif USEDELPHINETHTTP}
    {$endif USE_OPENSSL}

    {$ifndef NOGSSAPIAUTH}      // mormot.lib.gssapi is not Android compatible
      {$define DOMAINRESTAUTH}  // enable libgss in mormot.rest.client/server
    {$endif NOGSSAPIAUTH}

  {$endif OSANDROID}

{$endif OSPOSIX}

{$if defined(USEWININET) or defined(USELIBCURL) or defined(USEDELPHINETHTTP)}
  {$define USEHTTPREQUEST}
{$ifend}


// -----------
// -- Per-platform UI abilities

// you can define the following at project/package level
{.$define NO_UI}     // disable whole UI path e.g. in mormot2tests
{.$define NO_UI_VCL} // disable VCL usage on Delphi e.g. for pure FMX
{.$define NO_UI_PDF} // disable mormot.ui.pdf unit

{$undef HAS_UI}
{$undef HAS_UI_VCL_LCL}
{$ifndef NO_UI}
  {$define HAS_UI}
  {$ifdef FPC}
    {$define HAS_UI_LCL}
    {$define HAS_UI_VCL_LCL}
  {$else}
    {$ifndef NO_UI_VCL}
      {$define HAS_UI_VCL_LCL}
    {$endif NO_UI_VCL}
  {$endif FPC}
{$endif NO_UI}

// mormot.ui.pdf is available with the Delphi VCL or FPC/Lazarus LCL on Windows
{$undef HAS_UI_PDF}
{$ifdef OSWINDOWS}
  {$ifdef HAS_UI_VCL_LCL}
    {$define HAS_UI_PDF}
  {$endif HAS_UI_VCL_LCL}
{$endif OSWINDOWS}
{$ifdef NO_UI_PDF}
  {$undef HAS_UI_PDF}
{$endif NO_UI_PDF}


