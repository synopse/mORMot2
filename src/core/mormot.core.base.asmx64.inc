{
  This file is a part of the Open Source Synopse mORMot framework 2,
  licensed under a MPL/GPL/LGPL three license - see LICENSE.md

   x86_64 assembly used by mormot.core.base.pas
}

{$ifdef FPC}
  // disabled some FPC paranoid warnings
  {$WARN 7119 off : Exported/global symbols should be accessed via the GOT }
  // REL works in fact when accessing global variables defined within this unit
  {$WARN 7121 off : Check size of memory operand "$1: memory-operand-size is $2 bits, but expected [$3 bits]" }
  {$WARN 7122 off : Check size of memory operand "$1: memory-operand-size is $2 bits, but expected [$3 bits + $4 byte offset]" }
  {$WARN 7123 off : Check "$1: offset of memory operand is negative "$2 byte" }
{$endif FPC}

{$ifdef ASMX64NOTPIC}

{$ifndef FPC_PICX64} // MoveFast/FillCharFast use non-PIC compatible @jmptab

{
  FillCharFast/MoveFast implementation notes:
  - assume ERMSB is available (cpuid flag may not be propagated within VMs)
  - use branchless sub-functions for smallest buffers, then SSE2 up to 255 bytes
  - use "rep movsb" for 256..512K input (should work on all CPUs, even oldest)
  - don't use backward "std rep movsb" since it is not involved by ERMBS (slow)
  - use non-temporal SSE2 or AVX loop >= 512KB (to not pollute the CPU cache)
  - will check X64CpuFeatures global to adjust the algorithm if cpuAVX is set
  - our @jmptab trick is not PIC-compatible so we fallback to the RTL there
  - regarding benchmark, run TTestLowLevelCommon.CustomRTL on x86_64
   -> FillCharFast/MoveFast seems faster, especially for small lengths (strings)
   -> Delphi RTL is slower than FPC's, and it does not support AVX assembly yet
   -> about the weird "byte ptr [X64CpuFeatures wrt..gotpcrel]" syntax, see
      http://www.tortall.net/projects/yasm/manual/html/objfmt-elf64.html
}

const
  // non-temporal writes should bypass the cache when the size is bigger than
  // half the size of the largest level cache = 512KB, assuming a low 1MB cache
  // - today CPUs could have 144MB of (3D) cache (!) so we favor a fixed value
  // and rely on the CPU hardware cache prefetch when accessing the data
  NONTEMPORALSIZE = 512 * 1024;

  {$ifdef NO_ERMS}
    {$undef WITH_ERMS}
  {$else}
    {$define WITH_ERMS}
    // we enable forward rep movsb/stosb over SSE2MAXSIZE=256 bytes on x86_64
    // and we don't try to detect it because CPUID is unset in some VMs
  {$endif NO_ERMS}

  // minimum size triggering ASMX64AVX1 or WITH_ERMS optimized asm
  // - pre-ERMS expects at least 144/256 bytes, IvyBridge+ with ERMS is good
  // from 64 - copy_user_enhanced_fast_string() in recent Linux kernel uses 64
  // see https://stackoverflow.com/a/43837564/458259 for explanations and timing
  // - see also mormot.core.fpcx64mm.pas as reference
  SSE2MAXSIZE = 256;

procedure MoveFast(const src; var dst; cnt: PtrInt);
{$ifdef FPC}nostackframe; assembler;
asm {$else} asm .noframe {$endif} // rcx/rdi=src rdx/rsi=dst r8/rdx=cnt
        mov     rax, cnt             // rax=r8/rdx=cnt
        lea     r10, [rip + @jmptab] // 0..16 dedicated sub-functions (non-PIC)
        sub     rax, 16
        ja      @up16                // >16 or <0
        {$ifdef ABIWINX64}    // circumvent FPC asm bug and adapt to xmm ABI
        jmp     qword ptr [r10 + r8 * 8]
@up16:  // >16 or <0
        jng     @z  // <0
        movups  xmm0, oword ptr [src + rax]    // last 16   = xmm0
        movups  xmm1, oword ptr [src]          // first 16  = xmm1
        cmp     rax, 96 - 16
        {$else}
        jmp     qword ptr [r10 + rdx * 8]
@neg:   ret
@up16:  // >16 or <0
        jng     @neg  // <0
        mov     r8, rdx
        movups  xmm0, oword ptr [src + rax]    // last 16   = xmm0
        movups  xmm1, oword ptr [src]          // first 16  = xmm1
        cmp     rdx, 144  // more volatile xmm registers on SystemV ABI
        {$endif ABIWINX64}
        ja      @lrg         // >96/144
        // cnt = 17..96/144
        cmp     al, $10
        jbe     @sml10
        movups  xmm2, oword ptr [src + $10]    // second 16
        cmp     al, $20
        jbe     @sml20
        movups  xmm3, oword ptr [src + $20]    // third 16
        cmp     al, $30
        jbe     @sml30
        movups  xmm4, oword ptr [src + $30]    // fourth 16
        cmp     al, $40
        jbe     @sml40
        movups  xmm5, oword ptr [src + $40]    // fifth 16
        // xmm0..xmm5 are volatile on both Win64 and SystemV ABI
        // xmm6 and up are also volatile on SystemV ABI so allow more bytes
        {$ifdef ABISYSVX64}
        cmp     al, $50
        jbe     @sml50
        movups  xmm6, oword ptr [src + $50]
        cmp     al, $60
        jbe     @sml60
        movups  xmm7, oword ptr [src + $60]
        cmp     al, $70
        jbe     @sml70
        movups  xmm8, oword ptr [src + $70]
        // more registers increases code size ([dst+$80]) so are not used
        movups  oword ptr [dst + $70], xmm8
@sml70: movups  oword ptr [dst + $60], xmm7
@sml60: movups  oword ptr [dst + $50], xmm6
@sml50: {$endif ABISYSVX64}
        movups  oword ptr [dst + $40], xmm5    // fifth 16
@sml40: movups  oword ptr [dst + $30], xmm4    // fourth 16
@sml30: movups  oword ptr [dst + $20], xmm3    // third 16
@sml20: movups  oword ptr [dst + $10], xmm2    // second 16
@sml10: movups  oword ptr [dst],       xmm1    // first 16
        movups  oword ptr [dst + rax], xmm0    // last 16 (may be overlapping)
@z:     ret
@lrg:   // cnt > 96/144 or cnt < 0
        mov     r11d, NONTEMPORALSIZE
        mov     r10, dst
        add     rax, 16       // restore rax=cnt as expected below
        jl      @z            // cnt < 0
        sub     r10, src
        jz      @z            // src=dst
        cmp     r10, cnt      // move backwards if unsigned(dst-src) < cnt
        jb      @lrgbwd
        // forward ERMSB/SSE2/AVX move for cnt > 96/144 bytes
        mov     r9, dst       // dst will be 16/32 bytes aligned for writes
        {$ifdef WITH_ERMS}
        {$ifdef ABIWINX64}   // 145 bytes seems good enough for ERMSB on a server
        cmp     rax, SSE2MAXSIZE
        jb      @fsse2      // 97..255 bytes may be not enough for ERMSB nor AVX
        {$endif ABIWINX64}
        cmp     rax, r11
        jae     @lrgfwd       // non-temporal move > 512KB is better than ERMSB
        // 256/145..512K could use the "rep movsb" ERMSB pattern on all CPUs
        cld
        {$ifdef ABIWINX64}
        push    rsi
        push    rdi
        mov     rsi, src
        mov     rdi, dst
        mov     rcx, r8
        rep movsb
        pop     rdi
        pop     rsi
        {$else}
        xchg    rsi, rdi // dst=rsi and src=rdi -> swap
        mov     rcx, r8
        rep movsb
        {$endif ABIWINX64}
        ret
        {$else}
        jmp     @lrgfwd
        {$endif WITH_ERMS}
        {$ifdef ASMX64AVX1} // limited AVX asm on Delphi 11
@lrgbwd:// backward SSE2/AVX move
        cmp     rax, SSE2MAXSIZE
        jb      @bsse2 // 97/129..255 bytes is not worth AVX context transition
        {$ifdef FPC_PICX64} // not working yet due to @jmptab relocation
        test    byte ptr [X64CpuFeatures wrt..gotpcrel], 1 shl cpuAVX
        {$else}
        test    byte ptr [rip + X64CpuFeatures], 1 shl cpuAVX
        {$endif FPC_PICX64}
        jz      @bsse2
        jmp     @bavx
@lrgfwd:// forward SSE2/AVX move
        {$ifdef FPC_PICX64} // not working yet due to @jmptab relocation
        test    byte ptr [X64CpuFeatures wrt..gotpcrel], 1 shl cpuAVX
        {$else}
        test    byte ptr [rip + X64CpuFeatures], 1 shl cpuAVX
        {$endif FPC_PICX64}
        jnz     @favx
        {$else}
@lrgfwd:{$endif ASMX64AVX1}
@fsse2: // forward SSE2 move
        lea     src, [src + rax - 16]
        lea     rax, [rax + dst - 16]
        mov     r10, rax
        neg     rax
        and     dst, -16                     // 16-byte aligned writes
        lea     rax, [rax + dst + 16]
        cmp     r8, r11
        jb      @fwd                         // bypass cache for cnt>512KB
        jmp     @fwdnt
        // backward SSE2/AVX move for cnt > 96/144 bytes
        // note: ERMSB is not available on "std rep move" which is slower
        {$ifndef ASMX64AVX1}
@lrgbwd:{$endif ASMX64AVX1}
@bsse2: // backward SSE2 move
        sub     rax, 16
        mov     r9, rax
        add     rax, dst
        and     rax, -16                     // 16-byte aligned writes
        sub     rax, dst
        cmp     r8, r11
        jae     @bwdnt                       // bypass cache for cnt>512KB
        jmp     @bwd
        {$ifdef ASMX64AVX1}
@bavx:  // backward AVX move
        sub     rax, 32
        mov     r9, rax
        vmovups ymm2, yword ptr [src + rax]  // last 32
        vmovups ymm1, yword ptr [src]        // first 32
        add     rax, dst
        and     rax, -32                     // 32-byte aligned writes
        sub     rax, dst
        cmp     r8, r11
        jae     @bavxn                       // bypass cache for cnt>512KB
        jmp     @bavxr
@favx:  // forward AVX move
        vmovups ymm2, yword ptr [src]        // first 32
        lea     src, [src + rax - 32]
        lea     dst, [dst + rax - 32]
        vmovups ymm1, yword ptr [src]        // last 32
        neg     rax
        add     rax, dst
        and     rax, -32                     // 32-byte aligned writes
        sub     rax, dst
        add     rax, 64
        cmp     r8, r11
        jb      @favxr                       // bypass cache for cnt>512KB
        jmp     @favxn
        // forward temporal AVX loop
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@favxr: vmovups ymm0, yword ptr [src + rax]
        vmovaps yword ptr [dst + rax], ymm0  // most CPUs have one store unit
        add     rax, 32
        jl      @favxr
@favxe: vmovups yword ptr [dst], ymm1        // last 32
        vmovups yword ptr [r9], ymm2         // first 32
// https://software.intel.com/en-us/articles/avoiding-avx-sse-transition-penalties
        vzeroupper
        ret
        // forward non-temporal AVX loop
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@favxn: vmovups ymm0, yword ptr [src + rax]
        // circumvent FPC inline asm bug with vmovntps [dst + rax], ymm0
        {$ifdef ABIWINX64}
        vmovntps [rdx + rax], ymm0           // rdx=dst on Win64
        {$else}
        vmovntps [rsi + rax], ymm0           // rsi=dst on POSIX
        {$endif ABIWINX64}
        add     rax, 32
        jl      @favxn
        sfence
        jmp     @favxe
        {$endif ASMX64AVX1}
        // forward temporal SSE2 loop
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@fwd:   movups  xmm2, oword ptr [src + rax]
        movaps  [r10 + rax], xmm2
        add     rax, 16
        jl      @fwd
        movups  oword ptr [r10], xmm0        // last 16
        movups  oword ptr [r9], xmm1         // first 16
        ret
        // forward non-temporal SSE2 loop
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@fwdnt: movups  xmm2, oword ptr [src + rax]
        movntdq [r10 + rax], xmm2
        add     rax, 16
        jl      @fwdnt
        sfence
        movups  oword ptr [r10], xmm0        // last 16
        movups  oword ptr [r9], xmm1         // first 16
        ret
        // backward temporal SSE2 loop
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@bwd:   movups  xmm2, oword ptr [src + rax]
        movaps  oword ptr [dst + rax], xmm2
        sub     rax, 16
        jg      @bwd
        movups  oword ptr [dst], xmm1        // first 16
        movups  oword ptr [dst + r9], xmm0   // last 16
        ret
        // backward non-temporal SSE2 loop
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@bwdnt: movups  xmm2, oword ptr [src + rax]
        movntdq oword ptr [dst + rax], xmm2
        sub     rax, 16
        jg      @bwdnt
        sfence
        movups  oword ptr [dst], xmm1        // first 16
        movups  oword ptr [dst + r9], xmm0   // last 16
        ret
        {$ifdef ASMX64AVX1}
        // backward temporal AVX loop
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@bavxr: vmovups ymm0, yword ptr [src + rax]
        vmovaps yword ptr [dst + rax], ymm0
        sub     rax, 32
        jg      @bavxr
@bavxe: vmovups yword ptr [dst], ymm1        // first 32
        vmovups yword ptr [dst + r9], ymm2   // last 32
        vzeroupper
        ret
        // backward non-temporal AVX loop
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@bavxn: vmovups ymm0, yword ptr [src + rax]
        // circumvent FPC inline asm bug with vmovntps [dst + rax], ymm0
        {$ifdef ABIWINX64}
        vmovntps [rdx + rax], ymm0           // rdx=dst on Win64
        {$else}
        vmovntps [rsi + rax], ymm0           // rsi=dst on POSIX
        {$endif ABIWINX64}
        sub     rax, 32
        jg      @bavxn
        sfence
        jmp     @bavxe
        {$endif ASMX64AVX1}
        // dedicated branchless sub-functions for 0..16 bytes
{$ifdef FPC} align 8 {$else} .align 8 {$endif}
@jmptab:dq      @00, @01, @02, @03, @04, @05, @06, @07
        dq      @08, @09, @10, @11, @12, @13, @14, @15, @16
@01:    mov     al, byte ptr [src]
        mov     byte ptr [dst], al
@00:    ret
@02:    movzx   eax, word ptr [src]
        mov     word ptr [dst], ax
        ret
@03:    movzx   eax, word ptr [src]
        mov     cl, byte ptr [src + 2]
        mov     word ptr [dst], ax
        mov     byte ptr [dst + 2], cl
        ret
@04:    mov     eax, dword ptr [src]
        mov     dword ptr [dst], eax
        ret
@05:    mov     eax, dword ptr [src]
        mov     cl, byte ptr [src + 4]
        mov     dword ptr [dst], eax
        mov     byte ptr [dst + 4], cl
        ret
@06:    mov     eax, dword ptr [src]
        movzx   ecx, word ptr [src + 4]
        mov     dword ptr [dst], eax
        mov     word ptr [dst + 4], cx
        ret
@07:    mov     r8d, dword ptr [src]         // faster with no overlapping
        movzx   eax, word ptr [src + 4]
        mov     cl, byte ptr [src + 6]
        mov     dword ptr [dst], r8d
        mov     word ptr [dst + 4], ax
        mov     byte ptr [dst + 6], cl
        ret
@08:    mov     rax, qword ptr [src]
        mov     [dst], rax
        ret
@09:    mov     rax, qword ptr [src]
        mov     cl, byte ptr [src + 8]
        mov     [dst], rax
        mov     byte ptr [dst + 8], cl
        ret
@10:    mov     rax, qword ptr [src]
        movzx   ecx, word ptr [src + 8]
        mov     [dst], rax
        mov     word ptr [dst + 8], cx
        ret
@11:    mov     r8, qword ptr [src]
        movzx   eax, word ptr [src + 8]
        mov     cl, byte ptr [src + 10]
        mov     [dst], r8
        mov     word ptr [dst + 8], ax
        mov     byte ptr [dst + 10], cl
        ret
@12:    mov     rax, qword ptr [src]
        mov     ecx, dword ptr [src + 8]
        mov     [dst], rax
        mov     dword ptr [dst + 8], ecx
        ret
@13:    mov     r8, qword ptr [src]
        mov     eax, dword ptr [src + 8]
        mov     cl, byte ptr [src + 12]
        mov     [dst], r8
        mov     dword ptr [dst + 8], eax
        mov     byte ptr [dst + 12], cl
        ret
@14:    mov     r8, qword ptr [src]
        mov     eax, dword ptr [src + 8]
        movzx   ecx, word ptr [src + 12]
        mov     [dst], r8
        mov     dword ptr [dst + 8], eax
        mov     word ptr [dst + 12], cx
        ret
@15:    mov     r8, qword ptr [src]
        mov     rax, qword ptr [src + 7] // overlap is the easiest solution
        mov     [dst], r8
        mov     [dst + 7], rax
        ret
@16:    movups  xmm0, oword ptr [src]
        movups  oword [dst], xmm0
end;

procedure FillCharFast(var dst; cnt: PtrInt; value: byte);
{$ifdef FPC}nostackframe; assembler;
asm {$else} asm .noframe {$endif} // rcx/rdi=dst rdx/rsi=cnt r8b/dl=val
        mov     r9, $0101010101010101
        lea     r10, [rip + @jmptab] // does not work on PIC
        {$ifdef ABIWINX64}
        movzx   eax, r8b
        {$else}
        movzx   eax, dl
        mov     rdx, rsi // rdx=cnt
        {$endif ABIWINX64}
        imul    rax, r9  // broadcast value into all bytes of rax (in 1 cycle)
        cmp     cnt, 32
        ja      @abv32   // >32 or <0
        sub     rdx, 8
        jg      @sml32   // 9..32
        jmp     qword ptr [r10 + 64 + rdx * 8] // tinest 0..8 bytes
@sml32: cmp     dl, 8  // 9..32 bytes
        jle     @sml16
        cmp     dl, 16
        jle     @sml24
        mov     qword ptr [dst + 16], rax
@sml24: mov     qword ptr [dst + 8], rax
@sml16: mov     qword ptr [dst + rdx], rax // last 8 (may be overlapping)
@08:    mov     qword ptr [dst], rax
@00:    ret
@abv32: jng     @00  // < 0
        // cnt > 32 bytes
        movd    xmm0, eax
        lea     r8, [dst + cnt]        // r8 point to end
        mov     r9d, NONTEMPORALSIZE
        pshufd  xmm0, xmm0, 0          // broadcast value into all bytes of xmm0
        mov     r10, rdx               // save rdx=cnt
        cmp     rdx, 255 // = SSE2MAXSIZE-1, but hardcoded in move below
        ja      @abv255
        // 33..255 bytes is not good for ERMSB or AVX, and need no alignment
        test    dl, $80
        jz      @sml80
        movups  oword ptr [dst], xmm0
        movups  oword ptr [dst + $10], xmm0
        movups  oword ptr [dst + $20], xmm0
        movups  oword ptr [dst + $30], xmm0
        movups  oword ptr [dst + $40], xmm0
        movups  oword ptr [dst + $50], xmm0
        movups  oword ptr [dst + $60], xmm0
        movups  oword ptr [dst + $70], xmm0
        add     dst, $80
@sml80: test    dl, $40
        jz      @sml40
        movups  oword ptr [dst], xmm0
        movups  oword ptr [dst + $10], xmm0
        movups  oword ptr [dst + $20], xmm0
        movups  oword ptr [dst + $30], xmm0
        add     dst, $40
@sml40: test    dl, $20
        jz      @sml20
        movups  oword ptr [dst], xmm0
        movups  oword ptr [dst + $10], xmm0
        add     dst, $20
@sml20: test    dl, $10
        jz      @sml10
        movups  oword ptr [dst], xmm0
@sml10: movups  oword ptr [r8 - 16], xmm0 // last 16 bytes (may be overlapping)
        ret
@abv255:{$ifdef WITH_ERMS}
        cmp     r10, r9                   // non-temporal move > 512KB
        {$ifdef ASMX64AVX1}
        jae     @avx
        {$else}
        jae     @sse2
        {$endif ASMX64AVX1}
        // 256..512K could use the "rep stosb" ERMSB pattern on all CPUs
        cld
        {$ifdef ABIWINX64}
        mov     r8, rdi
        mov     rdi, dst
        mov     rcx, cnt
        rep     stosb
        mov     rdi, r8
        {$else}
        mov     rcx, cnt
        rep stosb
        {$endif ABIWINX64}
        ret
        {$endif WITH_ERMS}
@sse2:  movups  oword ptr [dst], xmm0  // first unaligned 16 bytes
        lea     rdx, [dst + rdx - 1]
        and     rdx, -16
        add     dst, 16
        and     dst, -16               // dst is 16-bytes aligned
        sub     dst, rdx
        jnb     @last
        cmp     r10, r9
        jae     @sse2nt                // bypass cache for cnt>512KB
        jmp     @reg
        {$ifdef ASMX64AVX1}
@avx:   {$ifdef FPC_PICX64} // not working yet due to @jmptab relocation
        test    byte ptr [X64CpuFeatures wrt..gotpcrel], 1 shl cpuAVX
        {$else}
        test    byte ptr [rip + X64CpuFeatures], 1 shl cpuAVX
        {$endif FPC_PICX64}
        jz      @sse2
        movups  oword ptr [dst], xmm0  // first unaligned 1..16 bytes
        add     dst, 16
        and     dst, -16
        movaps  oword ptr [dst], xmm0  // aligned 17..32 bytes
        vinsertf128 ymm0, ymm0, xmm0, 1
        add     dst, 16
        and     dst, -32               // dst is 32-bytes aligned
        mov     rdx, r8
        and     rdx, -32
        sub     dst, rdx
        cmp     r10, r9
        jb      @avxreg
        jmp     @avxnt
        {$endif ASMX64AVX1}
        // temporal SSE2 loop
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@reg:   movaps  oword ptr [rdx + dst], xmm0  // regular loop
        add     dst, 16
        jnz     @reg
@last:  movups  oword ptr [r8 - 16], xmm0 // last unaligned 16 bytes
        ret
        // non-temporal SSE2 loop
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@sse2nt:movntdq [rdx + dst], xmm0      // non-temporal loop
        add     dst, 16
        jnz     @sse2nt
        sfence
        movups  oword ptr [r8 - 16], xmm0
        ret
        {$ifdef ASMX64AVX1}
        // temporal AVX loop
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@avxreg:vmovaps yword ptr [rdx + dst], ymm0  // regular loop
        add     dst, 32
        jnz     @avxreg
@avxok: vmovups yword ptr [r8 - 32], ymm0    // last unaligned 32 bytes
        vzeroupper
        ret
        // non-temporal AVX loop
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
        {$ifdef WIN64}
@avxnt: vmovntps [rdx + rcx], ymm0 // non-temporal loop - rcx=dst on Win64
        {$else}
@avxnt: vmovntps [rdx + rdi], ymm0 // non-temporal loop - rdi=dst on POSIX
        {$endif WIN64}
        add      dst, 32
        jnz      @avxnt
        sfence
        jmp      @avxok
        {$endif ASMX64AVX1}
        // dedicated branchless sub-functions for 0..8 bytes
{$ifdef FPC} align 8 {$else} .align 8 {$endif}
@jmptab:dq @00, @01, @02, @03, @04, @05, @06, @07, @08
@07:    mov     dword ptr [dst + 3], eax
@03:    mov     word ptr [dst + 1], ax
@01:    mov     byte ptr [dst], al
        ret
@06:    mov     dword ptr [dst + 2], eax
@02:    mov     word ptr [dst], ax
        ret
@05:    mov     byte ptr [dst + 4], al
@04:    mov     dword ptr [dst], eax
end;

{$endif FPC_PICX64} // our @jmptab trick is not PIC-compatible

function crc32fasttab(crc: cardinal; buf: PAnsiChar; len: cardinal;
  tab: PCrc32tab): cardinal;
{$ifdef FPC} nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        {$ifdef ABISYSVX64}
        mov     r8, rdx
        mov     r9, tab
        {$endif ABISYSVX64}
        mov     eax, crc
        xor     ecx, ecx
        test    buf, buf // crc=eax buf=rdx/rsi len=r8 tab=r9
        jz      @z
        neg     r8
        jz      @z
        not     eax
        cmp     r8, -8
        jb      @head
@sml:   mov     cl, byte ptr [buf]
        add     buf, 1
        xor     cl, al
        shr     eax, 8
        xor     eax, dword ptr [rcx * 4 + r9]
        add     r8, 1
        jnz     @sml
@0:     not     eax
@z:     ret
@head:  {$ifdef ABISYSVX64}
        test    sil, 7
        {$else}
        test    dl, 7
        {$endif ABISYSVX64}
        jz      @align
        mov     cl, byte ptr [buf]
        add     buf, 1
        xor     cl, al
        shr     eax, 8
        xor     eax, dword ptr [rcx * 4 + r9]
        add     r8, 1
        jnz     @head
        not     eax
        ret
@align: sub     buf, r8
        add     r8, 8
        jg      @done
        push    rbx
@by8:   mov     r10d, eax
        mov     rcx, qword ptr [buf + r8 - 8]
        xor     r10, rcx
        shr     rcx, 32
        movzx   ebx, cl
        mov     eax, dword ptr [rbx * 4 + r9 + 1024 * 3]
        movzx   ebx, ch
        shr     ecx, 16
        xor     eax, dword ptr [rbx * 4 + r9 + 1024 * 2]
        movzx   ebx, cl
        xor     eax, dword ptr [rbx * 4 + r9 + 1024 * 1]
        movzx   ebx, ch
        xor     eax, dword ptr [rbx * 4 + r9 + 1024 * 0]
        mov     rcx, r10
        movzx   ebx, cl
        xor     eax, dword ptr [rbx * 4 + r9 + 1024 * 7]
        movzx   ebx, ch
        shr     ecx, 16
        xor     eax, dword ptr [rbx * 4 + r9 + 1024 * 6]
        movzx   ebx, cl
        xor     eax, dword ptr [rbx * 4 + r9 + 1024 * 5]
        movzx   ebx, ch
        xor     eax, dword ptr [rbx * 4 + r9 + 1024 * 4]
        add     r8, 8
        jle     @by8
        xor     ecx, ecx
        pop     rbx
@done:  sub     r8, 8
        jge     @e
@tail:  mov     cl, byte ptr [buf + r8]
        xor     cl, al
        shr     eax, 8
        xor     eax, dword ptr [rcx * 4 + r9]
        add     r8, 1
        jnz     @tail
@e:     not     eax
end;

function StrInt32(P: PAnsiChar; val: PtrInt): PAnsiChar;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        mov     r10, val
        sar     r10, 63         // r10=0 if val>=0 or -1 if val<0
        xor     val, r10
        sub     val, r10        // val=abs(val)
        mov     rax, val
        cmp     val, 10
        jb      @1              // direct process of common val<10
        lea     r8, qword ptr [rip + TwoDigitLookup] // also for FPC_PIC
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@s:     lea     P, [P - 2]
        cmp     rax, 100
        jb      @2
        lea     r9, [rax * 2]
        shr     rax, 2
        mov     rdx, 2951479051793528259
        mul     rdx  // use power of two reciprocal to avoid division
        shr     rdx, 2
        mov     rax, rdx
        imul    rdx, -200
        lea     rdx, [rdx + r8]
        movzx   edx, word ptr [rdx + r9]
        mov     word ptr [P], dx
        cmp     rax, 10
        jae     @s
@1:     or      al, '0'
        mov     byte ptr [P - 2], '-'
        mov     byte ptr [P - 1], al
        lea     rax, [P + r10 - 1]       // includes '-' if val<0
        ret
        {$ifdef FPC} align 16 {$else} .align 16 {$endif}
@2:     movzx   eax, word ptr [r8 + rax * 2]
        mov     byte ptr [P - 1], '-'
        mov     word ptr [P], ax
        lea     rax, [P + r10]           // includes '-' if val<0
end;

function StrUInt32(P: PAnsiChar; val: PtrUInt): PAnsiChar;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        mov     rax, val
        cmp     val, 10
        jb      @1  // direct process of common val<10
        lea     r8, qword ptr [rip + TwoDigitLookup] // also for FPC_PIC
@s:     lea     P, [P - 2]
        cmp     rax, 100
        jb      @2
        lea     r9, [rax * 2]
        shr     rax, 2
        mov     rdx, 2951479051793528259
        mul     rdx  // use power of two reciprocal to avoid division
        shr     rdx, 2
        mov     rax, rdx
        imul    rdx, -200
        add     rdx, r8
        movzx   rdx, word ptr [rdx + r9]
        mov     word ptr [P], dx
        cmp     rax, 10
        jae     @s
@1:     sub     P, 1
        or      al, '0'
        mov     byte ptr [P], al
@0:     mov     rax, P
        ret
        {$ifdef FPC} align 16 {$else} .align 16 {$endif}
@2:     movzx   eax, word ptr [r8 + rax * 2]
        mov     word ptr [P], ax
        mov     rax, P
end;


{$ifdef FPC}
{$codealign proc=16} // paranoid: Delphi uses 16-bytes alignment on x86-64
procedure NumericSimdData; assembler; nostackframe;
asm
  ret       // do-nothing procedure
  align 16
{$else}
{$codealign 16} // paranoid: FPC uses already 16-bytes alignment on x86-64
procedure NumericSimdData;
asm
  .noframe
  ret       // do-nothing procedure
  .align 16
{$endif FPC}
  // NUMERIC_BIAS        = 16
  db $46, $46, $46, $46, $46, $46, $46, $46, $46, $46, $46, $46, $46, $46, $46, $46
  // NUMERIC_THRESHOLD   = 32
  db $75, $75, $75, $75, $75, $75, $75, $75, $75, $75, $75, $75, $75, $75, $75, $75
  // NUMERIC_ASCII0      = 48
  db $30, $30, $30, $30, $30, $30, $30, $30, $30, $30, $30, $30, $30, $30, $30, $30
  // NUMERIC_TEN         = 64
  db $0a, $01, $0a, $01, $0a, $01, $0a, $01, $0a, $01, $0a, $01, $0a, $01, $0a, $01
  // NUMERIC_HUNDRED     = 80
  db $64, $00, $01, $00, $64, $00, $01, $00, $64, $00, $01, $00, $64, $00, $01, $00
  // NUMERIC_TENTHOUSAND = 96
  db $10, $27, $01, $00, $10, $27, $01, $00, $10, $27, $01, $00, $10, $27, $01, $00
  // NUMERIC_E8          = 112
  db $00, $00, $00, $00, $84, $d7, $97, $41, $00, $00, $00, $00, $00, $00, $00, $00
  // NUMERIC_SIGN        = 128
  db $00, $00, $00, $00, $00, $00, $00, $80, $00, $00, $00, $00, $00, $00, $00, $00
  // NUMERIC_CTRLINT     = 144
  db $80, $80, $80, $80, $80, $80, $80, $80, $80, $80, $80, $80, $80, $80, $80, $80
  db $80, $80, $80, $80, $80, $80, $80, $00, $80, $80, $80, $80, $80, $80, $80, $80
  db $80, $80, $80, $80, $80, $80, $00, $01, $80, $80, $80, $80, $80, $80, $80, $80
  db $80, $80, $80, $80, $80, $00, $01, $02, $80, $80, $80, $80, $80, $80, $80, $80
  db $80, $80, $80, $80, $00, $01, $02, $03, $80, $80, $80, $80, $80, $80, $80, $80
  db $80, $80, $80, $00, $01, $02, $03, $04, $80, $80, $80, $80, $80, $80, $80, $80
  db $80, $80, $00, $01, $02, $03, $04, $05, $80, $80, $80, $80, $80, $80, $80, $80
  db $80, $00, $01, $02, $03, $04, $05, $06, $80, $80, $80, $80, $80, $80, $80, $80
  db $00, $01, $02, $03, $04, $05, $06, $07, $80, $80, $80, $80, $80, $80, $80, $80
  db $80, $80, $80, $80, $80, $80, $80, $00, $01, $02, $03, $04, $05, $06, $07, $08
  db $80, $80, $80, $80, $80, $80, $00, $01, $02, $03, $04, $05, $06, $07, $08, $09
  db $80, $80, $80, $80, $80, $00, $01, $02, $03, $04, $05, $06, $07, $08, $09, $0a
  db $80, $80, $80, $80, $00, $01, $02, $03, $04, $05, $06, $07, $08, $09, $0a, $0b
  db $80, $80, $80, $00, $01, $02, $03, $04, $05, $06, $07, $08, $09, $0a, $0b, $0c
  db $80, $80, $00, $01, $02, $03, $04, $05, $06, $07, $08, $09, $0a, $0b, $0c, $0d
  db $80, $00, $01, $02, $03, $04, $05, $06, $07, $08, $09, $0a, $0b, $0c, $0d, $0e
  // NUMERIC_CTRLDOT     = 400
  db $01, $02, $03, $04, $05, $06, $07, $08, $09, $0a, $0b, $0c, $0d, $0e, $0f, $80
  db $00, $02, $03, $04, $05, $06, $07, $08, $09, $0a, $0b, $0c, $0d, $0e, $0f, $80
  db $00, $01, $03, $04, $05, $06, $07, $08, $09, $0a, $0b, $0c, $0d, $0e, $0f, $80
  db $00, $01, $02, $04, $05, $06, $07, $08, $09, $0a, $0b, $0c, $0d, $0e, $0f, $80
  db $00, $01, $02, $03, $05, $06, $07, $08, $09, $0a, $0b, $0c, $0d, $0e, $0f, $80
  db $00, $01, $02, $03, $04, $06, $07, $08, $09, $0a, $0b, $0c, $0d, $0e, $0f, $80
  db $00, $01, $02, $03, $04, $05, $07, $08, $09, $0a, $0b, $0c, $0d, $0e, $0f, $80
  db $00, $01, $02, $03, $04, $05, $06, $08, $09, $0a, $0b, $0c, $0d, $0e, $0f, $80
  db $00, $01, $02, $03, $04, $05, $06, $07, $09, $0a, $0b, $0c, $0d, $0e, $0f, $80
  db $00, $01, $02, $03, $04, $05, $06, $07, $08, $0a, $0b, $0c, $0d, $0e, $0f, $80
  db $00, $01, $02, $03, $04, $05, $06, $07, $08, $09, $0b, $0c, $0d, $0e, $0f, $80
  db $00, $01, $02, $03, $04, $05, $06, $07, $08, $09, $0a, $0c, $0d, $0e, $0f, $80
  db $00, $01, $02, $03, $04, $05, $06, $07, $08, $09, $0a, $0b, $0d, $0e, $0f, $80
  db $00, $01, $02, $03, $04, $05, $06, $07, $08, $09, $0a, $0b, $0c, $0e, $0f, $80
  db $00, $01, $02, $03, $04, $05, $06, $07, $08, $09, $0a, $0b, $0c, $0d, $0f, $80
  db $00, $01, $02, $03, $04, $05, $06, $07, $08, $09, $0a, $0b, $0c, $0d, $0e, $80
  // NUMERIC_MASK        = 656
  db $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00
  db $ff, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00
  db $ff, $ff, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00
  db $ff, $ff, $ff, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00
  db $ff, $ff, $ff, $ff, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00
  db $ff, $ff, $ff, $ff, $ff, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00
  db $ff, $ff, $ff, $ff, $ff, $ff, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00
  db $ff, $ff, $ff, $ff, $ff, $ff, $ff, $00, $00, $00, $00, $00, $00, $00, $00, $00
  db $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $00, $00, $00, $00, $00, $00, $00, $00
  db $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $00, $00, $00, $00, $00, $00, $00
  db $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $00, $00, $00, $00, $00, $00
  db $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $00, $00, $00, $00, $00
  db $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $00, $00, $00, $00
  db $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $00, $00, $00
  db $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $00, $00
  db $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $00
  db $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff
  // NUMERIC_JSONINT     = 928
  db $80, $80, $80, $80, $80, $80, $80, $80, $80, $80, $80, $80, $80, $80, $80, $80
  db $00, $01, $02, $03, $04, $05, $06, $07, $08, $09, $0a, $0b, $0c, $0d, $0e, $0f
end;

const
  // offsets for 16-byte aligned SSSE3 data fake in NumericSimdData proc above
  NUMERIC_BIAS        = 16;
  NUMERIC_THRESHOLD   = 32;
  NUMERIC_ASCII0      = 48;
  NUMERIC_TEN         = 64;
  NUMERIC_HUNDRED     = 80;
  NUMERIC_TENTHOUSAND = 96;
  NUMERIC_E8          = 112;
  NUMERIC_SIGN        = 128;
  NUMERIC_CTRLINT     = 144;
  NUMERIC_CTRLDOT     = 400;
  NUMERIC_MASK        = 656;
  NUMERIC_JSONINT     = 928;

  NUMERIC_NAN: double = 0.0 / 0.0;
  NUMERIC_INFINITY: double = 1.0 / 0.0;

  POW10: array[-31 .. 55] of double = (
    1E-31, 1E-30, 1E-29, 1E-28, 1E-27, 1E-26, 1E-25, 1E-24, 1E-23, 1E-22,
    1E-21, 1E-20, 1E-19, 1E-18, 1E-17, 1E-16, 1E-15, 1E-14, 1E-13, 1E-12,
    1E-11, 1E-10, 1E-9,  1E-8,  1E-7,  1E-6,  1E-5,  1E-4,  1E-3,  1E-2,
    1E-1,  1E0,   1E1,   1E2,   1E3,   1E4,   1E5,   1E6,   1E7,   1E8,
    1E9,   1E10,  1E11,  1E12,  1E13,  1E14,  1E15,  1E16,  1E17,  1E18,
    1E19,  1E20,  1E21,  1E22,  1E23,  1E24,  1E25,  1E26,  1E27,  1E28,
    1E29,  1E30,  1E31,  0,{32} -1,{33} 1E0,{34} 1E32, 1E64, 1E96, 1E128,
    1E160, 1E192, 1E224, 1E256, 1E288, 1E320, 1E-0,{45} 1E-32, 1E-64,
    1E-96, 1E-128, 1E-160, 1E-192, 1E-224, 1E-256, 1E-288, 1E-320);

// SSSE3 digit reduction, adapted from MoonBot's JS4 scanner:
// - Read 16 bytes only when P..P+16 stay within one 4 KiB page. Digit masks
// locate the dot/terminator; PSHUFB and PMADDUBSW/PMADDWD combine exact
// integer groups. Small positional tables contain byte controls, not powers.
// - The scalar ASM path handles other CPUs and uncommon grammar. Long inputs
// continue from the end of this window, retaining the parsed integer prefix.
// REP BSF is TZCNT when available; its nonzero operand also works with BSF.
function GetExtendedSsse3(P: PUtf8Char; out err: integer): TSynExtended;
{$ifdef FPC} nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        {$ifdef ABISYSVX64}
        mov     rcx, rdi
        mov     rax, rdi
        mov     rdx, rsi
        test    rdi, rdi
        {$else}
        mov     rax, rcx
        test    rcx, rcx
        {$endif ABISYSVX64}
        jz      @scalarInvalid
        and     eax, 4095
        cmp     eax, 4079       // 16 read + terminator
        ja      @scalarStart    // 17 bytes must stay inside the page
        xor     r11d, r11d
        cmp     byte ptr [rcx], '-'
        jne     @positive
        inc     rcx
        inc     r11d
@positive:
        movdqu  xmm0, [rcx]
        movdqa  xmm1, xmm0
        paddb   xmm1, [rip + NumericSimdData + NUMERIC_BIAS]
        pcmpgtb xmm1, [rip + NumericSimdData + NUMERIC_THRESHOLD] // digit lanes
        pmovmskb eax, xmm1
        not     eax             // non-digit lanes; bits 16..31 are sentinels
        test    al, 1
        jnz     @fallback       // NaN/Inf or uncommon grammar
        db      $f3             // TZCNT, or BSF without BMI1: identical if <> 0
        bsf     r8d, eax        // p: first non-digit = integer digit count
        cmp     r8d, 15
        ja      @longInteger
        psubb   xmm0, [rip + NumericSimdData + NUMERIC_ASCII0]
        movzx   r9d, byte ptr [rcx + r8] // byte after the integer digits: dot or terminator
        cmp     r9d, '.'
        je      @fraction
        mov     dword ptr [rdx], 0       // set err := 0
        test    r9d, r9d
        jz      @integerGo               // NUL: complete number
        or      r9d, 32
        cmp     r9d, 'e'
        je      @integerExponent         // exponent: parsed here, no restart
        mov     dword ptr [rdx], 1       // err := 1 on any other byte (quote/comma)
@integerGo:
        cmp     r8d, 2
        jb      @integerOne              // fast path for common 1/2 digits
        je      @integerTwo
        mov     r10d, r8d                // p
        shl     r8d, 4
        lea     r9, [rip + NumericSimdData + NUMERIC_CTRLINT]
        pshufb  xmm0, [r9 + r8]          // integer: right-aligned, other lanes zero
        pmaddubsw xmm0, [rip + NumericSimdData + NUMERIC_TEN]
        pmaddwd xmm0, [rip + NumericSimdData + NUMERIC_HUNDRED]
        packssdw xmm0, xmm0
        pmaddwd xmm0, [rip + NumericSimdData + NUMERIC_TENTHOUSAND] // dwords: H = lanes 0..7, L = lanes 8..15
        cvtdq2pd xmm0, xmm0              // lo = H, hi = L, both exact
        cmp     r10d, 8
        ja      @wideInteger
        test    r11d, r11d               // <= 8 digits sit in lanes 0..7: value = H
        jnz     @negativeInteger
        ret                              // branchless for 3..8 digits
@integerTwo:
        pmaddubsw xmm0, [rip + NumericSimdData + NUMERIC_TEN]
        pextrw  eax, xmm0, 0             // fast movd eax,xmm0 + movzx eax,ax
        jmp     @integerDirect
@integerOne:
        movd    eax, xmm0
        movzx   eax, al
@integerDirect:
        test    r11d, 1                  // '-' sign?
        jz      @integerPos
        neg     eax                      // faster than @negativeInteger
@integerPos:
        cvtsi2sd xmm0, eax
        ret
@wideInteger:
        movhlps xmm1, xmm0
        mulsd   xmm0, [rip + NumericSimdData + NUMERIC_E8]        // H * 10^8 exact
        addsd   xmm0, xmm1               // M exact (< 10^15 < 2^53)
        test    r11d, r11d
        jnz     @negativeInteger
        ret
@negativeInteger:
        xorpd   xmm1, xmm1
        ucomisd xmm0, xmm1
        je      @integerZero
        xorpd   xmm0, [rip + NumericSimdData + NUMERIC_SIGN]
@integerZero:
        ret
@fraction:
        lea     r9d, [rax - 1]
        and     eax, r9d                 // clear the dot bit
        db      $f3                      // TZCNT, or BSF without BMI1
        bsf     r9d, eax // n: second non-digit, 16 = none inside the window (never above: bits 16..31 are set)
        lea     r10d, [r8 + 1]
        cmp     r9d, r10d
        je      @fractionBoundary        // the first fraction digit may be at byte 16
        movzx   eax, byte ptr [rcx + r9] // terminator of the fraction (byte 16 is readable)
        mov     dword ptr [rdx], 0
        test    eax, eax
        jz      @fractionGo              // NUL: complete number
        cmp     r9d, 16
        jne     @fractionTerminator
        lea     r10d, [rax - 48]
        cmp     r10d, 9
        jbe     @longFraction
@fractionTerminator:
        cmp     eax, '.'
        je      @fallback                // second dot: scalar scanner decides
        or      eax, 32
        cmp     eax, 'e'
        je      @fractionExponent        // exponent: parsed here, no restart
        mov     dword ptr [rdx], 1       // any other byte: partial value, err = 1
@fractionGo:
        mov     r10d, r8d                // p
        shl     r8d, 4
        shl     r9d, 4
        lea     rax, [rip + NumericSimdData + NUMERIC_CTRLDOT]
        lea     rcx, [rip + NumericSimdData + NUMERIC_MASK]
        pand    xmm0, [rcx + r9]         // clear lanes >= n (NUL and beyond)
        pshufb  xmm0, [rax + r8]         // remove the dot; lane 15 zero
        pmaddubsw xmm0, [rip + NumericSimdData + NUMERIC_TEN]
        pmaddwd xmm0, [rip + NumericSimdData + NUMERIC_HUNDRED]
        packssdw xmm0, xmm0
        pmaddwd xmm0, [rip + NumericSimdData + NUMERIC_TENTHOUSAND]
        cvtdq2pd xmm0, xmm0   // lo = H, hi = L
        neg     r10
        lea     rax, [rip + POW10]
        cmp     r9d, 9 * 16   // n <= 9 <=> at most 8 digits: value = H / 10^(8-p)
        ja      @wideFraction
        divsd   xmm0, qword ptr [rax + r10 * 8 + 39 * 8]
        test    r11d, r11d
        jnz     @negativeInteger
        ret
@wideFraction:
        movhlps xmm1, xmm0
        mulsd   xmm0, [rip + NumericSimdData + NUMERIC_E8]
        addsd   xmm0, xmm1               // exact even integer below 10^16
        divsd   xmm0, qword ptr [rax + r10 * 8 + 47 * 8]
        test    r11d, r11d
        jnz     @negativeInteger
        ret
@integerExponent:                        // r8d = p, 'e' at [rcx + p]
        cmp     r8d, 2
        jb      @integerExponentOne      // p=1; zero already rejected
        je      @integerExponentTwo      // p=2
        mov     r10d, r8d
        shl     r8d, 4
        lea     r9, [rip + NumericSimdData + NUMERIC_CTRLINT]
        pshufb  xmm0, [r9 + r8]          // right-aligned digits
        pmaddubsw xmm0, [rip + NumericSimdData + NUMERIC_TEN]
        pmaddwd xmm0, [rip + NumericSimdData + NUMERIC_HUNDRED]
        packssdw xmm0, xmm0
        pmaddwd xmm0, [rip + NumericSimdData + NUMERIC_TENTHOUSAND]
        cvtdq2pd xmm0, xmm0
        lea     r9d, [r10 + 1]           // index after the 'e'
        cmp     r10d, 8
        mov     r10d, 0                  // f = 0 (flags kept)
        ja      @wideExponent
        jmp     @exponent
@integerExponentTwo:
        pmaddubsw xmm0, [rip + NumericSimdData + NUMERIC_TEN]
        pextrw  eax, xmm0, 0             // 10*d0 + d1
        jmp     @integerExponentShort
@integerExponentOne:
        movd    eax, xmm0
        movzx   eax, al                   // d0
@integerExponentShort:
        cvtsi2sd xmm0, eax                // exact 1..99
        lea     r9d, [r8 + 1]             // index after 'e'
        xor     r10d, r10d                // f = 0
        jmp     @exponent
@fractionExponent:                       // r8d = p, r9d = n, 'e' at [rcx + n]
        mov     r10d, r9d
        sub     r10d, r8d
        dec     r10d                     // f = n - p - 1
        shl     r8d, 4
        shl     r9d, 4
        lea     rax, [rip + NumericSimdData + NUMERIC_MASK]
        pand    xmm0, [rax + r9]         // clear lanes from the 'e' on
        lea     rax, [rip + NumericSimdData + NUMERIC_CTRLDOT]
        pshufb  xmm0, [rax + r8]         // remove the dot: digits left-aligned
        lea     rax, [rip + NumericSimdData + NUMERIC_CTRLINT]
        sub     r9d, 16                  // row d = n - 1 digits
        pshufb  xmm0, [rax + r9]         // right-aligned: exact integer of all digits
        pmaddubsw xmm0, [rip + NumericSimdData + NUMERIC_TEN]
        pmaddwd xmm0, [rip + NumericSimdData + NUMERIC_HUNDRED]
        packssdw xmm0, xmm0
        pmaddwd xmm0, [rip + NumericSimdData + NUMERIC_TENTHOUSAND]
        cvtdq2pd xmm0, xmm0
        shr     r9d, 4
        add     r9d, 2        // index after the 'e' = n + 1
        cmp     r9d, 10       // d <= 8 <=> n + 1 <= 10
        jbe     @exponent
@wideExponent:
        movhlps xmm1, xmm0
        mulsd   xmm0, [rip + NumericSimdData + NUMERIC_E8]
        addsd   xmm0, xmm1    // exact (< 10^15)
@exponent:                    // xmm0 = all digits as an exact Double, r10d = f, r9d = index after 'e'
        movq    xmm1, rdx     // rdx is a byte scratch until the store
        movzx   eax, byte ptr [rcx + r9]
        xor     r8d, r8d
        cmp     eax, '+'
        je      @exponentSkipSign
        cmp     eax, '-'
        jne     @exponentFirst
        inc     r8d           // negative exponent
@exponentSkipSign:
        inc     r9d
        movzx   eax, byte ptr [rcx + r9]
@exponentFirst:
        sub     eax, 48
        cmp     eax, 9
        ja      @exponentFallback        // no exponent digit: scalar grammar decides
        movzx   edx, byte ptr [rcx + r9 + 1]
        sub     edx, 48
        cmp     edx, 9
        ja      @exponentEnd  // one digit
        lea     eax, [rax + rax * 4]
        lea     eax, [rdx + rax * 2]
        movzx   edx, byte ptr [rcx + r9 + 2]
        sub     edx, 48
        cmp     edx, 9
        ja      @exponentEnd  // two digits
        lea     eax, [rax + rax * 4]
        lea     eax, [rdx + rax * 2]
        movzx   edx, byte ptr [rcx + r9 + 3]
        sub     edx, 48
        cmp     edx, 9
        jbe     @longExponent // continue from the fourth exponent digit
@exponentEnd:                 // edx = terminator - '0'
        cmp     edx, -48
        setne   dl
        movzx   r9d, dl       // err: 1 when anything but NUL follows the exponent (partial value)
        test    r8d, r8d
        jz      @exponentPlus
        neg     eax
@exponentPlus:
        sub     eax, r10d     // s = exponent - f
        movq    rdx, xmm1
        mov     dword ptr [rdx], r9d
        cmp     eax, 22
        jg      @largeExponent
        cmp     eax, -22
        jl      @largeExponent
        lea     r8, [rip + POW10]
        test    eax, eax
        js      @exponentDivide
        mulsd   xmm0, qword ptr [r8 + rax * 8 + 31 * 8]
        test    r11d, r11d
        jnz     @negativeInteger
        ret
@exponentDivide:
        neg     eax
        divsd   xmm0, qword ptr [r8 + rax * 8 + 31 * 8]
        test    r11d, r11d
        jnz     @negativeInteger
        ret
@longExponent:
        lea     rcx, [rcx + r9 + 3]
        cvttsd2si r9, xmm0
        neg     r10
        add     r8d, r8d
        or      r11d, r8d     // bit 1 = negative exponent
        mov     r8d, eax      // the three exponent digits already parsed
        mov     eax, edx      // fourth digit
        movq    rdx, xmm1
        jmp     @scalarExponentDigit
@exponentFallback:            // no exponent digit: return the parsed mantissa
        movq    rdx, xmm1
        cvttsd2si r9, xmm0
        neg     r10
        jmp     @scalarError
@fallback:
        sub     rcx, r11      // back over the sign
        jmp     @scalarStart
@fractionBoundary:
        cmp     r9d, 16
        jne     @fallback     // an empty fraction
        movzx   eax, byte ptr [rcx + 16]
        sub     eax, 48
        cmp     eax, 9
        ja      @fallback
        jmp     @longFraction
@longInteger:                 // all 16 SIMD lanes contain digits
        psubb   xmm0, [rip + NumericSimdData + NUMERIC_ASCII0]
        xor     r10d, r10d
        jmp     @longReduce
@longFraction:                // 15 digits and a dot; continue at byte 16
        or      r11d, 4       // includes a dot in the last SIMD lane
        lea     r10d, [r8 - 15]
        shl     r8d, 4
        lea     rax, [rip + NumericSimdData + NUMERIC_CTRLDOT]
        pshufb  xmm0, [rax + r8]
        pshufb  xmm0, [rip + NumericSimdData + NUMERIC_CTRLINT + 15 * 16]
@longReduce:
        pmaddubsw xmm0, [rip + NumericSimdData + NUMERIC_TEN]
        pmaddwd xmm0, [rip + NumericSimdData + NUMERIC_HUNDRED]
        packssdw xmm0, xmm0
        pmaddwd xmm0, [rip + NumericSimdData + NUMERIC_TENTHOUSAND]
        movq    rax, xmm0
        mov     r9d, eax
        shr     rax, 32
        imul    r9, r9, 100000000
        add     r9, rax
        add     rcx, 16
        movsxd  r10, r10d
        mov     dword ptr [rdx], 0
        mov     r8, 922337203685477580
        test    r11b, 4
        jnz     @scalarFraction
        jmp     @scalarInteger
@largeExponent:               // SIMD already produced the exact mantissa
        cvttsd2si r9, xmm0
        movsxd  r10, eax
        jmp     @scalarValue
@scalarStart:                 // byte scanner fallback
        xor     r9d, r9d
        xor     r10d, r10d
        xor     r11d, r11d
        mov     dword ptr [rdx], 0
@scalarSpaces:
        cmp     byte ptr [rcx], ' '
        jne     @scalarSign
        inc     rcx
        jmp     @scalarSpaces
@scalarSign:
        cmp     byte ptr [rcx], '+'
        je      @scalarSkipSign
        cmp     byte ptr [rcx], '-'
        jne     @scalarFirst
        inc     r11d
@scalarSkipSign:
        inc     rcx
@scalarFirst:
        cmp     byte ptr [rcx], 0
        je      @scalarInvalid
        cmp     byte ptr [rcx], '9'
        ja      @scalarWord
        mov     r8, 922337203685477580
@scalarInteger:
        movzx   eax, byte ptr [rcx]
        sub     eax, 48
        cmp     eax, 9
        ja      @scalarIntegerEnd
        cmp     r9, r8
        ja      @scalarSkipInteger
        jb      @scalarKeepInteger
        cmp     eax, 7
        ja      @scalarSkipInteger
@scalarKeepInteger:
        lea     r9, [r9 + r9 * 4]
        lea     r9, [rax + r9 * 2]
        inc     rcx
        jmp     @scalarInteger
@scalarSkipInteger:
        inc     rcx
        inc     r10
        movzx   eax, byte ptr [rcx]
        sub     eax, 48
        cmp     eax, 9
        jbe     @scalarSkipInteger
@scalarIntegerEnd:
        cmp     eax, -2                  // '.' - '0'
        jne     @scalarExponent
        inc     rcx
        test    r10, r10
        jnz     @scalarError
        movzx   eax, byte ptr [rcx]
        sub     eax, 48
        cmp     eax, 9
        ja      @scalarError
@scalarFraction:
        movzx   eax, byte ptr [rcx]
        sub     eax, 48
        cmp     eax, 9
        ja      @scalarFractionEnd
        cmp     r9, r8
        ja      @scalarSkipFraction
        jb      @scalarKeepFraction
        cmp     eax, 7
        ja      @scalarSkipFraction
@scalarKeepFraction:
        lea     r9, [r9 + r9 * 4]
        lea     r9, [rax + r9 * 2]
        inc     rcx
        dec     r10
        jmp     @scalarFraction
@scalarSkipFraction:
        inc     rcx
        movzx   eax, byte ptr [rcx]
        sub     eax, 48
        cmp     eax, 9
        jbe     @scalarSkipFraction
@scalarFractionEnd:
        cmp     eax, -2
        je      @scalarError
@scalarExponent:
        cmp     eax, -48      // NUL - '0'
        je      @scalarValue
        or      eax, 32
        cmp     eax, 53       // ('E' - '0') or 32
        jne     @scalarError
        inc     rcx
        movzx   eax, byte ptr [rcx]
        cmp     eax, '+'
        je      @scalarExponentSign
        cmp     eax, '-'
        jne     @scalarExponentFirst
        or      r11d, 2
@scalarExponentSign:
        inc     rcx
        movzx   eax, byte ptr [rcx]
@scalarExponentFirst:
        sub     eax, 48
        cmp     eax, 9
        ja      @scalarError
        xor     r8d, r8d
@scalarExponentDigit:
        lea     r8, [r8 + r8 * 4]
        lea     r8, [rax + r8 * 2]
        inc     rcx
        cmp     r8, $fff000
        jae     @scalarError
        movzx   eax, byte ptr [rcx]
        sub     eax, 48
        cmp     eax, 9
        jbe     @scalarExponentDigit
        test    r11b, 2
        jz      @scalarExponentPositive
        neg     r8
@scalarExponentPositive:
        add     r10, r8
        cmp     eax, -48
        je      @scalarValue
@scalarError:
        mov     dword ptr [rdx], 1
@scalarValue:
        test    r10, r10
        jz      @scalarIntegerValue
        test    r9, r9
        jz      @scalarIntegerValue
        jmp     @scalarTrimCheck
@scalarTrim:
        mov     rax, r9
        mov     r8, $cccccccccccccccd
        imul    rax, r8
        ror     rax, 1
        mov     r8, $1999999999999999
        cmp     rax, r8       // exact quotient iff M is divisible by ten
        ja      @scalarConvert
        mov     r9, rax
        inc     r10
@scalarTrimCheck:
        test    r10, r10
        jns     @scalarConvert
        cmp     r10, -22
        jl      @scalarTrim
        mov     rax, r9
        shr     rax, 53
        jnz     @scalarTrim
@scalarConvert:
        pxor    xmm0, xmm0
        cvtsi2sd xmm0, r9
        lea     rcx, [rip + POW10]
        lea     rax, [r10 + 22]
        cmp     rax, 21
        ja      @scalarGeneral
        mov     rax, r9
        shr     rax, 53
        jnz     @scalarGeneral
        neg     r10
        divsd   xmm0, qword ptr [rcx + r10 * 8 + 31 * 8]
        jmp     @scalarApplySign
@scalarGeneral:
        lea     rax, [r10 + 31]
        cmp     rax, 62
        ja      @scalarLargeScale
        mulsd   xmm0, qword ptr [rcx + rax * 8]
        jmp     @scalarApplySign
@scalarLargeScale:
        cmp     r10, -31
        jge     @scalarLargePositive
        cmp     r10, -324
        jg      @scalarSmall
        cmp     r10, -342
        jl      @scalarRangeError
        add     r10, 160
        mulsd   xmm0, qword ptr [rcx + (50 + 31) * 8]
@scalarSmall:
        neg     r10
        mov     rax, r10
        shr     rax, 5
        and     r10d, 31
        movsd   xmm1, qword ptr [rcx + rax * 8 + (45 + 31) * 8]
        divsd   xmm1, qword ptr [rcx + r10 * 8 + 31 * 8]
        mulsd   xmm0, xmm1
        jmp     @scalarApplySign
@scalarLargePositive:
        cmp     r10, 308
        jg      @scalarRangeError
        mov     rax, r10
        shr     rax, 5
        mov     r8d, r10d
        and     r8d, 31
        movsd   xmm1, qword ptr [rcx + rax * 8 + (34 + 31) * 8]
        mulsd   xmm1, qword ptr [rcx + r8 * 8 + 31 * 8]
        cmp     r10, 290
        jl      @scalarLargeMultiply
        mulsd   xmm1, qword ptr [rip + @invScale]
        mulsd   xmm0, xmm1
        ucomisd xmm0, qword ptr [rip + @maxScaled]
        ja      @scalarRangeError
        mulsd   xmm0, qword ptr [rip + @scale]
        jmp     @scalarApplySign
@scalarLargeMultiply:
        mulsd   xmm0, xmm1
        jmp     @scalarApplySign
@scalarRangeError:
        mov     dword ptr [rdx], 1
@scalarApplySign:
        test    r11b, 1
        jz      @scalarDone
        xorpd   xmm0, [rip + NumericSimdData + NUMERIC_SIGN]
@scalarDone:
        ret
@scalarIntegerValue:
        test    r11b, 1
        jz      @scalarIntegerPositive
        neg     r9
@scalarIntegerPositive:
        pxor    xmm0, xmm0
        cvtsi2sd xmm0, r9
        ret
@scalarWord:
        movzx   eax, word ptr [rcx]       // first byte is nonzero
        and     eax, $dfdf
        cmp     eax, $414e
        je      @scalarNaN
        cmp     eax, $4e49
        jne     @scalarInvalid
        movzx   eax, byte ptr [rcx + 2]   // the preceding two bytes are nonzero
        and     eax, $df
        cmp     eax, 'F'
        jne     @scalarInvalid
        movsd   xmm0, qword ptr [rip + NUMERIC_INFINITY]
        jmp     @scalarApplySign
@scalarNaN:
        movzx   eax, byte ptr [rcx + 2]
        and     eax, $df
        cmp     eax, 'N'
        jne     @scalarInvalid
        movsd   xmm0, qword ptr [rip + NUMERIC_NAN]
        ret
@scalarInvalid:
        mov     dword ptr [rdx], 1
        pxor    xmm0, xmm0
        ret
        {$ifdef FPC} align 16 {$else} .align 16 {$endif}
@scale: dq $5ff0000000000000
@invScale:
        dq $1ff0000000000000
@maxScaled:
        dq $5fefffffffffffff
end;

const
  CURRENCY_FACTOR: array[-4 .. -1] of integer = (1, 10, 100, 1000);
  CURRENCY_MAX: array[-4 .. -1] of Int64 = (
    MAX_INT64, MAX_INT64_DIV10, MAX_INT64 div 100, MAX_INT64 div 1000);

// SSSE3 digit reduction from MoonBot's JS4 scanner - see GetExtendedSsse3 above
// - from our tests on realistic JSON input, this SIMD version seems slower than
// mormot.core.text GetNumericVariantPas() but may be enabled for longer numbers
function GetNumericVariantSsse3(Json: PUtf8Char; var Value: TVarData;
  AllowVarDouble: boolean): PUtf8Char;
{$ifdef FPC} nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        {$ifdef ABISYSVX64}
        movzx   r11d, dl         // move AllowDouble in r11d flags
        mov     rcx, rdi
        mov     eax, edi
        mov     rdx, rsi
        test    rdi, rdi
        {$else}
        movzx   r11d, r8b        // move AllowDouble in r11d flags
        mov     eax, ecx
        test    rcx, rcx
        {$endif ABISYSVX64}
        jz      @nil
        add     r11d, r11d       // bit 1: AllowDouble
        and     eax, 4095
        cmp     eax, 4079        // 16 read + terminator
        ja      @scalarStart     // 17 bytes must stay inside the page
        cmp     byte ptr [rcx], '-'
        jne     @positive
        inc     rcx
        or      r11d, 1          // bit 0: negative
@positive:
        movdqu  xmm0, [rcx]
        movdqa  xmm1, xmm0
        paddb   xmm1, [rip + NumericSimdData + NUMERIC_BIAS]
        pcmpgtb xmm1, [rip + NumericSimdData + NUMERIC_THRESHOLD] // digit lanes
        pmovmskb eax, xmm1
        not     eax              // non-digit lanes; bits 16..31 are sentinels
        test    al, 1
        jnz     @nil             // no leading digit: not a JSON number
        db      $f3              // TZCNT, or BSF without BMI1: identical if <> 0
        bsf     r8d, eax         // p: integer digit count
        cmp     r8d, 15
        ja      @longInteger
        cmp     byte ptr [rcx], '0'
        jne     @leadingDigit
        cmp     r8d, 1
        jne     @nil             // JSON forbids a leading zero before another digit
@leadingDigit:
        psubb   xmm0, [rip + NumericSimdData + NUMERIC_ASCII0]
        movzx   r9d, byte ptr [rcx + r8] // byte after the integer digits
        cmp     r9d, '.'
        je      @fraction
        or      r9d, 32
        cmp     r9d, 'e'
        je      @integerExponent    // any other byte ends the number
        cmp     r8d, 2
        jb      @integerOne         // fast path for common 1/2 digits
        je      @integerTwo
        mov     r10d, r8d           // p
        lea     rax, [rip + NumericSimdData + NUMERIC_JSONINT]
        movdqu  xmm3, [rax + r8]
        pshufb  xmm0, xmm3                // digits right-aligned in all 16 lanes
        pmaddubsw xmm0, [rip + NumericSimdData + NUMERIC_TEN]
        pmaddwd xmm0, [rip + NumericSimdData + NUMERIC_HUNDRED]
        packssdw xmm0, xmm0
        pmaddwd xmm0, [rip + NumericSimdData + NUMERIC_TENTHOUSAND]
        movq    rax, xmm0        // low dword: lanes 0..7 (H), high dword: lanes 8..15 (L)
        mov     r9d, eax
        shr     rax, 32
        imul    r9, r9, 100000000
        add     rax, r9          // exact integer < 10^15
        lea     r8, [rcx + r10]  // end pointer
        cmp     r10d, 10
        sbb     r10d, r10d       // -1 if digits < 10, else 0
        and     r10d, -17        // -17 or 0
        add     r10d, 20         // varInteger = 3, varInt64 = 20
        mov     r9, rax
        neg     r9
        test    r11b, 1          // '-' sign?
        cmovnz  rax, r9          // negate result
        mov     qword ptr [rdx + 8], rax
        mov     dword ptr [rdx], r10d
        mov     rax, r8
        ret                      // branchless for 3..15 digits integers
@integerTwo:
        pmaddubsw xmm0, [rip + NumericSimdData + NUMERIC_TEN]
        pextrw  eax, xmm0, 0     // fast movd eax,xmm0 + movzx eax,ax
        jmp     @integerDirect
@integerOne:
        movd    eax, xmm0
        movzx   eax, al
@integerDirect:
        test    r11d, 1          // '-' sign?
        jz      @integerPos      // branchless is not mandatory here
        neg     eax
@integerPos:
        mov     dword ptr [rdx + 8], eax
        mov     dword ptr [rdx], varInteger
        lea     rax, [rcx + r8]
        ret
@fraction:
        lea     r9d, [rax - 1]
        and     eax, r9d         // clear the dot bit
        db      $f3              // TZCNT, or BSF without BMI1
        bsf     r9d, eax // n: position after the fraction digits (16 = none in the window)
        movzx   eax, byte ptr [rcx + r9] // byte after the fraction digits (index <= 16: readable)
        cmp     r9d, 16
        jne     @fractionChecks
        lea     r10d, [rax - 48]
        cmp     r10d, 9
        jbe     @longFraction
@fractionChecks:
        lea     r10d, [r8 + 1]
        cmp     r9d, r10d
        je      @nil                // "1.": an empty fraction is not JSON
        cmp     eax, '.'
        je      @nil                // second dot
        or      eax, 32
        cmp     eax, 'e'
        je      @longFraction
        mov     r10d, r9d
        sub     r10d, r8d
        dec     r10d                // fractional digit count
        cmp     r10d, 4
        jbe     @currency
        mov     r10d, r8d           // p
        shl     r8d, 4
        shl     r9d, 4
        lea     rax, [rip + NumericSimdData + NUMERIC_MASK]
        pand    xmm0, [rax + r9]
        lea     rax, [rip + NumericSimdData + NUMERIC_CTRLDOT]
        pshufb  xmm0, [rax + r8]
        pmaddubsw xmm0, [rip + NumericSimdData + NUMERIC_TEN]
        pmaddwd xmm0, [rip + NumericSimdData + NUMERIC_HUNDRED]
        packssdw xmm0, xmm0
        pmaddwd xmm0, [rip + NumericSimdData + NUMERIC_TENTHOUSAND]
        movq    rax, xmm0
        test    rax, rax
        jz      @fractionZero       // JSON zero is always varInteger
        test    r11d, 2
        jz      @nil
        cvtdq2pd xmm0, xmm0
        neg     r10
        lea     rax, [rip + POW10]
        cmp     r9d, 9 * 16
        ja      @wideFraction
        divsd   xmm0, qword ptr [rax + r10 * 8 + 39 * 8]
        jmp     @fractionSign
@wideFraction:
        movhlps xmm1, xmm0
        mulsd   xmm0, [rip + NumericSimdData + NUMERIC_E8]
        addsd   xmm0, xmm1
        divsd   xmm0, qword ptr [rax + r10 * 8 + 47 * 8]
@fractionSign:
        and     r11d, 1
        shl     r11, 63
        movq    xmm1, r11
        xorpd   xmm0, xmm1          // same rounding order as Pascal
        movsd   qword ptr [rdx + 8], xmm0
        mov     dword ptr [rdx], varDouble
        shr     r9d, 4
        lea     rax, [rcx + r9]
        ret
@fractionZero:
        mov     qword ptr [rdx + 8], 0
        mov     dword ptr [rdx], varInteger
        shr     r9d, 4
        lea     rax, [rcx + r9]
        ret
@currency: // f=1..4; at most 15 digits, scaling cannot overflow Int64
        movd    xmm2, r10d          // preserve f during integer reduction
        mov     r10d, r9d           // n
        shl     r8d, 4
        shl     r9d, 4
        lea     rax, [rip + NumericSimdData + NUMERIC_MASK]
        pand    xmm0, [rax + r9]
        lea     rax, [rip + NumericSimdData + NUMERIC_CTRLDOT]
        pshufb  xmm0, [rax + r8]
        lea     rax, [rip + NumericSimdData + NUMERIC_JSONINT]
        sub     r9d, 16
        shr     r9d, 4
        movdqu  xmm3, [rax + r9]
        pshufb  xmm0, xmm3          // right-align n-1 digits
        pmaddubsw xmm0, [rip + NumericSimdData + NUMERIC_TEN]
        pmaddwd xmm0, [rip + NumericSimdData + NUMERIC_HUNDRED]
        packssdw xmm0, xmm0
        pmaddwd xmm0, [rip + NumericSimdData + NUMERIC_TENTHOUSAND]
        movq    rax, xmm0
        mov     r9d, eax
        shr     rax, 32
        imul    r9, r9, 100000000
        add     rax, r9
        lea     r8, [rcx + r10]
        test    rax, rax
        jz      @currencyZero
        movd    r9d, xmm2
        neg     r9d
        movsxd  r9, r9d
        lea     r10, [rip + CURRENCY_FACTOR]
        movsxd  r9, dword ptr [r10 + r9 * 4 + 16]
        imul    rax, r9             // integer Currency payload, exact
        mov     r9d, r11d
        and     r9d, 1
        neg     r9
        xor     rax, r9
        sub     rax, r9
        mov     qword ptr [rdx + 8], rax
        mov     dword ptr [rdx], varCurrency
        mov     rax, r8
        ret
@currencyZero:
        mov     qword ptr [rdx + 8], 0
        mov     dword ptr [rdx], varInteger
        mov     rax, r8
        ret
@nil:   xor     eax, eax
        ret
@longInteger:
        cmp     byte ptr [rcx], '0'
        je      @nil                // a 16-digit integer cannot start with zero
        psubb   xmm0, [rip + NumericSimdData + NUMERIC_ASCII0]
        lea     rax, [rcx + 18]
        movq    xmm2, rax
        add     rcx, 16
        xor     r10d, r10d
        jmp     @longReduce
@integerExponent:
        lea     rax, [rcx + 18]
        movq    xmm2, rax           // preserve existing digit-count limit
        add     rcx, r8             // rcx -> e/E
        cmp     r8d, 2
        jb      @integerExponentOne // fast path for common 1/2 digits
        je      @integerExponentTwo
        lea     rax, [rip + NumericSimdData + NUMERIC_JSONINT]
        movdqu  xmm3, [rax + r8]
        pshufb  xmm0, xmm3
        xor     r10d, r10d
        jmp     @longReduce
@integerExponentTwo:
        pmaddubsw xmm0, [rip + NumericSimdData + NUMERIC_TEN]
        pextrw  r9d, xmm0, 0        // mantissa = 10*d0+d1
        jmp     @integerExponentShort
@integerExponentOne:
        movd    r9d, xmm0
        movzx   r9d, r9b            // mantissa = d0
@integerExponentShort:
        xor     r10d, r10d          // decimal scale = 0
        mov     eax, 'e' - '0'      // as expected by @scalarExponent
        jmp     @scalarExponent
@longFraction:                      // also exponent after a short fraction
        or      r11d, 8             // the dot may be the last SIMD byte
        lea     rax, [rcx + 19]     // the dot is not counted as a digit
        movq    xmm2, rax
        lea     r10d, [r8 + 1]
        sub     r10d, r9d
        movsxd  r10, r10d
        add     rcx, r9
        shl     r8d, 4
        shl     r9d, 4
        lea     rax, [rip + NumericSimdData + NUMERIC_MASK]
        pand    xmm0, [rax + r9]
        lea     rax, [rip + NumericSimdData + NUMERIC_CTRLDOT]
        pshufb  xmm0, [rax + r8]
        shr     r9d, 4
        dec     r9d
        lea     rax, [rip + NumericSimdData + NUMERIC_JSONINT]
        movdqu  xmm3, [rax + r9]
        pshufb  xmm0, xmm3
@longReduce:
        pmaddubsw xmm0, [rip + NumericSimdData + NUMERIC_TEN]
        pmaddwd xmm0, [rip + NumericSimdData + NUMERIC_HUNDRED]
        packssdw xmm0, xmm0
        pmaddwd xmm0, [rip + NumericSimdData + NUMERIC_TENTHOUSAND]
        movq    rax, xmm0
        mov     r9d, eax
        shr     rax, 32
        imul    r9, r9, 100000000
        add     r9, rax
        mov     r8, 922337203685477580
        test    r11b, 8
        jnz     @scalarFraction
        jmp     @scalarInteger
@scalarStart:
        cmp     byte ptr [rcx], '-'
        jne     @scalarFirst
        inc     rcx
        or      r11d, 1
@scalarFirst:
        movzx   eax, byte ptr [rcx]
        sub     eax, 48
        cmp     eax, 9
        ja      @nil
        test    eax, eax
        jnz     @scalarInitialize
        movzx   eax, byte ptr [rcx + 1]
        sub     eax, 48
        cmp     eax, 9
        jbe     @nil
@scalarInitialize:
        lea     rax, [rcx + 18]
        movq    xmm2, rax
        xor     r9d, r9d
        xor     r10d, r10d
        mov     r8, 922337203685477580
@scalarInteger:
        movzx   eax, byte ptr [rcx]
        sub     eax, 48
        cmp     eax, 9
        ja      @scalarIntegerEnd
        cmp     r9, r8
        ja      @scalarSkipInteger
        jb      @scalarKeepInteger
        cmp     eax, 7
        jbe     @scalarKeepInteger
        cmp     eax, 8
        jne     @scalarSkipInteger
        test    r11b, 1
        jz      @scalarSkipInteger
        mov     r9, MIN_INT64        // magnitude 2^63, already negative
        inc     rcx
        movzx   eax, byte ptr [rcx]
        sub     eax, 48
        cmp     eax, 9
        jbe     @scalarSkipInteger
        jmp     @scalarIntegerEnd
@scalarKeepInteger:
        lea     r9, [r9 + r9 * 4]
        lea     r9, [rax + r9 * 2]
        inc     rcx
        jmp     @scalarInteger
@scalarSkipInteger:
        inc     rcx
        inc     r10
        movzx   eax, byte ptr [rcx]
        sub     eax, 48
        cmp     eax, 9
        jbe     @scalarSkipInteger
@scalarIntegerEnd:
        cmp     eax, -2
        jne     @scalarExponent
        inc     rcx
        test    r10, r10
        jnz     @nil
        movzx   eax, byte ptr [rcx]
        sub     eax, 48
        cmp     eax, 9
        ja      @nil
        movq    rax, xmm2
        inc     rax
        movq    xmm2, rax
@scalarFraction:
        movzx   eax, byte ptr [rcx]
        sub     eax, 48
        cmp     eax, 9
        ja      @scalarFractionEnd
        test    r9, r9
        js      @scalarDiscardFraction // MIN_INT64 sentivel
        cmp     r9, r8
        jg      @scalarDiscardFraction
        jl      @scalarKeepFraction
        cmp     eax, 7
        jbe     @scalarKeepFraction
        cmp     eax, 8
        jne     @scalarDiscardFraction
        test    r11b, 1
        jz      @scalarDiscardFraction
        mov     r9, MIN_INT64
        inc     rcx
        dec     r10
        movzx   eax, byte ptr [rcx]
        sub     eax, 48
        cmp     eax, 9
        ja      @scalarFractionEnd
        jmp     @scalarDiscardFraction
@scalarKeepFraction:
        lea     r9, [r9 + r9 * 4]
        lea     r9, [rax + r9 * 2]
        inc     rcx
        dec     r10
        jmp     @scalarFraction
@scalarDiscardFraction:
        movq    rax, xmm2
        cmp     rcx, rax
        jne     @scalarSkipFraction
        dec     rax
        movq    xmm2, rax
@scalarSkipFraction:
        inc     rcx
        movzx   eax, byte ptr [rcx]
        sub     eax, 48
        cmp     eax, 9
        jbe     @scalarSkipFraction
@scalarFractionEnd:
        cmp     eax, -2
        je      @nil
@scalarExponent:
        movq    r8, xmm2
        sub     r8, rcx
        inc     r8          // remaining digit count determines the variant type
        movq    xmm2, r8
        or      eax, 32
        cmp     eax, 53
        jne     @scalarValue
        inc     rcx
        movzx   eax, byte ptr [rcx]
        cmp     eax, '+'
        je      @scalarExponentSign
        cmp     eax, '-'
        jne     @scalarExponentFirst
        or      r11d, 4
@scalarExponentSign:
        inc     rcx
        movzx   eax, byte ptr [rcx]
@scalarExponentFirst:
        sub     eax, 48
        cmp     eax, 9
        ja      @nil
        xor     r8d, r8d
@scalarExponentDigit:
        lea     r8, [r8 + r8 * 4]
        lea     r8, [rax + r8 * 2]
        inc     rcx
        cmp     r8, $fff000
        jae     @nil
        movzx   eax, byte ptr [rcx]
        sub     eax, 48
        cmp     eax, 9
        jbe     @scalarExponentDigit
        test    r11b, 4
        jz      @scalarExponentPositive
        neg     r8
@scalarExponentPositive:
        add     r10, r8
@scalarValue:
        test    r9, r9
        jz      @scalarZero
        movq    r8, xmm2
        test    r8, r8
        js      @scalarTrimCheck
        test    r10, r10
        jnz     @scalarCurrency
        mov     eax, varInteger
        cmp     r8, 9
        ja      @scalarIntegerSign
        mov     eax, varInt64
@scalarIntegerSign:
        test    r11b, 1
        jz      @scalarIntegerStore
        test    r9, r9
        jle     @scalarIntegerStore
        neg     r9
@scalarIntegerStore:
        mov     qword ptr [rdx + 8], r9
        mov     dword ptr [rdx], eax
        mov     rax, rcx
        ret
@scalarZero:
        mov     eax, varInteger
        jmp     @scalarIntegerStore
@scalarCurrency:
        lea     rax, [r10 + 4]
        cmp     rax, 3
        ja      @scalarTrimCheck
        lea     r8, [rip + CURRENCY_MAX]
        cmp     r9, qword ptr [r8 + rax * 8]
        jg      @scalarTrimCheck
        test    r9, r9
        jns     @scalarCurrencyPositive
        test    eax, eax
        jnz     @scalarTrimCheck
        jmp     @scalarCurrencyStore
@scalarCurrencyPositive:
        test    r11b, 1
        jz      @scalarCurrencyScale
        neg     r9
@scalarCurrencyScale:
        lea     r8, [rip + CURRENCY_FACTOR]
        movsxd  rax, dword ptr [r8 + rax * 4]
        imul    r9, rax
@scalarCurrencyStore:
        mov     eax, varCurrency
        jmp     @scalarIntegerStore
@scalarTrim:
        mov     rax, r9
        mov     r8, $cccccccccccccccd
        imul    rax, r8
        ror     rax, 1
        mov     r8, $1999999999999999
        cmp     rax, r8
        ja      @scalarConvert
        mov     r9, rax
        inc     r10
@scalarTrimCheck:
        test    r10, r10
        jns     @scalarConvert
        cmp     r10, -22
        jl      @scalarTrim
        mov     rax, r9
        shr     rax, 53
        jnz      @scalarTrim
@scalarConvert:
        test    r11b, 2
        jz      @nil
        cmp     r10, -324
        jle     @nil
        lea     r8, [rip + POW10]    // r8 = POW10[]
        lea     rax, [r10 + 22]
        cmp     rax, 21
        ja      @scalarGeneral
        mov     rax, r9
        shr     rax, 53
        jnz     @scalarGeneral
        pxor    xmm0, xmm0
        cvtsi2sd xmm0, r9
        neg     r10
        divsd   xmm0, qword ptr [r8 + r10 * 8 + 31 * 8]
        jmp     @scalarSign
@scalarGeneral:
        cmp     r10, -31
        jl      @scalarSmall
        cmp     r10, 31
        jg      @scalarLarge
        movsd   xmm0, qword ptr [r8 + r10 * 8 + 31 * 8]
        jmp     @scalarMultiply
@scalarLarge:
        movq    rax, xmm2
        add     rax, 290
        cmp     r10, rax
        jge     @nil
        mov     rax, r10
        shr     rax, 5
        and     r10d, 31
        movsd   xmm0, qword ptr [r8 + rax * 8 + (34 + 31) * 8]
        mulsd   xmm0, qword ptr [r8 + r10 * 8 + 31 * 8]
        jmp     @scalarMultiply
@scalarSmall:
        neg     r10
        mov     rax, r10
        shr     rax, 5
        and     r10d, 31
        movsd   xmm0, qword ptr [r8 + rax * 8 + (45 + 31) * 8]
        divsd   xmm0, qword ptr [r8 + r10 * 8 + 31 * 8]
@scalarMultiply:
        pxor    xmm1, xmm1
        cvtsi2sd xmm1, r9
        mulsd   xmm0, xmm1
@scalarSign:
        shr     r9, 63
        xor     r11d, r9d
        and     r11d, 1
        shl     r11, 63
        movq    xmm1, r11
        xorpd   xmm0, xmm1
        movsd   qword ptr [rdx + 8], xmm0
        mov     dword ptr [rdx], varDouble
        mov     rax, rcx
end;

{$endif ASMX64NOTPIC}

procedure XorMemory(Dest, Source: PByteArray; Size: PtrInt);
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        // rcx/rdi=Dest rdx/rsi=Source r8/rdx=cnt
        test    Size, Size
        jz      @z
        sub     Source, Dest
        mov     r9, Size
        shr     Size, 4
        jnz     @by16
@0:     test    r9b, 8
        jz      @8
        mov     rax, qword ptr [Source + Dest]
        xor     qword ptr [Dest], rax
        lea     Dest, [Dest + 8]
@8:     test    r9b, 4
        jz      @4
        mov     eax, dword ptr [Source + Dest]
        xor     dword ptr [Dest], eax
        lea     Dest, [Dest + 4]
@4:     test    r9b, 2
        jz      @2
        mov     ax, word ptr [Source + Dest]
        xor     word ptr [Dest], ax
        lea     Dest, [Dest + 2]
@2:     test    r9b, 1
        jz      @z
        mov     al, byte ptr [Source + Dest]
        xor     byte ptr [Dest], al
@z:     ret
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@by16:  movups  xmm0, oword ptr [Source + Dest]
        movups  xmm1, oword ptr [Dest]
        pxor    xmm0, xmm1  // xor xmm,[mem] requires alignment
        movups  oword ptr [Dest], xmm0
        lea     Dest, [Dest + 16]
        sub     Size, 1
        jnz     @by16
        test    r9b, 15    // most common case is for a few TBlock128 = 16-bytes
        jnz     @0
end;

{$ifdef FPC} // FPC-specific functions with raw RTL access

procedure fpc_freemem; external name 'FPC_FREEMEM'; // access to RTL from asm

procedure FastAssignNew(var d; s: pointer); nostackframe; assembler;
asm
        mov     rax, qword ptr [d]
        mov     qword ptr [d], s
        test    rax, rax
        jz      @z
        lea     d, qword ptr [rax - _STRRECSIZE] // for fpc_freemem() below
        {$ifdef STRCNT32}
        cmp     dword ptr [rax - _STRCNT], 0 // refcnt=-1 for const
        jl      @z
   lock dec     dword ptr [rax - _STRCNT]
        {$else}
        cmp     qword ptr [rax - _STRCNT], 0 // refcnt=-1 for const
        jl      @z
   lock dec     qword ptr [rax - _STRCNT]
        {$endif STRCNT32}
        jbe     fpc_freemem
@z:
end;

procedure FastAssignNewNotVoid(var d; s: pointer); nostackframe; assembler;
asm
        mov     rax, qword ptr [d]
        mov     qword ptr [d], s
        lea     d, qword ptr [rax - _STRRECSIZE] // for fpc_freemem() below
        {$ifdef STRCNT32}
        cmp     dword ptr [rax - _STRCNT], 0 // refcnt=-1 for const
        jl      @z
   lock dec     dword ptr [rax - _STRCNT]
        {$else}
        cmp     qword ptr [rax - _STRCNT], 0 // refcnt=-1 for const
        jl      @z
   lock dec     qword ptr [rax - _STRCNT]
        {$endif STRCNT32}
        jbe     fpc_freemem
@z:
end;

{$else} // Delphi specific function

procedure FastStringAddRef(str: pointer); // will call compilerproc on FPC
asm
        .noframe
        test    str, str
        jz      @z
        {$ifdef STRCNT32}
        cmp     dword ptr [str - _STRCNT], 0
        jl      @z
   lock inc     dword ptr [str - _STRCNT]
        {$else}
        cmp     qword ptr [str - _STRCNT], 0
        jl      @z
   lock inc     qword ptr [str - _STRCNT]
        {$endif STRCNT32}
@z:
end;

{$endif FPC}

// following functions using AVX2 asm on FPC and Delphi XE7+
{$ifdef ASMX64AVX0}

{
  Some numbers, with CITIES_MAX=200000, deleting 1/128 entries
  first column (3..23) is the max number of indexes[] chunk to re-hash
  #abc is the number of slots in the hash table
  adjust=.. match DynArrayHashTableAdjust() time fixing the indexes
  hash=ms is the time needed to hash input (not impacted by adjusting algorithm)
  -> TDynArray.Delete move() now takes more time than the HashTable update :)
  1. naive loop
    for i := 0 to HashTableSize - 1 do
      if HashTable[i] > aArrayIndex then
        dec(HashTable[i]);
    3 #257  adjust=7.95ms 191.7MB/s hash=8us
    23 #195075  adjust=4.27s 548.6MB/s hash=2.47ms
  2. branchless pure pascal code is about 10x faster!
    3 #257  adjust=670us 2.2GB hash=8us
    23 #195075  adjust=520.85ms 4.3GB/s hash=2.45ms
  3. SSE2 simd assembly makes about 3x improvement
    3 #257  adjust=290us 5.1GB hash=8us
    23 #195075  adjust=201.53ms 11.3GB/s hash=2.44ms
  4. AVX2 simd assembly gives some additional 40% (on my Core i3 cpu)
    3 #257  adjust=262us 5.6GB hash=8us
    23 #195075  adjust=161.73ms 14.1GB/s hash=2.57ms
}

// brute force O(n) indexes fix after deletion (much faster than full re-hash)
procedure DynArrayHashTableAdjust(P: PIntegerArray; deleted: integer; count: PtrInt);
{$ifdef ABIWINX64}
var
  bak6, bak7, bak8: THash128;
asm     // Windows x64 calling convention expects to preserve XMM6-XMM15
        movups  dqword ptr [bak6], xmm6
        movups  dqword ptr [bak7], xmm7
        movups  dqword ptr [bak8], xmm8
{$else}  {$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif}
        mov     r8, rdx
        mov     rcx, rdi
        mov     rdx, rsi
{$endif ABIWINX64}
        xor     eax, eax               // reset eax high bits for setg al below
        movd    xmm0, edx              // xmm0 = 128-bit of deleted integer
        pshufd  xmm0, xmm0, 0          // broadcast to all 4 dwords in xmm0
        test    cl, 3
        jnz     @1  // paranoid: a dword dynamic array is always dword-aligned
        // ensure P is 256-bit aligned (for avx2)
@align: test    cl, 31
        jz      @ok
        cmp     dword ptr [rcx], edx
        setg    al                     // P[]>deleted -> al=1, 0 otherwise
        sub     dword ptr [rcx], eax   // branchless dec(P[])
        add     rcx, 4
        sub     r8, 1
        jmp     @align
@ok:    {$ifdef ASMX64AVX1}
        test    byte ptr [rip + X64CpuFeatures], 1 shl cpuAVX2 // also for PIC
        jz      @sse2
        vpbroadcastd ymm0, xmm0        // broadcast to all 8 dwords in ymm0
        // avx process of 128 bytes (32 indexes) per loop iteration
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@avx2:  sub      r8, 32
        vmovdqa  ymm1, [rcx]           // 4 x 256-bit process = 4 x 8 integers
        vmovdqa  ymm3, [rcx + 32]
        vmovdqa  ymm5, [rcx + 64]
        vmovdqa  ymm7, [rcx + 96]
        vpcmpgtd ymm2, ymm1, ymm0      // compare P[]>deleted -> -1, 0 otherwise
        vpcmpgtd ymm4, ymm3, ymm0
        vpcmpgtd ymm6, ymm5, ymm0
        vpcmpgtd ymm8, ymm7, ymm0
        vpaddd   ymm1, ymm1, ymm2      // adjust by adding -1 / 0
        vpaddd   ymm3, ymm3, ymm4
        vpaddd   ymm5, ymm5, ymm6
        vpaddd   ymm7, ymm7, ymm8
        vmovdqa  [rcx], ymm1
        vmovdqa  [rcx + 32], ymm3
        vmovdqa  [rcx + 64], ymm5
        vmovdqa  [rcx + 96], ymm7
        add      rcx, 128
        cmp      r8, 32
        jae      @avx2
        vzeroupper
        jmp      @2
        {$endif ASMX64AVX1}
        // SSE2 process of 64 bytes (16 indexes) per loop iteration
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@sse2:  sub     r8, 16
        movaps  xmm1, dqword [rcx]     // 4 x 128-bit process = 4 x 4 integers
        movaps  xmm3, dqword [rcx + 16]
        movaps  xmm5, dqword [rcx + 32]
        movaps  xmm7, dqword [rcx + 48]
        movaps  xmm2, xmm1             // keep copy for paddd below
        movaps  xmm4, xmm3
        movaps  xmm6, xmm5
        movaps  xmm8, xmm7
        pcmpgtd xmm1, xmm0             // quad compare P[]>deleted -> -1 / 0
        pcmpgtd xmm3, xmm0
        pcmpgtd xmm5, xmm0
        pcmpgtd xmm7, xmm0
        paddd   xmm1, xmm2             // quad adjust by adding -1 / 0
        paddd   xmm3, xmm4
        paddd   xmm5, xmm6
        paddd   xmm7, xmm8
        movaps  dqword [rcx], xmm1     // quad store back
        movaps  dqword [rcx + 16], xmm3
        movaps  dqword [rcx + 32], xmm5
        movaps  dqword [rcx + 48], xmm7
        add     rcx, 64
        cmp     r8, 16
        jae     @sse2
        jmp     @2
        // trailing indexes (never appearing within DYNARRAYHASH_PO2 range)
@1:     sub     r8, 1
        cmp     dword ptr [rcx + r8 * 4], edx
        setg    al
        sub     dword ptr [rcx + r8 * 4], eax
@2:     test    r8, r8
        jnz     @1
{$ifdef ABIWINX64}
        movups  xmm6, dqword ptr [bak6]
        movups  xmm7, dqword ptr [bak7]
        movups  xmm8, dqword ptr [bak8]
{$endif ABIWINX64}
end;

// DYNARRAYHASH_16BIT version for 16-bit HashTable[] - no AVX2 since count < 64K
procedure DynArrayHashTableAdjust16(P: PWordArray; deleted: cardinal; count: PtrInt);
{$ifdef ABIWINX64}
var
  bak6, bak7, bak8: THash128;
asm     // Windows x64 calling convention expects to preserve XMM6-XMM15
        movups  dqword ptr [bak6], xmm6
        movups  dqword ptr [bak7], xmm7
        movups  dqword ptr [bak8], xmm8
{$else} {$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif}
        mov     r8, rdx
        mov     rcx, rdi
        mov     rdx, rsi
{$endif ABIWINX64}
        mov     eax, deleted
        shl     eax, 16     // for pshufd (inline asm doesn't know about pshufw)
        or      edx, eax               // edx = 32-bit of 2x 16-bit deleted
        movq    xmm0, rdx              // xmm0 = 128-bit of 8x deleted
        pshufd  xmm0, xmm0, 0
        xor     eax, eax               // reset eax high bits for setg al below
        test    cl, 1
        jnz     @1  // paranoid: a dword dynamic array is always word-aligned
        // ensure P is 128-bit aligned (for movaps)
@align: test    cl, 15
        jz      @sse2
        cmp     word ptr [rcx], dx
        setg    al                     // P[]>deleted -> al=1, 0 otherwise
        sub     word ptr [rcx], ax     // branchless dec(P[])
        add     rcx, 2
        sub     r8, 1
        jmp     @align
        // SSE2 process of 64 bytes (32 indexes) per loop iteration
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@sse2:  sub     r8, 32
        movaps  xmm1, dqword [rcx]     // 4 x 128-bit process = 4 x 8 words
        movaps  xmm3, dqword [rcx + 16]
        movaps  xmm5, dqword [rcx + 32]
        movaps  xmm7, dqword [rcx + 48]
        movaps  xmm2, xmm1             // keep copy for paddd below
        movaps  xmm4, xmm3
        movaps  xmm6, xmm5
        movaps  xmm8, xmm7
        pcmpgtw xmm1, xmm0             // 8x compare P[]>deleted -> -1 / 0
        pcmpgtw xmm3, xmm0
        pcmpgtw xmm5, xmm0
        pcmpgtw xmm7, xmm0
        paddw   xmm1, xmm2             // 8x adjust by adding -1 / 0
        paddw   xmm3, xmm4
        paddw   xmm5, xmm6
        paddw   xmm7, xmm8
        movaps  dqword [rcx], xmm1     // 8x store back
        movaps  dqword [rcx + 16], xmm3
        movaps  dqword [rcx + 32], xmm5
        movaps  dqword [rcx + 48], xmm7
        add     rcx, 64
        cmp     r8, 32
        jae     @sse2
        jmp     @2
        // trailing indexes (never appearing within DYNARRAYHASH_PO2 range)
@1:     sub     r8, 1
        cmp     word ptr [rcx + r8 * 2], dx
        setg    al
        sub     word ptr [rcx + r8 * 2], ax
@2:     test    r8, r8
        jnz     @1
{$ifdef ABIWINX64}
        movups  xmm6, dqword ptr [bak6]
        movups  xmm7, dqword ptr [bak7]
        movups  xmm8, dqword ptr [bak8]
{$endif ABIWINX64}
end;

{$ifdef ASMX64AVX1}
// AVX2 ASM .align 32 for const is not available on Delphi :(

// adapted from https://github.com/simdjson/simdjson - Apache License 2.0
function IsValidUtf8Avx2(source: PUtf8Char; sourcelen: PtrInt): boolean;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        test    source, source
        jz      @ok
        test    sourcelen, sourcelen
        jle     @ok
        {$ifdef ABIWINX64} // Win64 ABI doesn't consider rsi/rdi as volatile
        push    rsi
        push    rdi
        {$endif ABIWINX64}
        push    rbp
        mov     r8, source
        mov     rdx, sourcelen
        mov     rsi, r8
        mov     ecx, 64
        mov     rax, rsi
        mov     rdi, rdx
        mov     rbp, rsp
        and     rsp, 0FFFFFFFFFFFFFFE0H // align stack at 32 bytes
        sub     rsp, 160
        {$ifdef ABIWINX64}
        movaps  dqword ptr [rsp + 00H], xmm6
        movaps  dqword ptr [rsp + 10H], xmm7
        movaps  dqword ptr [rsp + 20H], xmm8
        movaps  dqword ptr [rsp + 30H], xmm9
        movaps  dqword ptr [rsp + 40H], xmm10
        movaps  dqword ptr [rsp + 50H], xmm11
        movaps  dqword ptr [rsp + 60H], xmm12
        movaps  dqword ptr [rsp + 70H], xmm13
        movaps  dqword ptr [rsp + 80H], xmm14
        movaps  dqword ptr [rsp + 90H], xmm15
        sub     rsp, 100H
        {$endif ABIWINX64}
        cmp     rdx, 64
        cmovnc  rcx, rdx
        sub     rcx, 64
        je      @small
        vpxor   xmm3, xmm3, xmm3
        xor     esi, esi
        vmovdqu ymm7,  yword ptr [rip + @0f]
        vmovdqu ymm15, yword ptr [rip + @_6]
        vmovdqu ymm14, yword ptr [rip + @_7]
        vmovdqu ymm13, yword ptr [rip + @_8]
        vmovdqa ymm5, ymm3
        vmovdqa ymm2, ymm3
        // main processing loop, 64 bytes per iteration
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@loop:  vmovdqu xmm6, oword ptr [rax + rsi]
        vinserti128 ymm0, ymm6, [rax + rsi + 10H], 01H
        vmovdqu xmm6, oword ptr [rax + rsi + 20H]
        vinserti128 ymm1, ymm6, [rax + rsi + 30H], 01H
        add     rsi, 64
        vpor    ymm4, ymm1, ymm0
        vpmovmskb rdx, ymm4 // check set MSB of each 64 bytes
        test    edx, edx
        jne     @check
        vpor    ymm2, ymm5, ymm2
        vmovdqa ymm4, ymm2
        cmp     rcx, rsi
        ja      @loop
        // process trailing 0..63 bytes
@trail: sub     rdi, rsi
        jz      @ended
        add     rsi, rax
        vmovdqu xmm0, oword ptr [rip + @20]
        lea     rdx, qword ptr [rsp + 60H] // copy on stack with space padding
        sub     rsi, rdx
        vmovdqa oword ptr [rdx], xmm0
        vmovdqa oword ptr [rdx + 10H], xmm0
        vmovdqa oword ptr [rdx + 20H], xmm0
        vmovdqa oword ptr [rdx + 30H], xmm0
@by8:   sub     rdi, 8
        jb      @by1
        mov     rax, qword ptr [rsi + rdx]
        mov     qword ptr [rdx], rax
        add     rdx, 8 // in-order copy to preserve UTF-8 encoding
        jmp     @by8
@by1:   add     rdi, 8
        jz      @0
@sml:   mov     al, byte ptr [rsi + rdx]
        mov     byte ptr [rdx], al
        add     rdx, 1
        sub     rdi, 1
        jnz     @sml
@0:     vmovdqa ymm1, yword ptr [rsp + 60H]
        vmovdqa ymm2, yword ptr [rsp + 80H]
        vpor    ymm0, ymm1, ymm2
        vpmovmskb rax, ymm0 // check any set MSB
        test    eax, eax
        jne     @last
@ended: vpor    ymm5, ymm5, ymm4
@final: vptest  ymm5, ymm5
        sete    al
        vzeroupper
        {$ifdef ABIWINX64}
        add     rsp, 100H
        movaps  xmm6, dqword ptr [rsp + 00H]
        movaps  xmm7, dqword ptr [rsp + 10H]
        movaps  xmm8, dqword ptr [rsp + 20H]
        movaps  xmm9, dqword ptr [rsp + 30H]
        movaps  xmm10, dqword ptr [rsp + 40H]
        movaps  xmm11, dqword ptr [rsp + 50H]
        movaps  xmm12, dqword ptr [rsp + 60H]
        movaps  xmm13, dqword ptr [rsp + 70H]
        movaps  xmm14, dqword ptr [rsp + 80H]
        movaps  xmm15, dqword ptr [rsp + 90H]
        leave      // mov rsp,rbp + pop rbp
        pop     rdi
        pop     rsi
        {$else}
        leave
        {$endif ABIWINX64}
        ret
@ok:    mov     al, 1
        ret
@small: vpxor   xmm4, xmm4, xmm4
        xor     esi, esi
        vmovdqa ymm3, ymm4
        vmovdqa ymm5, ymm4
        jmp     @trail
        // validate UTF-8 extra bytes from main loop
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@check: vpsrlw  ymm9, ymm0, 4
        vpsrlw  ymm12, ymm1, 4
        vperm2i128 ymm3, ymm3, ymm0, 21H
        vpalignr ymm5, ymm0, ymm3, 0FH
        vpalignr ymm11, ymm0, ymm3, 0EH
        vpsubusb ymm11, ymm11, yword ptr [rip + @_9]
        vpalignr ymm3, ymm0, ymm3, 0DH
        vperm2i128 ymm0, ymm0, ymm1, 21H
        vpsubusb ymm3, ymm3, yword ptr [rip + @_10]
        vpalignr ymm8, ymm1, ymm0, 0FH
        vpsrlw  ymm10, ymm5, 4
        vpand   ymm5, ymm7, ymm5
        vpsrlw  ymm6, ymm8, 4
        vpalignr ymm4, ymm1, ymm0, 0EH
        vpsubusb ymm4, ymm4, yword ptr [rip + @_9]
        vpalignr ymm0, ymm1, ymm0, 0DH
        vpsubusb ymm0, ymm0, yword ptr [rip + @_10]
        vpand   ymm10, ymm10, ymm7
        vpand   ymm6, ymm6, ymm7
        vpand   ymm8, ymm7, ymm8
        vpor    ymm3, ymm3, ymm11
        vpor    ymm0, ymm4, ymm0
        vpxor   xmm11, xmm11, xmm11
        vpshufb ymm10, ymm15, ymm10
        vpshufb ymm5, ymm14, ymm5
        vpand   ymm9, ymm9, ymm7
        vpshufb ymm6, ymm15, ymm6
        vpshufb ymm8, ymm14, ymm8
        vpand   ymm12, ymm12, ymm7
        vpand   ymm5, ymm5, ymm10
        vpcmpgtb ymm3, ymm3, ymm11
        vpcmpgtb ymm0, ymm0, ymm11
        vpshufb ymm9, ymm13, ymm9
        vpand   ymm3, ymm3, yword ptr [rip + @_11]
        vpand   ymm0, ymm0, yword ptr [rip + @_11]
        vpshufb ymm12, ymm13, ymm12
        vpand   ymm6, ymm6, ymm8
        vpand   ymm9, ymm5, ymm9
        vpsubusb ymm5, ymm1, yword ptr [rip + @_12]
        vpand   ymm12, ymm6, ymm12
        vpxor   ymm9, ymm3, ymm9
        vmovdqa ymm3, ymm1
        vpxor   ymm12, ymm0, ymm12
        vpor    ymm9, ymm9, ymm12
        vpor    ymm2, ymm9, ymm2
        vmovdqa ymm4, ymm2
        cmp     rcx, rsi
        ja      @loop
        jmp     @trail
        // validate UTF-8 extra bytes from input ending
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@last:  vmovdqu ymm5, yword ptr [rip + @0f]
        vperm2i128 ymm3, ymm3, ymm1, 21H
        vmovdqu ymm9, yword ptr [rip + @_7]
        vpsrlw  ymm11, ymm1, 4
        vpalignr ymm0, ymm1, ymm3, 0FH
        vmovdqu ymm13, yword ptr [rip + @_10]
        vmovdqu ymm14, yword ptr [rip + @_9]
        vpsrlw  ymm6, ymm0, 4
        vpand   ymm0, ymm5, ymm0
        vpand   ymm11, ymm11, ymm5
        vmovdqu ymm7, yword ptr [rip + @_6]
        vpshufb ymm10, ymm9, ymm0
        vpalignr ymm0, ymm1, ymm3, 0EH
        vpand   ymm6, ymm6, ymm5
        vmovdqu ymm8, yword ptr [rip + @_8]
        vpalignr ymm3, ymm1, ymm3, 0DH
        vperm2i128 ymm1, ymm1, ymm2, 21H
        vpsubusb ymm0, ymm0, ymm14
        vpsubusb ymm12, ymm3, ymm13
        vpalignr ymm3, ymm2, ymm1, 0FH
        vpshufb ymm6, ymm7, ymm6
        vpsrlw  ymm15, ymm3, 4
        vpand   ymm3, ymm5, ymm3
        vpor    ymm0, ymm0, ymm12
        vpshufb ymm9, ymm9, ymm3
        vpsrlw  ymm3, ymm2, 4
        vpand   ymm15, ymm15, ymm5
        vpand   ymm5, ymm3, ymm5
        vpalignr ymm3, ymm2, ymm1, 0EH
        vpxor   xmm12, xmm12, xmm12
        vpalignr ymm1, ymm2, ymm1, 0DH
        vpsubusb ymm3, ymm3, ymm14
        vpshufb ymm11, ymm8, ymm11
        vpsubusb ymm1, ymm1, ymm13
        vpcmpgtb ymm0, ymm0, ymm12
        vpshufb ymm7, ymm7, ymm15
        vpor    ymm1, ymm3, ymm1
        vpshufb ymm8, ymm8, ymm5
        vpsubusb ymm5, ymm2, yword ptr [rip + @_12]
        vmovdqu ymm2, yword ptr [rip + @_11]
        vpcmpgtb ymm1, ymm1, ymm12
        vpand   ymm6, ymm6, ymm10
        vpand   ymm7, ymm7, ymm9
        vpand   ymm0, ymm0, ymm2
        vpand   ymm11, ymm6, ymm11
        vpand   ymm8, ymm7, ymm8
        vpxor   ymm0, ymm0, ymm11
        vpor    ymm5, ymm4, ymm5
        vpand   ymm1, ymm1, ymm2
        vpxor   ymm1, ymm1, ymm8
        vpor    ymm0, ymm0, ymm1
        vpor    ymm5, ymm0, ymm5
        jmp     @final
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@20:    dq 2020202020202020H
        dq 2020202020202020H
{$ifdef FPC} align 32 {$else} .align 16 {Delphi doesn't allow 32 :(} {$endif}
@0f:    dq 0F0F0F0F0F0F0F0FH
        dq 0F0F0F0F0F0F0F0FH
        dq 0F0F0F0F0F0F0F0FH
        dq 0F0F0F0F0F0F0F0FH
@_6:    dq 0202020202020202H
        dq 4915012180808080H
        dq 0202020202020202H
        dq 4915012180808080H
@_7:    dq 0CBCBCB8B8383A3E7H
        dq 0CBCBDBCBCBCBCBCBH
        dq 0CBCBCB8B8383A3E7H
        dq 0CBCBDBCBCBCBCBCBH
@_8:    dq 0101010101010101H
        dq 01010101BABAAEE6H
        dq 0101010101010101H
        dq 01010101BABAAEE6H
@_9:    dq 0DFDFDFDFDFDFDFDFH
        dq 0DFDFDFDFDFDFDFDFH
        dq 0DFDFDFDFDFDFDFDFH
        dq 0DFDFDFDFDFDFDFDFH
@_10:   dq 0EFEFEFEFEFEFEFEFH
        dq 0EFEFEFEFEFEFEFEFH
        dq 0EFEFEFEFEFEFEFEFH
        dq 0EFEFEFEFEFEFEFEFH
@_11:   dq 8080808080808080H
        dq 8080808080808080H
        dq 8080808080808080H
        dq 8080808080808080H
@_12:   db 0FFH, 0FFH, 0FFH, 0FFH, 0FFH, 0FFH, 0FFH, 0FFH
        db 0FFH, 0FFH, 0FFH, 0FFH, 0FFH, 0FFH, 0FFH, 0FFH
        db 0FFH, 0FFH, 0FFH, 0FFH, 0FFH, 0FFH, 0FFH, 0FFH
        db 0FFH, 0FFH, 0FFH, 0FFH, 0FFH, 0EFH, 0DFH, 0BFH
end;

// inspired by https://github.com/aklomp/base64 - BSD-2-Clause License
// - less unrolled, but (much) faster thanks to manually tuned asm

procedure Base64EncodeAvx2(var b: PAnsiChar; var blen: PtrUInt;
  var b64: PAnsiChar);
{$ifdef ABIWINX64}
var
  bak6, bak7, bak8, bak9, bak10, bak11, bak12, bak13, bak14, bak15: THash128;
asm     // Windows x64 calling convention expects to preserve XMM6-XMM15
        movups  dqword ptr [bak6], xmm6
        movups  dqword ptr [bak7], xmm7
        movups  dqword ptr [bak8], xmm8
        movups  dqword ptr [bak9], xmm9
        movups  dqword ptr [bak10], xmm10
        movups  dqword ptr [bak11], xmm11
        movups  dqword ptr [bak12], xmm12
        movups  dqword ptr [bak13], xmm13
        movups  dqword ptr [bak14], xmm14
        movups  dqword ptr [bak15], xmm15
        push    rsi         // Win64 ABI doesn't consider rsi/rdi as volatile
        push    rdi
        mov     rsi, r8     // rsi = b64
        mov     r8, rdx     // r8 = blen
        mov     rdi, rcx    // rdi = b
{$else} {$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif}
        mov     r8, rsi     // r8 = blen
        mov     rsi, rdx    // rsi = b64   rdi = b
{$endif ABIWINX64}
        mov     rcx, qword ptr [r8]
        cmp     rcx, 31
        jbe     @done
        lea     rdx, qword ptr [rcx - 4]
        vmovdqu ymm0,  yword ptr [rip + @c9]
        mov     r10, 0AAAAAAAAAAAAAAABH
        vmovdqu ymm7,  yword ptr [rip + @c10]
        mov     rax, rdx
        vmovdqu ymm5,  yword ptr [rip + @c11]
        vmovdqu ymm8,  yword ptr [rip + @c12]
        mul     r10
        vmovdqu ymm9,  yword ptr [rip + @c13]
        vmovdqu ymm10, yword ptr [rip + @c14]
        vmovdqu ymm6,  yword ptr [rip + @c16]
        vmovdqu ymm4,  yword ptr [rip + @c15]
        vmovdqu ymm11, yword ptr [rip + @c17]
        shr     rdx, 4                  // rdx = rounds = (blen - 4) / 24
        lea     rax, qword ptr [rdx + rdx * 2]
        shl     rax, 3
        sub     rcx, rax
        mov     qword ptr [r8], rcx     // blen = rounds * 24
        mov     rcx, qword ptr [rdi]    // rcx = [rdi] = b
        mov     rax, qword ptr [rsi]    // rax = [rsi] = b64
        // initial 24 bytes output process
        vmovdqu xmm3, oword ptr [rcx]
        vinserti128 ymm1, ymm3, oword ptr [rcx + 16], 1
        vpermd  ymm1, ymm0, ymm1
        vpshufb ymm1, ymm1, ymm7
        vpand   ymm0, ymm5, ymm1
        vpmulhuw ymm2, ymm0, ymm8
        vpand   ymm0, ymm9, ymm1
        vpmullw ymm0, ymm10, ymm0
        vpor    ymm0, ymm0, ymm2
        vpcmpgtb ymm2, ymm0, ymm6
        vpsubusb ymm1, ymm0, ymm4
        vpsubb  ymm1, ymm1, ymm2
        vpshufb ymm1, ymm11, ymm1
        vpaddb  ymm0, ymm1, ymm0
        vmovdqu oword ptr [rax], xmm0
        vextracti128 oword ptr [rax + 16], ymm0, 1
        add     rax, 32
        add     rcx, 20
        sub     rdx, 1
        je      @10
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
        // process 48 input bytes per loop iteration into 64 encoded bytes
@9:     cmp     rdx, 1
        je      @12
        // whole loop logic is fully interlaced to unleash future CPU potential
        vmovdqu xmm1, oword ptr [rcx]
        vmovdqu xmm3, oword ptr [rcx + 24]
        vinserti128 ymm1, ymm1, oword ptr [rcx + 16], 1
        vinserti128 ymm3, ymm3, oword ptr [rcx + 24 + 16], 1
        vpshufb ymm1, ymm1, ymm7
        vpshufb ymm3, ymm3, ymm7
        vpand   ymm0, ymm5, ymm1
        vpand   ymm12, ymm5, ymm3
        vpmulhuw ymm2, ymm0, ymm8
        vpmulhuw ymm14, ymm12, ymm8
        vpand   ymm0, ymm9, ymm1
        vpand   ymm12, ymm9, ymm3
        vpmullw ymm0, ymm10, ymm0
        vpmullw ymm12, ymm10, ymm12
        vpor    ymm0, ymm0, ymm2
        vpor    ymm12, ymm12, ymm14
        vpcmpgtb ymm2, ymm0, ymm6
        vpcmpgtb ymm15, ymm12, ymm6
        vpsubusb ymm1, ymm0, ymm4
        vpsubusb ymm14, ymm12, ymm4
        vpsubb  ymm1, ymm1, ymm2
        vpsubb  ymm14, ymm14, ymm15
        vpshufb ymm1, ymm11, ymm1
        vpshufb ymm14, ymm11, ymm14
        vpaddb  ymm0, ymm1, ymm0
        vpaddb  ymm12, ymm14, ymm12
        vmovdqu oword ptr [rax], xmm0
        vextracti128 oword ptr [rax + 16], ymm0, 1
        vmovdqu oword ptr [rax + 32], xmm12
        vextracti128 oword ptr [rax + 48], ymm12, 1
        add     rcx, 48
        add     rax, 64
        sub     rdx, 2
        jne     @9
@10:    add     rcx, 4
        mov     qword ptr [rsi], rax
        mov     qword ptr [rdi], rcx
        vzeroupper
        {$ifdef ABIWINX64}
        jmp     @done
        {$else}
        ret
        {$endif ABIWINX64}
        // trailing 24 bytes
@12:    vmovdqu xmm3, oword ptr [rcx]
        vinserti128 ymm1, ymm3, oword ptr [rcx + 16], 1
        vpshufb ymm1, ymm1, ymm7
        vpand   ymm0, ymm5, ymm1
        vpmulhuw ymm8, ymm0, ymm8
        vpand   ymm0, ymm9, ymm1
        vpmullw ymm0, ymm10, ymm0
        vpor    ymm0, ymm0, ymm8
        vpcmpgtb ymm6, ymm0, ymm6
        vpsubusb ymm4, ymm0, ymm4
        vpsubb  ymm4, ymm4, ymm6
        vpshufb ymm11, ymm11, ymm4
        vpaddb  ymm0, ymm11, ymm0
        vmovdqu oword ptr [rax], xmm0
        vextracti128 oword ptr [rax + 16], ymm0, 1
        add     rcx, 24
        add     rax, 32
        jmp     @10
{$ifdef FPC} align 32 {$else} .align 16 {Delphi doesn't allow 32 :(} {$endif}
@c9:    dq 0000000000000000H
        dq 0000000200000001H
        dq 0000000400000003H
        dq 0000000600000005H
@c10:   dq 0809070805060405H
        dq 0E0F0D0E0B0C0A0BH
        dq 0405030401020001H
        dq 0A0B090A07080607H
@c11:   dq 0FC0FC000FC0FC00H
        dq 0FC0FC000FC0FC00H
        dq 0FC0FC000FC0FC00H
        dq 0FC0FC000FC0FC00H
@c12:   dq 0400004004000040H
        dq 0400004004000040H
        dq 0400004004000040H
        dq 0400004004000040H
@c13:   dq 003F03F0003F03F0H
        dq 003F03F0003F03F0H
        dq 003F03F0003F03F0H
        dq 003F03F0003F03F0H
@c14:   dq 0100001001000010H
        dq 0100001001000010H
        dq 0100001001000010H
        dq 0100001001000010H
@c15:   dq 3333333333333333H
        dq 3333333333333333H
        dq 3333333333333333H
        dq 3333333333333333H
@c16:   dq 1919191919191919H
        dq 1919191919191919H
        dq 1919191919191919H
        dq 1919191919191919H
@c17:   dq 0FCFCFCFCFCFC4741H
        dq 0000F0EDFCFCFCFCH
        dq 0FCFCFCFCFCFC4741H
        dq 0000F0EDFCFCFCFCH
@done:  {$ifdef ABIWINX64}
        pop     rdi
        pop     rsi
        movups  xmm6, dqword ptr [bak6]
        movups  xmm7, dqword ptr [bak7]
        movups  xmm8, dqword ptr [bak8]
        movups  xmm9, dqword ptr [bak9]
        movups  xmm10, dqword ptr [bak10]
        movups  xmm11, dqword ptr [bak11]
        movups  xmm12, dqword ptr [bak12]
        movups  xmm13, dqword ptr [bak13]
        movups  xmm14, dqword ptr [bak14]
        movups  xmm15, dqword ptr [bak15]
        {$endif ABIWINX64}
end;

procedure Base64DecodeAvx2(var b64: PAnsiChar; var b64len: PtrInt;
  var b: PAnsiChar);
{$ifdef ABIWINX64}
var
  bak6, bak7, bak8, bak9, bak10, bak11, bak12: THash128;
asm     // Windows x64 calling convention expects to preserve XMM6-XMM15
        movups  dqword ptr [bak6], xmm6
        movups  dqword ptr [bak7], xmm7
        movups  dqword ptr [bak8], xmm8
        movups  dqword ptr [bak9], xmm9
        movups  dqword ptr [bak10], xmm10
        movups  dqword ptr [bak11], xmm11
        movups  dqword ptr [bak12], xmm12
        push    rsi         // Win64 ABI doesn't consider rsi/rdi as volatile
        push    rdi
        mov     rsi, rdx
        mov     rdx, r8
        mov     rdi, rcx
{$else} {$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif}
{$endif ABIWINX64}
        // rcx/rdi=b64 rdx/rsi=b64len r8/rdx=b
        // on decoding error, b64 will point to the faulty input
        mov     r8, qword ptr [rsi]
        cmp     r8, 44
        jbe     @done
        lea     r9, qword ptr [r8 - 0DH]
        vmovdqu ymm1, yword ptr [rip + @c0]
        vmovdqu ymm5, yword ptr [rip + @c1]
        mov     rax, r9
        and     r9, 0FFFFFFFFFFFFFFE0H
        vmovdqu ymm4, yword ptr [rip + @c2]
        vmovdqu ymm9, yword ptr [rip + @c3]
        sub     r8, r9
        shr     rax, 5                         // rax = rounds
        vmovdqu ymm8, yword ptr [rip + @c4]
        vmovdqu ymm3, yword ptr [rip + @c5]
        mov     qword ptr [rsi], r8            // set final b64len
        vmovdqu ymm2, yword ptr [rip + @c6]
        vmovdqu ymm7, yword ptr [rip + @c7]
        vmovdqu ymm6, yword ptr [rip + @c8]
        mov     r8, qword ptr [rdi]            // r8 = [rdi] = b64
        mov     r9, qword ptr [rdx]            // r9 = [rdx] = b
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
        // decode 32 bytes on input into 24 binary bytes per loop iteration
@1:     vmovdqu xmm0, oword ptr [r8]
        vinserti128 ymm10, ymm0, oword ptr [r8 + 16], 1
        vpsrld  ymm0, ymm10, 4
        vpand   ymm11, ymm1, ymm0
        vpand   ymm0, ymm1, ymm10
        vpshufb ymm12, ymm5, ymm11
        vpshufb ymm0, ymm4, ymm0
        vptest  ymm0, ymm12
        jnz     @err
        add     r8, 32
        vpcmpeqb ymm0, ymm10, ymm9
        vpaddb  ymm0, ymm0, ymm11
        vpshufb ymm0, ymm8, ymm0
        vpaddb  ymm0, ymm0, ymm10
        vpmaddubsw ymm0, ymm0, ymm3
        vpmaddwd ymm0, ymm0, ymm2
        vpshufb ymm0, ymm0, ymm7
        vpermd  ymm0, ymm6, ymm0
        vmovdqu oword ptr [r9], xmm0
        vextracti128 oword ptr [r9 + 16], ymm0, 1
        add     r9, 24
        sub     rax, 1
        jne     @1
        jmp     @8
@err:   shl     rax, 5
        add     qword ptr [rsi], rax // restore proper b64len on error
@8:     mov     qword ptr [rdi], r8
        mov     qword ptr [rdx], r9
        vzeroupper
        {$ifdef ABIWINX64}
        jmp     @done
        {$else}
        ret
        {$endif ABIWINX64}
{$ifdef FPC} align 32 {$else} .align 16 {Delphi doesn't allow 32 :(} {$endif}
@c0:    dq 2F2F2F2F2F2F2F2FH
        dq 2F2F2F2F2F2F2F2FH
        dq 2F2F2F2F2F2F2F2FH
        dq 2F2F2F2F2F2F2F2FH
@c1:    dq 0804080402011010H
        dq 1010101010101010H
        dq 0804080402011010H
        dq 1010101010101010H
@c2:    dq 1111111111111115H
        dq 1A1B1B1B1A131111H
        dq 1111111111111115H
        dq 1A1B1B1B1A131111H
@c3:    dq 2F2F2F2F2F2F2F2FH
        dq 2F2F2F2F2F2F2F2FH
        dq 2F2F2F2F2F2F2F2FH
        dq 2F2F2F2F2F2F2F2FH
@c4:    dq 0B9B9BFBF04131000H
        dq 0000000000000000H
        dq 0B9B9BFBF04131000H
        dq 0000000000000000H
@c5:    dq 0140014001400140H
        dq 0140014001400140H
        dq 0140014001400140H
        dq 0140014001400140H
@c6:    dq 0001100000011000H
        dq 0001100000011000H
        dq 0001100000011000H
        dq 0001100000011000H
@c7:    dq 090A040506000102H
        dq 0FFFFFFFF0C0D0E08H
        dq 090A040506000102H
        dq 0FFFFFFFF0C0D0E08H
@c8:    dq 0000000100000000H
        dq 0000000400000002H
        dq 0000000600000005H
        dq 0FFFFFFFFFFFFFFFFH
@done:  {$ifdef ABIWINX64}
        pop     rdi
        pop     rsi
        movups  xmm6, dqword ptr [bak6]
        movups  xmm7, dqword ptr [bak7]
        movups  xmm8, dqword ptr [bak8]
        movups  xmm9, dqword ptr [bak9]
        movups  xmm10, dqword ptr [bak10]
        movups  xmm11, dqword ptr [bak11]
        movups  xmm12, dqword ptr [bak12]
        {$endif ABIWINX64}
end;

{$endif ASMX64AVX1}

{$endif ASMX64AVX0} // AVX2 asm is invalid prior to Delphi XE7 (to be refined)


// functions below are always available, even on DARWIN

function SortDynArrayInteger(const A, B): integer;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        mov     r8d, dword ptr [A]
        mov     edx, dword ptr [B]
        xor     eax, eax
        xor     ecx, ecx
        cmp     r8d, edx
        setl    cl
        setg    al
        sub     eax, ecx
end;

function SortDynArrayCardinal(const A, B): integer;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        mov     ecx, dword ptr [A]
        mov     edx, dword ptr [B]
        xor     eax, eax
        cmp     ecx, edx
        seta    al
        sbb     eax, 0
end;

function SortDynArrayInt64(const A, B): integer;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        mov     r8,  qword ptr [A]
        mov     rdx, qword ptr [B]
        xor     eax, eax
        xor     ecx, ecx
        cmp     r8, rdx
        setl    cl
        setg    al
        sub     eax, ecx
end;

function SortDynArrayQWord(const A, B): integer;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        mov     rcx, qword ptr [A]
        mov     rdx, qword ptr [B]
        xor     eax, eax
        cmp     rcx, rdx
        seta    al
        sbb     eax, 0
end;

function SortDynArrayPointer(const A, B): integer;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        mov     rcx, qword ptr [A]
        mov     rdx, qword ptr [B]
        xor     eax, eax
        cmp     rcx, rdx
        seta    al
        sbb     eax, 0
end;

function SortDynArrayDouble(const A, B): integer;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        movsd   xmm0, qword ptr [A]
        movsd   xmm1, qword ptr [B]
        xor     eax, eax
        xor     edx, edx
        comisd  xmm0, xmm1
        seta    al
        setb    dl
        sub     eax, edx
end;

function SortDynArraySingle(const A, B): integer;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        movss   xmm0, dword ptr [A]
        movss   xmm1, dword ptr [B]
        xor     eax, eax
        xor     edx, edx
        comiss  xmm0, xmm1
        seta    al
        setb    dl
        sub     eax, edx
end;

function SortDynArrayAnsiString(const A, B): integer;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        // x86_64 version optimized for AnsiString/RawUtf8/RawByteString types
        mov     rax, qword ptr [A]
        mov     rdx, qword ptr [B]
        cmp     rax, rdx
        je      @z                    // A=B at pointer level
        test    rax, rdx
        jz      @maynil
@f:     movzx   ecx, byte ptr [rax]   // first char comparison
        movzx   r8d, byte ptr [rdx]   // 32-bit to avoid overflow
        sub     ecx, r8d
        je      @s
        mov     eax, ecx              // branchless execution on Quicksort
        ret
@1:     mov     eax, 1
        ret
@z:     xor     eax, eax
        ret
@maynil:test    rdx, rdx              // A or B may be ''
        jz      @1
        test    rax, rax
        jnz     @f
        dec     eax
        ret
        {$ifdef FPC}
@s:     mov     r9, qword ptr [rax - _STRLEN]   // TStrLen=SizeInt on FPC
        mov     r8, r9
        sub     r9, qword ptr [rdx - _STRLEN]   // r9 = length(A)-length(B)
        {$else}
        .align 16
@s:     mov     r9d, dword ptr [rax - _STRLEN]  // TStrLen=integer on Delphi
        mov     r8, r9
        mov     r10d, dword ptr [rdx - _STRLEN]
        sub     r9, r10                         // r9 = length(A)-length(B)
        {$endif FPC}
        adc     rcx, -1
        and     rcx, r9
        sub     rcx, r8               // rcx = -min(length(A),length(B))
        sub     rax, rcx
        sub     rdx, rcx
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@by8:   mov     r10, qword ptr [rax + rcx]  // compare 8 bytes at once
        xor     r10, qword ptr [rdx + rcx]
        jnz     @d
        add     rcx, 8
        js      @by8
@eq:    mov     eax, r9d    // all chars equal -> returns length(A)-length(B)
        ret
@d:     bsf     r10, r10    // char differs -> returns pbyte(A)^-pbyte(B)^
        shr     r10, 3
        add     rcx, r10
        jns     @eq
        movzx   eax, byte ptr [rax + rcx]
        movzx   edx, byte ptr [rdx + rcx]
        sub     eax, edx
end; // note: SSE4.2 read up to 16 bytes after buffer, this version won't

function Hash32(Data: PCardinalArray; Len: integer): cardinal;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif}
        xor     eax, eax
        xor     r9d, r9d
        test    Data, Data
        jz      @z
        {$ifdef ABIWINX64}  // rcx/rdi=Data edx/esi=Len
        mov     r8, rdx
        shr     r8, 4
        {$else}
        mov     edx, esi
        shr     esi, 4
        {$endif ABIWINX64}
        jz      @by4
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@by16:  add     eax, dword ptr [Data]
        add     r9d, eax
        add     eax, dword ptr [Data + 4]
        add     r9d, eax
        add     eax, dword ptr [Data + 8]
        add     r9d, eax
        add     eax, dword ptr [Data + 12]
        add     r9d, eax
        add     Data, 16
        {$ifdef ABIWINX64}
        sub     r8d, 1
        {$else}
        sub     esi, 1
        {$endif ABIWINX64}
        jnz     @by16
@by4:   mov     dh, dl
        and     dl, 15
        jz      @0
        shr     dl, 2
        jz      @rem
@4:     add     eax, dword ptr [Data]
        add     r9d, eax
        add     Data, 4
        dec     dl
        jnz     @4
@rem:   and     dh, 3
        jz      @0
        dec     dh
        jz      @1
        dec     dh
        jz      @2
        mov     ecx, dword ptr [Data]
        and     ecx, $ffffff
        jmp     @e
@2:     movzx   ecx, word ptr [Data]
        jmp     @e
@1:     movzx   ecx, byte ptr [Data]
@e:     add     eax, ecx
@0:     add     r9d, eax
        shl     r9d, 16
        xor     eax, r9d
@z:
end;

function xxHash32(crc: cardinal; P: PAnsiChar; len: cardinal): cardinal;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe{$endif}
        {$ifdef ABISYSVX64} // crc=rdi P=rsi len=rdx
        mov     r8, rdi
        mov     rcx, rsi
        {$else} // crc=r8 P=rcx len=rdx
        mov     r10, r8
        mov     r8, rcx
        mov     rcx, rdx
        mov     rdx, r10
        push    rsi   // Win64 expects those registers to be preserved
        push    rdi
        {$endif ABISYSVX64}
        // P=r8 len=rcx crc=rdx
        push    r12
        push    rbx
        mov     r12d, -1640531535
        lea     r10, [rcx + rdx]
        lea     eax, [r8 + 165667B1H]
        cmp     rdx, 15
        jbe     @2
        lea     rsi, [r10 - 16]
        lea     ebx, [r8 + 24234428H]
        lea     edi, [r8 - 7A143589H]
        lea     eax, [r8 + 61C8864FH]
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@1:     imul    r9d, dword ptr [rcx], -2048144777
        add     rcx, 16
        imul    r11d, dword ptr [rcx - 12], -2048144777
        add     ebx, r9d
        lea     r9d, [r11 + rdi]
        rol     ebx, 13
        rol     r9d, 13
        imul    ebx, r12d
        imul    edi, r9d, -1640531535
        imul    r9d, dword ptr [rcx - 8], -2048144777
        add     r8d, r9d
        imul    r9d, dword ptr [rcx - 4], -2048144777
        rol     r8d, 13
        imul    r8d, r12d
        add     eax, r9d
        rol     eax, 13
        imul    eax, r12d
        cmp     rsi, rcx
        jnc     @1
        rol     edi, 7
        rol     ebx, 1
        rol     r8d, 12
        mov     r9d, edi
        ror     eax, 14
        add     r9d, ebx
        add     r8d, r9d
        add     eax, r8d
@2:     lea     r9, [rcx+4H]
        add     eax, edx
        cmp     r10, r9
        jc      @4
        mov     r8, r9
@3:     imul    edx, dword ptr [r8 - 4], -1028477379
        add     r8, 4
        add     eax, edx
        ror     eax, 15
        imul    eax, 668265263
        cmp     r10, r8
        jnc     @3
        lea     rdx, [r10 - 4]
        sub     rdx, rcx
        mov     rcx, rdx
        and     rcx, 0FFFFFFFFFFFFFFFCH
        add     rcx, r9
@4:     cmp     r10, rcx
        jbe     @6
@5:     movzx   edx, byte ptr [rcx]
        add     rcx, 1
        imul    edx, 374761393
        add     eax, edx
        rol     eax, 11
        imul    eax, r12d
        cmp     r10, rcx
        jnz     @5
@6:     mov     edx, eax
        shr     edx, 15
        xor     eax, edx
        imul    eax, -2048144777
        mov     edx, eax
        shr     edx, 13
        xor     eax, edx
        imul    eax, -1028477379
        mov     edx, eax
        shr     edx, 16
        xor     eax, edx
        pop     rbx
        pop     r12
        {$ifndef ABISYSVX64}
        pop     rdi
        pop     rsi
        {$endif ABISYSVX64}
end;

function GetBitsCountPas(value: PtrInt): PtrInt;
{$ifdef FPC} assembler; nostackframe; asm {$else} asm .noframe {$endif}
        mov     rax, value
        mov     rdx, value
        shr     rax, 1
        mov     rcx, $5555555555555555
        mov     r8,  $3333333333333333
        mov     r10, $0f0f0f0f0f0f0f0f
        mov     r11, $0101010101010101
        and     rax, rcx
        sub     rdx, rax
        mov     rax, rdx
        shr     rdx, 2
        and     rax, r8
        and     rdx, r8
        add     rax, rdx
        mov     rdx, rax
        shr     rax, 4
        add     rax, rdx
        and     rax, r10
        imul    rax, r11
        shr     rax, 56
end;

procedure mul64x64(const left, right: QWord; out product: THash128Rec);
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif}
        // uses built-in 64-bit -> 128-bit multiplication
        {$ifdef ABIWINX64}
        mov     rax, rcx
        mul     rdx
        {$else}
        mov     r8, rdx
        mov     rax, rdi
        mul     rsi
        {$endif ABIWINX64}
        mov     qword ptr [r8], rax
        mov     qword ptr [r8 + 8], rdx
end;

function bswap32(a: cardinal): cardinal;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        mov     eax, a
        bswap   eax
end;

procedure bswap32array(a: PCardinalArray; n: PtrInt);
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
@1:     mov     eax, dword ptr [a]
        bswap   eax
        mov     dword ptr [a], eax
        add     a, 4
        sub     n, 1
        jnz     @1
end;

function bswap64(const a: QWord): QWord;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        mov     rax, a
        bswap   rax
end;

procedure bswap64array(a, b: PQWordArray; n: PtrInt);
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
@1:     mov     rax, qword ptr [a]
        bswap   rax
        mov     qword ptr [b], rax
        add     a, 8
        add     b, 8
        sub     n, 1
        jnz @1
end;

function StrLen(S: pointer): PtrInt;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        // from GPL strlen64.asm by Agner Fog - www.agner.org/optimize
        {$ifdef ABIWINX64}
        mov     rax, rcx             // get pointer to string from rcx
        mov     r8,  rcx             // copy pointer
        test    rcx, rcx
        {$else}
        mov     rax, rdi
        mov     rcx, rdi
        mov     r8,  rdi
        test    rdi, rdi
        {$endif ABIWINX64}
        jz      @null                // returns 0 if S=nil
        // rax=s,ecx=32-bit of s
        pxor    xmm0, xmm0           // set to zero
        and     ecx, 15              // lower 4 bits indicate misalignment
        and     rax, -16             // align pointer by 16
        // will never read outside a memory page boundary, so won't trigger GPF
        movaps  xmm1, [rax]          // read from nearest preceding boundary
        pcmpeqb xmm1, xmm0           // compare 16 bytes with zero into 00/ff
        pmovmskb edx, xmm1           // get one bit for each byte result
        shr     edx, cl              // shift out false bits
        shl     edx, cl              // shift back again
        bsf     edx, edx             // find first 1-bit
        jnz     @found
        // Main loop, search 16 bytes at a time
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@by16:  add     rax, 16              // increment pointer by 16
        movaps  xmm1, [rax]          // read 16 bytes aligned
        pcmpeqb xmm1, xmm0           // compare 16 bytes with zero into 00/ff
        pmovmskb edx, xmm1           // get one bit for each byte result
        bsf     edx, edx             // find first 1-bit
        // (moving the bsf out of the loop and using test here would be faster
        // for long strings on old processors, but we are assuming that most
        // strings are short, and newer processors have higher priority)
        jz      @by16                // loop if not found
@found: // Zero-byte found. Compute string length
        sub     rax, r8              // subtract start address
        add     rax, rdx             // add byte index
@null:
end;

function StrLenW(S: PWideChar): PtrInt;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif}
        // PWideChar SSE2 version by AB
        {$ifdef ABIWINX64}
        mov     rax, rcx
        mov     r8,  rcx
        test    rcx, rcx
        {$else}
        mov     rax, rdi
        mov     rcx, rdi
        mov     r8,  rdi
        test    rdi, rdi
        {$endif}
        jz      @null
        test    al, 1
        jnz     @unal          // unaligned input (paranoid)
        pxor    xmm0, xmm0
        and     ecx, 15        // align to 16 bytes
        and     rax, -16
        movaps  xmm1, [rax]    // read from nearest preceding boundary
        pcmpeqw xmm1, xmm0     // compare 16 bytes with zero into 0000/ffff
        pmovmskb edx, xmm1
        shr     edx, cl        // mask out leading bytes before original pointer
        shl     edx, cl
        bsf     edx, edx       // first zero word index
        jnz     @found
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@loop:  add     rax, 16
        movaps  xmm1, [rax]
        pcmpeqw xmm1, xmm0     // compare 16 bytes with zero into 0000/ffff
        pmovmskb edx, xmm1
        bsf     edx, edx
        jz      @loop          // continue until zero found
@found: sub     rax, r8        // byte distance from start
        add     rax, rdx       // add byte index of match
        shr     rax, 1         // convert bytes into WideChar count
@null:  ret
@unal:  xor     rdx, rdx       // unaligned search - almost never called
@by1:   cmp     word ptr [rax], dx
        jz      @found
        add     rax, 2
        jmp     @by1
end;

function PosChar(Str: PUtf8Char; Chr: AnsiChar): PUtf8Char;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        // fast SSE2 version searching for both Chr and #0 over 16 bytes at once
        {$ifdef ABIWINX64}
        movzx   edx, dl
        mov     rax, rcx             // get pointer to string from rcx
        imul    edx, $01010101
        test    rcx, rcx
        {$else}
        imul    edx, esi, $01010101
        mov     rax, rdi
        mov     ecx, edi
        test    rdi, rdi
        {$endif ABIWINX64}
        jz      @null                // returns 0 if S=nil
        movd    xmm1, edx
        // rax=Str, ecx=32-bit of Str, xmm1=Chr
        pxor    xmm0, xmm0           // set xmm0 to zero
        pshufd  xmm1, xmm1, 0        // set Chr into all bytes of xmm1
        and     ecx, 15              // lower 4 bits indicate misalignment
        and     rax, -16             // align pointer by 16
        // will never read outside a memory page boundary, so won't trigger GPF
        movaps  xmm2, [rax]          // read from nearest preceding boundary
        movaps  xmm3, xmm2
        pcmpeqb xmm2, xmm0           // compare 16 bytes with zero into 00/ff
        pcmpeqb xmm3, xmm1           // compare 16 bytes with Chr  into 00/ff
        por     xmm2, xmm3
        pmovmskb edx, xmm2           // get one bit for each byte result
        shr     edx, cl              // shift out false bits
        shl     edx, cl              // shift back again
        bsf     edx, edx             // find first 1-bit
        jnz     @L2                  // found
        // Main loop, search 16 bytes at a time
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@L1:    add     rax, 16              // increment pointer by 16
        movaps  xmm2, [rax]          // read 16 bytes aligned
        movaps  xmm3, xmm2
        pcmpeqb xmm2, xmm0           // compare 16 bytes with zero into 00/ff
        pcmpeqb xmm3, xmm1           // compare 16 bytes with Chr  into 00/ff
        por     xmm2, xmm3
        pmovmskb edx, xmm2           // get one bit for each byte result
        bsf     edx, edx             // find first 1-bit
        // (moving the bsf out of the loop and using test here would be faster
        // for long strings on old processors, but we are assuming that most
        // strings are short, and newer processors have higher priority)
        jz      @L1                  // loop if not found
@L2:    // Zero or Chr byte found
        add     rax, rdx             // add byte index for rax = match address
        cmp     byte ptr [rax], 0
        jz      @z                   // return nil if zero was reached
@null:  ret
@z:     xor     eax, eax
end;

function PosChar0(Str: PUtf8Char; Chr: AnsiChar): PUtf8Char;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        // fast SSE2 version searching for both Chr and #0 over 16 bytes at once
        {$ifdef ABIWINX64}
        movzx   edx, dl
        mov     rax, rcx             // get pointer to string from rcx
        imul    edx, $01010101
        test    rcx, rcx
        {$else}
        imul    edx, esi, $01010101
        mov     rax, rdi
        mov     ecx, edi
        test    rdi, rdi
        {$endif ABIWINX64}
        jz      @null                // returns 0 if S=nil
        movd    xmm1, edx
        // rax=Str, ecx=32-bit of Str, xmm1=Chr
        pxor    xmm0, xmm0           // set xmm0 to zero
        pshufd  xmm1, xmm1, 0        // set Chr into all bytes of xmm1
        and     ecx, 15              // lower 4 bits indicate misalignment
        and     rax, -16             // align pointer by 16
        // will never read outside a memory page boundary, so won't trigger GPF
        movaps  xmm2, [rax]          // read from nearest preceding boundary
        movaps  xmm3, xmm2
        pcmpeqb xmm2, xmm0           // compare 16 bytes with zero into 00/ff
        pcmpeqb xmm3, xmm1           // compare 16 bytes with Chr  into 00/ff
        por     xmm2, xmm3
        pmovmskb edx, xmm2           // get one bit for each byte result
        shr     edx, cl              // shift out false bits
        shl     edx, cl              // shift back again
        bsf     edx, edx             // find first 1-bit
        jnz     @L2                  // found
        // Main loop, search 16 bytes at a time
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@L1:    add     rax, 16              // increment pointer by 16
        movaps  xmm2, [rax]          // read 16 bytes aligned
        movaps  xmm3, xmm2
        pcmpeqb xmm2, xmm0           // compare 16 bytes with zero into 00/ff
        pcmpeqb xmm3, xmm1           // compare 16 bytes with Chr  into 00/ff
        por     xmm2, xmm3
        pmovmskb edx, xmm2           // get one bit for each byte result
        bsf     edx, edx             // find first 1-bit
        // (moving the bsf out of the loop and using test here would be faster
        // for long strings on old processors, but we are assuming that most
        // strings are short, and newer processors have higher priority)
        jz      @L1                  // loop if not found
@L2:    // Zero or Chr byte found
        add     rax, rdx             // add byte index for rax = match address
@null:
end;

function BufferLineLength(Text, TextEnd: PUtf8Char): PtrInt;
{$ifdef FPC} nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        {$ifdef ABIWINX64} // Win64 ABI to System-V ABI
        push    rsi
        push    rdi
        mov     rdi, rcx
        mov     rsi, rdx
        {$endif ABIWINX64}
        mov     r8, rsi
        sub     r8, rdi            // rdi=Text, rsi=TextEnd, r8=TextLen
        jz      @fail
        mov     ecx, edi
        movaps  xmm0, [rip + @for10]
        movaps  xmm1, [rip + @for13]
        and     rdi, -16           // check first aligned 16 bytes
        and     ecx, 15            // lower cl 4 bits indicate misalignment
        movaps  xmm2, [rdi]
        movaps  xmm3, xmm2
        pcmpeqb xmm2, xmm0
        pcmpeqb xmm3, xmm1
        por     xmm3, xmm2         // compare 16 bytes with #10/#13 into 00/ff
        pmovmskb eax, xmm3
        shr     eax, cl            // shift out unaligned bytes
        bsf     eax, eax
        jz      @main
        add     rax, rcx
        add     rax, rdi
        sub     rax, rsi
        jae     @fail              // don't exceed TextEnd
        add     rax, r8 // rax = TextFound - TextEnd + (TextEnd - Text) = offset
        {$ifdef ABIWINX64}
        pop     rdi
        pop     rsi
        {$endif ABIWINX64}
        ret                        // branchless for small lines
@main:  add     rdi, 16
        sub     rdi, rsi
        jae     @fail
        jmp     @by16
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@for10: dq      $0a0a0a0a0a0a0a0a
        dq      $0a0a0a0a0a0a0a0a
@for13: dq      $0d0d0d0d0d0d0d0d
        dq      $0d0d0d0d0d0d0d0d
@by16:  movaps  xmm2, [rdi + rsi]  // check 16 bytes per loop
        movaps  xmm3, xmm2
        pcmpeqb xmm2, xmm0
        pcmpeqb xmm3, xmm1
        por     xmm3, xmm2
        pmovmskb eax, xmm3
        test    eax, eax
        jnz     @found
        add     rdi, 16
        jnc     @by16
@fail:  mov     rax, r8            // returns TextLen if no CR/LF found
        {$ifdef ABIWINX64}
        pop     rdi
        pop     rsi
        {$endif ABIWINX64}
        ret
@found: bsf     eax, eax
        add     rax, rdi
        jc      @fail
        add     rax, r8
        {$ifdef ABIWINX64}
        pop     rdi
        pop     rsi
        {$endif ABIWINX64}
end;

function ByteScanIndexAsm(P: PByteArray; Count: PtrInt; Value: byte): PtrInt;
{$ifdef FPC} assembler; nostackframe; asm {$else} asm .noframe {$endif}
        {$ifdef ABIWINX64}
        movzx   eax, r8b
        mov     r8, rcx
        test    rdx, rdx
        {$else}
        movzx   eax, dl
        mov     rcx, rdi
        mov     r8, rdi
        mov     rdx, rsi
        test    rsi, rsi
        {$endif ABIWINX64}
        jbe     @no
        // eax=Value, rcx=P rdx=Count
        imul    eax, $01010101
        and     rcx, -16
        movd    xmm1, eax
        movaps  xmm0, [rcx]      // check first aligned 16 bytes
        add     rcx, 16
        pshufd  xmm1, xmm1, 0
        sub     rcx, r8
        pcmpeqb xmm0, xmm1
        pmovmskb eax, xmm0
        shl     eax, cl
        and     eax, $FFFF0000
        shr     eax, cl
        jnz     @fnd
        cmp     rdx, rcx
        jbe     @no
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@by16:  movaps  xmm0, [r8 + rcx]  // next 16 bytes
        add     rcx, 16
        pcmpeqb xmm0, xmm1
        pmovmskb eax, xmm0
        test    eax, eax
        jnz     @fnd
        cmp     rdx, rcx
        ja      @by16
@no:    or      rax, -1
        ret
@fnd:   bsf     eax, eax
        lea     rax, qword ptr [rcx + rax - 16]
        cmp     rdx, rax
        jbe     @no
end;

function WordScanIndex(P: PWordArray; Count: PtrInt; Value: word): PtrInt;
{$ifdef FPC} assembler; nostackframe; asm {$else} asm .noframe {$endif}
        {$ifdef ABIWINX64}
        movzx   eax, r8w
        mov     r8, rcx
        test    rdx, rdx
        {$else}
        movzx   eax, dx
        mov     rcx, rdi
        mov     r8, rdi
        mov     rdx, rsi
        test    rsi, rsi
        {$endif ABIWINX64}
        jbe     @no
        test    rcx, 1
        jnz     @unal
        // eax=Value, rcx=P rdx=Count
        movd    xmm1, eax
        and     rcx, -16
        punpcklwd xmm1, xmm1
        movaps  xmm0, [rcx]      // check first aligned 16 bytes
        add     rcx, 16
        pshufd  xmm1, xmm1, 0
        sub     rcx, r8
        pcmpeqw xmm0, xmm1
        pmovmskb eax, xmm0
        shl     eax, cl
        and     eax, $FFFF0000
        shr     eax, cl
        shr     ecx, 1
        bsf     eax, eax
        jnz     @fnd
        cmp     rdx, rcx
        jbe     @no
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@by16:  movaps  xmm0, [r8 + rcx * 2]  // next 16 bytes
        add     rcx, 8
        pcmpeqw xmm0, xmm1
        pmovmskb eax, xmm0
        bsf     eax, eax
        jnz     @fnd
        cmp     rdx, rcx
        ja      @by16
@no:    or      rax, -1
        ret
        bsf     eax, eax
@fnd:   shr     eax, 1
        lea     rax, qword ptr [rcx + rax - 8]
        cmp     rdx, rax
        jbe     @no
        ret
        // 16bit-unaligned loop (hardly called)
{$ifdef FPC} align 8 {$else} .align 8 {$endif}
@unal:  lea     rcx, [rcx + rdx * 2]
        neg     rdx
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@unals: cmp     word ptr [rcx + rdx * 2], ax
        jz      @unale
        add     rdx, 1
        jnz     @unals
        jmp     @no
@unale: lea     rax, [rcx + rdx * 2]
        sub     rax, r8
        shr     rax, 1
end;

function IntegerScanIndex(P: PCardinalArray; Count: PtrInt; Value: cardinal): PtrInt;
{$ifdef FPC} assembler; nostackframe; asm {$else} asm .noframe {$endif}
        {$ifdef ABIWINX64}
        mov     eax, r8d
        movd    xmm1, r8d
        mov     r8, rcx
        test    rdx, rdx
        {$else}
        mov     eax, edx
        movd    xmm1, edx
        mov     rcx, rdi
        mov     r8, rdi
        mov     rdx, rsi
        test    rsi, rsi
        {$endif ABIWINX64}
        jbe     @no
        test    rcx, 3
        jnz     @unal
        // eax=Value, rcx=P rdx=Count
        and     rcx, -16
        movaps  xmm0, [rcx]      // check first aligned 16 bytes
        add     rcx, 16
        pshufd  xmm1, xmm1, 0
        sub     rcx, r8
        pcmpeqd xmm0, xmm1
        pmovmskb eax, xmm0
        shl     eax, cl
        and     eax, $FFFF0000
        shr     eax, cl
        shr     ecx, 2
        bsf     eax, eax
        jnz     @fnd
        cmp     rdx, rcx
        jbe     @no
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@by16:  movaps  xmm0, [r8 + rcx * 4]  // next 16 bytes
        add     rcx, 4
        pcmpeqd xmm0, xmm1
        pmovmskb eax, xmm0
        bsf     eax, eax
        jnz     @fnd
        cmp     rdx, rcx
        ja      @by16
@no:    or      rax, -1
        ret
        bsf     eax, eax
@fnd:   shr     eax, 2
        lea     rax, qword ptr [rcx + rax - 4]
        cmp     rdx, rax
        jbe     @no
        ret
        // 32bit-unaligned loop (hardly called)
{$ifdef FPC} align 8 {$else} .align 8 {$endif}
@unal:  lea     rcx, [rcx + rdx * 4]
        neg     rdx
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@unals: cmp     dword ptr [rcx + rdx * 4], eax
        jz      @unale
        add     rdx, 1
        jnz     @unals
        jmp     @no
@unale: lea     rax, [rcx + rdx * 4]
        sub     rax, r8
        shr     rax, 2
end;

function MemCmp(P1, P2: PByteArray; L: PtrInt): integer;
{$ifdef FPC} assembler; nostackframe; asm {$else} asm .noframe {$endif}
// from GPL memcmp64.asm by Agner Fog - www.agner.org/optimize
          add     P1, L    // use negative index from end of memory block
          add     P2, L
          neg     L
          jge     @eq
          mov     r9d, $FFFF             // 16 bits mask = 16 bytes
          cmp     L, -16
          ja      @sml
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@by16:    // loop comparing 16 bytes
          movups  xmm1, oword ptr [P1 + L]
          movups  xmm2, oword ptr [P2 + L]
          pcmpeqb xmm1, xmm2             // compare 16 bytes (128-bit)
          pmovmskb eax, xmm1             // get byte mask
          xor     eax, r9d               // not ax
          jnz     @diff                  // difference found
          add     L, 16
          jz      @eq                    // finished, equal
          cmp     L, -16
          jna     @by16                  // next 16 bytes
          jmp     @sml
@diff:    // difference found: find position
          bsf     eax, eax
          add     L, rax
@last:    movzx   eax, byte ptr [P1 + L]
          movzx   r9d, byte ptr [P2 + L]
          sub     eax, r9d               // return result
          ret
@eq:      // equal
          xor     eax, eax
          ret
@sml:     // less than 16 bytes left
          cmp     L, -8
          ja      @less8
          // compare 8 bytes
          movq    xmm1, qword ptr [P1 + L]
          movq    xmm2, qword ptr [P2 + L]
          pcmpeqb xmm1, xmm2             // compare 8 bytes
          pmovmskb eax, xmm1             // get byte mask
          xor     eax, r9d               // not ax
          jnz     @diff                  // difference found
          add     L, 8
          jz      @eq
@less8:   // less than 8 bytes left
          cmp     L, -4
          ja      @less4
          // compare 4 bytes
          movd    xmm1, dword ptr [P1 + L]
          movd    xmm2, dword ptr [P2 + L]
          pcmpeqb xmm1, xmm2             // compare 4 bytes
          pmovmskb eax, xmm1             // get byte mask
          xor     eax, r9d               // not ax
          jnz     @diff                  // difference found
          add     L, 4
          jz      @eq
@less4:   // less than 4 bytes left
          cmp     L, -2
          ja      @less2
          movzx   eax, word ptr [P1 + L]
          movzx   r9d, word ptr [P2 + L]
          sub     eax, r9d
          jnz     @last2                 // difference in byte 0 or 1
          add     L, 2
          jz      @eq
@less2:   // less than 2 bytes left
          test    L, L
          jz      @eq                    // no bytes left
          jmp     @last                  // one byte left
@last2:   // difference in byte 0 or 1
          neg     al
          sbb     L, -1                  // add 1 to L if al == 0
          jmp     @last
end;

function FastFindWordSorted(P: PWordArray; R: PtrInt; Value: Word): PtrInt;
{$ifdef FPC} assembler; nostackframe; asm {$else} asm .noframe {$endif}
        {$ifdef ABIWINX64}
        push    rdi
        mov     rdi, P  // rdi=P - we use ecx to read the word ptr value
        {$endif ABIWINX64}
        xor     r9, r9  // r9=L rax=result
        test    R, R
        jl      @ko
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@s:     lea     rax, [r9 + R]
        shr     rax, 1
        lea     r10, qword ptr [rax - 1] // branchless loop
        lea     r11, qword ptr [rax + 1]
        movzx   ecx, word ptr [rdi + rax * 2]
        {$ifdef ABIWINX64}
        cmp     ecx, r8d
        {$else}
        cmp     ecx, edx // 'cmp cx,Value' is silently rejected by Darwin asm
        {$endif ABIWINX64}
        je      @ok
        cmovg   R, r10
        cmovl   r9, r11
        cmp     r9, R
        jle     @s
@ko:    or      rax, -1
@ok:    {$ifdef ABIWINX64}
        pop     rdi
        {$endif ABIWINX64}
end;

function FastFindIntegerSorted(P: PIntegerArray; R: PtrInt; Value: integer): PtrInt;
{$ifdef FPC} assembler; nostackframe; asm {$else} asm .noframe {$endif}
        xor     r9, r9  // r9=L rax=result
        test    R, R
        jl      @ko
        lea     rax, [r9 + R]
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@s:     shr     rax, 1
        lea     r10, qword ptr [rax - 1]  // efficient branchless binary search
        lea     r11, qword ptr [rax + 1]
        cmp     Value, dword ptr [P + rax * 4]
        je      @ok
        cmovl   R, r10
        cmovg   r9, r11
        lea     rax, [r9 + R]
        cmp     r9, R
        jle     @s
@ko:    or      rax, -1
@ok:
end;

function FastFindInt64Sorted(P: PInt64Array; R: PtrInt; const Value: Int64): PtrInt;
{$ifdef FPC} assembler; nostackframe; asm {$else} asm .noframe {$endif}
        xor     r9, r9  // r9=L rax=result
        test    R, R
        jl      @ko
        lea     rax, [r9 + R]
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@s:     shr     rax, 1
        lea     r10, qword ptr [rax - 1]  // efficient branchless binary search
        lea     r11, qword ptr [rax + 1]
        cmp     Value, qword ptr [P + rax * 8]
        je      @ok
        cmovl   R, r10
        cmovg   r9, r11
        lea     rax, [r9 + R]
        cmp     r9, R
        jle     @s
@ko:    or      rax, -1
@ok:
end;

function GetBitsCountSse42(value: PtrInt): PtrInt;
{$ifdef FPC} assembler; nostackframe;
asm
        popcnt  rax, value
{$else} // oldest Delphi don't support this opcode
asm     .noframe
        {$ifdef ABIWINX64}
        db $f3,$48,$0f,$B8,$c1
        {$else}
        db $f3,$48,$0f,$B8,$c7
        {$endif ABIWINX64}
{$endif FPC}
end;

function crc32cby4sse42(crc, value: cardinal): cardinal;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        mov     eax, crc
        crc32   eax, value
end;

procedure crcblocksse42(crc128, data128: PBlock128);
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        mov     eax,  dword ptr [crc128] // we can't use two qword ptr here
        mov     r8d,  dword ptr [crc128 + 4]
        mov     r9d,  dword ptr [crc128 + 8]
        mov     r10d, dword ptr [crc128 + 12]
        crc32   eax,  dword ptr [data128]
        crc32   r8d,  dword ptr [data128 + 4]
        crc32   r9d,  dword ptr [data128 + 8]
        crc32   r10d, dword ptr [data128 + 12]
        mov     dword ptr [crc128],      eax
        mov     dword ptr [crc128 + 4],  r8d
        mov     dword ptr [crc128 + 8],  r9d
        mov     dword ptr [crc128 + 12], r10d
end;

procedure crcblockssse42(crc128, data128: PBlock128; count: integer);
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        test    count, count
        jle     @z
        mov     rax, data128
        {$ifdef ABIWINX64}
        mov     rdx, rcx
        mov     ecx, r8d
        {$else}
        mov     ecx, edx
        mov     rdx, rdi
        {$endif ABIWINX64}
        mov     r8d,  dword ptr [rdx] // we can't use qword ptr here
        mov     r9d,  dword ptr [rdx + 4]
        mov     r10d, dword ptr [rdx + 8]
        mov     r11d, dword ptr [rdx + 12]
{$ifdef FPC} align 16 {$else} .align 16 {$endif}
@s:     crc32   r8d,  dword ptr [rax]
        crc32   r9d,  dword ptr [rax + 4]
        crc32   r10d, dword ptr [rax + 8]
        crc32   r11d, dword ptr [rax + 12]
        add     rax, 16
        sub     ecx, 1
        jnz     @s
        mov     dword ptr [rdx], r8d
        mov     dword ptr [rdx + 4], r9d
        mov     dword ptr [rdx + 8], r10d
        mov     dword ptr [rdx + 12], r11d
@z:
end;

function crc32csse42(crc: cardinal; buf: PAnsiChar; len: cardinal): cardinal;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        mov     eax, crc
        test    len, len
        jz      @z
        test    buf, buf
        jz      @z
        not     eax
        mov     ecx, len
        shr     len, 3
        jnz     @by8   // no read alignment care needed
@0:     test    cl, 4
        jz      @4
        crc32   eax, dword ptr [buf]
        add     buf, 4
@4:     test    cl, 2
        jz      @2
        crc32   eax, word ptr [buf]
        add     buf, 2
@2:     test    cl, 1
        jz      @1
        crc32   eax, byte ptr [buf]
@1:     not     eax
@z:     ret
        {$ifdef FPC}
        align 16                     // loop within 15 bytes of aligned code
@by8:   crc32   rax, qword ptr [buf] // hash 8 bytes per loop
        {$else}
        .align 16
@by8:   db $F2,$48,$0F,$38,$F1,$02 // circumvent Delphi inline asm compiler bug
        {$endif FPC}
        add     buf, 8
        sub     len, 1
        jnz     @by8
        jmp     @0
end;

// used for DefaultHasher/InterningHasher before Delphi XE7 with len<256 bytes
function hashsse42(seed: cardinal; buf: PAnsiChar; len: cardinal): cardinal;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        mov     eax, seed // seed, not crc
        mov     ecx, len
        test    len, len
        jz      @z
        test    buf, buf
        jz      @z
        shr     len, 3
        jnz     @by8     // no read alignment care needed
@0:     test    cl, 4
        jz      @4
        crc32   eax, dword ptr [buf]
        add     buf, 4
@4:     test    cl, 2
        jz      @2
        crc32   eax, word ptr [buf]
        add     buf, 2
@2:     test    cl, 1
        jz      @1
        crc32   eax, byte ptr [buf]
@1:     // Murmur-inspired finalizer for power-of-two hash tables - Bijective
        // over 32-bit values: preserves CRC32C collision but the result is no
        // standard CRC32C value anymore and we can't cascade hashsse42() calls
        mov     ecx, eax
        shr     ecx, 16
        xor     eax, ecx
        imul    eax, eax, $85ebca6b
        mov     ecx, eax
        shr     ecx, 16
        xor     eax, ecx
@z:     ret
        {$ifdef FPC}
        align 16                     // loop within 15 bytes of aligned code
@by8:   crc32   rax, qword ptr [buf] // hash 8 bytes per loop
        {$else}
        .align 16
@by8:   db $F2,$48,$0F,$38,$F1,$02 // circumvent Delphi inline asm compiler bug
        {$endif FPC}
        add     buf, 8
        sub     len, 1
        jnz     @by8
        jmp     @0
end; // the i386 asm returns the very same value - no further optimization needed

function SynLZcompress1(src: PAnsiChar; size: integer; dst: PAnsiChar): integer;
var
  off: TOffsets;                     // 32KB hash table
  cache: array[0..4095] of cardinal; // 16KB = total 48KB on stack
asm // rcx=src, edx=size, r8=dest
        {$ifdef ABIWINX64} // additional registers to preserve
        push    rdi
        push    rsi
        {$else} // Linux 64-bit ABI
        mov     r8, rdx
        mov     rdx, rsi
        mov     rcx, rdi
        {$endif ABIWINX64}
        push    rbx
        push    r12
        push    r13
        push    r8                 // save r8=dest to compute result
        mov     rbx, rcx           // rbx=src
        cmp     edx, 32768         // edx=size
        jc      @03
        mov     eax, edx
        mov     ecx, edx
        and     eax, 7FFFH
        shr     ecx, 15
        or      eax, 8000H
        shl     ecx, 16
        or      eax, ecx
        mov     dword ptr [r8], eax
        add     r8, 4
        jmp     @05
@03:    mov     dword ptr [r8], edx
        add     r8, 2
        test    edx, edx
        jz      @18
@05:    xor     eax, eax
        lea     rdi, [off]
        mov     rcx, 4096
        cld
        rep stosq                  // reset 32KB offsets lookup table using ERMS
        lea     r9,  [rdx + rbx]   // r9=src_end
        lea     r10, [r9 - 11]     // r10=src_endmatch
        mov     r11, r8            // r11=CWpoint
        mov     ecx, 1             // ecx=CWBits
        mov     dword ptr [r8], eax
        add     r8, 4
        cmp     rbx, r10
        ja      @15
        {$ifdef FPC} align 16 {$else} .align 16 {$endif}
@07:    mov     edx, dword ptr [rbx]
        mov     eax, edx
        shr     eax, 12
        xor     eax, edx
        and     eax, 4095              // rax=h
        mov     r12, rdx
        // lea [off + rax * 8] pre-compute is not faster: 2 AGUs since Nehalem
        mov     r13, qword ptr [off + rax * 8]    // r13=o
        mov     edx, dword ptr [cache + rax * 4]
        mov     qword ptr [off + rax * 8], rbx
        mov     dword ptr [cache + rax * 4], r12d
        xor     rdx, r12
        test    r13, r13
        lea     rdi, [r9 - 1]
        je      @12
        and     rdx, $00ffffff
        jne     @12
        mov     rdx, rbx
        sub     rdx, r13
        cmp     rdx, 2
        jbe     @12
        or      dword ptr [r11], ecx
        add     rbx, 2
        add     r13, 2
        mov     esi, 1
        sub     rdi, rbx
        cmp     rdi, 271
        jc      @09
        mov     edi, 271
        jmp     @09
@08:    add     rsi, 1
@09:    mov     edx, dword ptr [r13 + rsi]
        cmp     dl, byte ptr [rbx + rsi]
        jnz     @10
        cmp     rsi, rdi
        jge     @10
        add     rsi, 1
        cmp     dh, byte ptr [rbx + rsi]
        jnz     @10
        shr     edx, 16
        cmp     rsi, rdi
        jge     @10
        add     rsi, 1
        cmp     dl, byte ptr [rbx + rsi]
        jnz     @10
        cmp     rsi, rdi
        jge     @10
        add     rsi, 1
        cmp     dh, byte ptr [rbx + rsi]
        jnz     @10
        cmp     rsi, rdi
        jc      @08
@10:    add     rbx, rsi
        shl     rax, 4
        cmp     rsi, 15
        ja      @11
        or      rax, rsi
        mov     word ptr [r8], ax
        add     r8, 2
        jmp     @13
@11:    sub     rsi, 16
        mov     word ptr [r8], ax
        mov     byte ptr [r8 + 2], sil
        add     r8, 3
        jmp     @13
@12:    mov     al, byte ptr [rbx]
        mov     byte ptr [r8], al
        add     rbx, 1
        add     r8, 1
@13:    add     ecx, ecx
        jnz     @14
        mov     r11, r8
        mov     [r8], ecx
        add     r8, 4
        add     ecx, 1
@14:    cmp     rbx, r10
        jbe     @07
@15:    cmp     rbx, r9
        jnc     @18
@16:    mov     al, byte ptr [rbx]
        mov     byte ptr [r8], al
        add     rbx, 1
        add     r8, 1
        add     ecx, ecx
        jnz     @17
        mov     dword ptr [r8], ecx
        add     r8, 4
        add     ecx, 1
@17:    cmp     rbx, r9
        jc      @16
@18:    pop     rax
        sub     r8, rax // result := dst - dstbeg
        mov     rax, r8
        pop     r13
        pop     r12
        pop     rbx
        {$ifdef ABIWINX64} // additional registers to preserve
        pop     rsi
        pop     rdi
        {$endif ABIWINX64}
end;

function SynLZdecompress1(src: PAnsiChar; size: integer; dst: PAnsiChar): integer;
var
  off: TOffsets; // 4096 pointers, allocated on the stack
asm
        {$ifdef ABIWINX64}
        push    rsi
        push    rdi
        mov     rsi, rcx               // rsi = src
        {$else} // System V x86-64: rdi=src, esi=size, rdx=dst
        mov     r8, rdx                // r8 = dst
        mov     edx, esi               // edx = compressed size
        mov     rsi, rdi               // rsi = src
        {$endif ABIWINX64}
        push    rbx
        push    r12
        push    r13
        movzx   eax, word ptr [rsi]    // uncompressed size header
        lea     r9, [rsi + rdx]        // r9 = src_end
        test    eax, eax
        jz      @empty
        add     rsi, 2
        test    eax, $8000
        jz      @size
        movzx   ebx, word ptr [rsi]
        shl     ebx, 15
        and     eax, $7fff
        or      eax, ebx
        add     rsi, 2
@size:  push    rax                    // save return value
        lea     rax, [r8 - 1]          // rax = last_hashed
        xor     r10d, r10d             // remaining control bits = 0
@main:  cmp     rsi, r9
        jae     @done
        test    r10d, r10d
        jnz     @token
        mov     edi, dword ptr [rsi]   // shifted control word
        add     rsi, 4
        mov     r10d, 32
        cmp     rsi, r9
        jae     @done
        {$ifdef FPC} align 16 {$else} .align 16 {$endif}
@token: test    edi, 1
        jnz     @match
        mov     r11d, r10d             // run = remaining bits
        test    edi, edi
        jz      @litcnt                // entire remaining word is literals
        bsf     r11d, edi              // edi <> 0: run = trailing zeros
@litcnt:mov     rbx, r9
        sub     rbx, rsi               // bytes left in compressed input
        cmp     r11, rbx
        cmova   r11, rbx               // cap last (partial) control word
        cmp     r11, 8
        jae     @litby8
        mov     r12, r11
        {$ifdef FPC} align 16 {$else} .align 16 {$endif}
@litby1:dec     r12
        mov     bl, byte ptr [rsi + r12]
        mov     byte ptr [r8 + r12], bl
        jnz     @litby1
        jmp     @litok
        {$ifdef FPC} align 16 {$else} .align 16 {$endif}
@litby8:mov     rbx, qword ptr [rsi + r11 - 8]
        mov     qword ptr [r8 + r11 - 8], rbx
        lea     r12, [r11 - 1]
        shr     r12, 3
        jz      @litok
@lit8s: dec     r12
        mov     rbx, qword ptr [rsi + r12 * 8]
        mov     qword ptr [r8 + r12 * 8], rbx
        jnz     @lit8s
@litok: add     rsi, r11
        add     r8, r11
        sub     r10, r11
        mov     ecx, r11d
        shr     edi, cl                // shift by 32 is harmless if bits=0
        jmp     @main
@match: lea     rbx, [r8 - 3]          // hash literals lazily
        cmp     rax, rbx
        jae     @read
        {$ifdef FPC} align 16 {$else} .align 16 {$endif}
@hash1: inc     rax
        mov     edx, dword ptr [rax]
        mov     ecx, edx
        shr     edx, 12
        xor     ecx, edx
        and     ecx, 4095
        mov     qword ptr [off + rcx * 8], rax
        cmp     rax, rbx
        jb      @hash1
@read:  movzx   ebx, word ptr [rsi]
        add     rsi, 2
        mov     r11d, ebx
        shr     ebx, 4                 // hash index
        and     r11d, 15               // low nibble encodes match length
        lea     r11, [r11 + 2]         // LEA preserves flags from AND
        jnz     @m1
        movzx   r11d, byte ptr [rsi]
        add     rsi, 1
        add     r11, 18
@m1:    mov     r13, qword ptr [off + rbx * 8]
        mov     rbx, r8
        sub     rbx, r13               // distance = dst - match source
        cmp     rbx, r11
        jb      @by1                   // MoveByOne is needed
        cmp     r11, 8                 // same 8-byte fast path as Pascal PInt64
        jbe     @ms
        cmp     r11, 16
        ja      @m128
        mov     rbx, qword ptr [r13 + r11 - 8] // 3..16 = two overlapping 64-bit
        mov     qword ptr [r8 + r11 - 8], rbx
@ms:    mov     rbx, qword ptr [r13]
        mov     qword ptr [r8], rbx
@mok:   cmp     rsi, r9
        jae     @done                  // last token: no further hashing
@hash:  cmp     rax, r8
        jae     @hash3
        {$ifdef FPC} align 16 {$else} .align 16 {$endif}
@hash2: inc     rax
        mov     ebx, dword ptr [rax]
        mov     ecx, ebx
        shr     ebx, 12
        xor     ecx, ebx
        and     ecx, 4095
        mov     qword ptr [off + rcx * 8], rax
        cmp     rax, r8
        jb      @hash2
@hash3: add     r8, r11
        lea     rax, [r8 - 1]
        shr     edi, 1
        dec     r10d
        jmp     @main
@by1:   xor     edx, edx               // forward byte copy
@mb:    mov     bl, byte ptr [r13 + rdx]
        mov     byte ptr [r8 + rdx], bl
        inc     rdx
        cmp     rdx, r11
        jne     @mb
        jmp     @mok
@m128:  movdqu  xmm0, dqword ptr [r13 + r11 - 16] // ending overlapping 128-bit
        movdqu  dqword ptr [r8 + r11 - 16], xmm0
        lea     r12, [r11 - 1]
        and     r12, -16               // 16 * ((len - 1) div 16) >= 16
        {$ifdef FPC} align 16 {$else} .align 16 {$endif}
@sse2:  sub     r12, 16                // SSE2 128-bit move
        movdqu  xmm0, dqword ptr [r13 + r12]
        movdqu  dqword ptr [r8 + r12], xmm0
        jnz     @sse2
        cmp     rsi, r9
        jb      @hash
@done:  pop     rax                    // decompressed size
@empty: pop     r13
        pop     r12
        pop     rbx
        {$ifdef ABIWINX64}
        pop     rdi
        pop     rsi
        {$endif ABIWINX64}
end;

function RdRand32: cardinal;
{$ifdef FPC}nostackframe; assembler; asm{$else} asm .noframe {$endif FPC}
        // rdrand eax: same opcodes for x86 and x64
        db $0f, $c7, $f0
        // we ignore the carry flag (handled once in TestIntelCpuFeatures)
end;

function Rdtsc: Int64;
{$ifdef FPC}nostackframe; assembler; asm{$else} asm .noframe {$endif FPC}
        rdtsc // returns the TSC in EDX:EAX
        shl     rdx, 32
        or      rax, rdx
end;

procedure LockedInc32(int32: PInteger);
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
   lock inc     dword ptr [int32]
end;

procedure LockedDec32(int32: PInteger);
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
   lock dec     dword ptr [int32]
end;

procedure LockedInc64(int64: PInt64);
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
   lock inc     qword ptr [int64]
end;

function InterlockedIncrement(var I: integer): integer;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        mov     eax, 1
   lock xadd    dword ptr [I], eax // atomic eax=[I] + [I]:=[I]+eax
        add     eax, 1
end;

function InterlockedDecrement(var I: integer): integer;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        or      eax, -1
   lock xadd    dword ptr [I], eax // atomic eax=[I] + [I]:=[I]+eax
        sub     eax, 1
end;

function StrCntDecFree(var refcnt: TStrCnt): boolean;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        {$ifdef STRCNT32}
   lock dec dword ptr [refcnt]  // TStrCnt=longint on Delphi Win64 and FPC>=3.4
        {$else}
   lock dec qword ptr [refcnt]  // on FPC<3.4
        {$endif STRCNT32}
        setbe   al
end; // don't check for ismultithread global since lock is cheaper on new CPUs

function DACntDecFree(var refcnt: TDACnt): boolean;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        {$ifdef DACNT32}
   lock dec dword ptr [refcnt]  // TDACnt=longint on Delphi
        {$else}
   lock dec qword ptr [refcnt]
        {$endif DACNT32}
        setbe   al
end;

function LockedExc(var Target: PtrUInt; NewValue, Comperand: PtrUInt): boolean;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        mov     rax, Comperand
   lock cmpxchg qword ptr [Target], NewValue
        setz    al
end;

function LockedExc32(var Target: cardinal; NewValue, Comperand: cardinal): boolean;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        mov     eax, Comperand
   lock cmpxchg dword ptr [Target], NewValue
        setz    al
end;

procedure LockedAdd(var Target: PtrUInt; Increment: PtrUInt);
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
   lock add     qword ptr [Target], Increment
end;

procedure LockedAdd32(var Target: cardinal; Increment: cardinal);
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
   lock add     dword ptr [Target], Increment
end;

procedure LockedDec(var Target: PtrUInt; Decrement: PtrUInt);
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
   lock sub     qword ptr [Target], Decrement
end;

{$ifdef ISDELPHI}

{$ifndef HASBITINTRINSICS}
// those functions are intrinsics with FPC and since Delphi 10.4
function BSRdword(c: cardinal): cardinal;
asm
        .noframe
        mov     eax, c
        bsr     eax, eax
        jnz     @nz
        mov     eax, 255
@nz:
end;

function BSRqword(const q: qword): cardinal;
asm
        .noframe
        mov     rax, q
        bsr     rax, rax
        jnz     @nz
        mov     eax, 255
@nz:
end;

function CountTrailingZeros32(c: cardinal): PtrUInt;
asm
        // called internally from SynLZdecompress1pas on oldest Delphi
        mov     eax, c
        bsf     eax, eax
end;
{$endif HASBITINTRINSICS}

// FPC will properly inline multiplication by reciprocal
procedure Div100(Y: cardinal; var res: TDiv100Rec);
asm
        .noframe
        mov     r8, res
        mov     edx, Y
        mov     dword ptr [r8].TDiv100Rec.M,edx
        mov     eax, DIV100_INV // Y div 100 = (QWord(Y) * DIV100_INV) shr 37
        mul     edx
        shr     edx, 5
        mov     dword ptr [r8].TDiv100Rec.D, edx
        imul    eax, edx, 100
        sub     dword ptr [r8].TDiv100Rec.M, eax
end;

{$endif ISDELPHI}

function IsXmmYmmOSEnabled: boolean;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
// see https://software.intel.com/en-us/blogs/2011/04/14/is-avx-enabled
        xor     ecx, ecx  // specify control register XCR0=XFEATURE_ENABLED_MASK
        db $0f, $01, $d0  // XGETBV opcode reads XCR0 into EDX:EAX
        and     eax, 6
        cmp     al, 6     // check XMM (bit 1=2) and YMM (bit 2=4)
        sete    al        // true if OS enabled both XMM and YMM
end;

function IsZmmOSEnabled: boolean;
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
// AVX-512 requires the OS to save opmask and ZMM registers at context switch
        xor     ecx, ecx  // specify control register XCR0=XFEATURE_ENABLED_MASK
        db $0f, $01, $d0  // XGETBV opcode reads XCR0 into EDX:EAX
        and     eax, $e6
        cmp     al, $e6   // XMM+YMM (bits 1-2) + opmask/ZMM_Hi256/Hi16_ZMM (5-7)
        sete    al        // true if OS enabled the whole AVX-512 state
end;

procedure _GetCpuid(cpueax, cpuecx: cardinal; var regs: TIntelRegisters);
{$ifdef FPC}nostackframe; assembler; asm {$else} asm .noframe {$endif FPC}
        mov     eax, cpueax
        mov     ecx, cpuecx
        mov     r9, regs
        mov     r10, rbx  // preserve rbx
        xor     ebx, ebx
        xor     edx, edx
        cpuid
        mov     TIntelRegisters(r9).&eax, eax
        mov     TIntelRegisters(r9).&ebx, ebx
        mov     TIntelRegisters(r9).&ecx, ecx
        mov     TIntelRegisters(r9).&edx, edx
        mov     rbx, r10
end;

