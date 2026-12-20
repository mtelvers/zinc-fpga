# Restructuring the core's microcode

December 2026. The core (`src/core.ml`) grew one feature at a time: 6,163
lines, ~438 states in one state machine, ~8,400 flip-flops. Synthesised on
its own it is 44.0K LUTs (with the FPU 1.8K, Fmt_float 2.4K and Powi 1.0K
inside), and the whole design is 83% of the Artix-7 with timing slack in
tenths of a nanosecond at 50 MHz. This is the plan to restructure it so
that features share datapaths.

## What the inventory found

The cost is not in any one feature. It is in the same few jobs being done
many times over, each with its own registers, adders and muxes, all
converging on a handful of very wide muxes.

**Wide muxes.** Writers per register (each a mux input, most with its own
adder): `data_raddr` 253 (130 distinct expressions), `accu` 130, `sp` 84,
`pc` 77, `heap` 34, the `p_*` scratch 18-31 each. `data_raddr` is a wire
straight into the RAM address, so every expression depending on `data_q`
or `code_q` is a RAM-to-RAM path: the failing timing path is `data_q`
through 17 levels into the data cache's address.

**Decoding by comparison.** C primitive dispatch is 77 serial 32-bit
equality tests choosing among ~15 destination registers and ~40 next
states. Opcode decoding has an "unimplemented" check of ~200 8-bit
comparators and a separate fold for C_CALL arity.

**The same job, many implementations:**

| Job | Implementations |
|---|---|
| Byte from a word stream (word read + lane mux) | input_value (cached), lexer, Fr_char, Tp_byte, Ios, Fs, blit source: 7 |
| Byte into a word (read-modify-write lane merge) | Setbyte, Blit_dst_word, In_store, Bst_write, Iv_strbyte: 5 |
| String length from its padding byte | Prim_string, Prim_byte, Ios, Fs, Ff, Fr, Cmp (2), Hash: 9 |
| Word-by-word string walk, masked tail | Ge (equality), Cmp (ordered), Hash (mix): 3 |
| Read header, branch on tag/size | ~30 states across ~25 primitives, plus GC, compare, hash |
| Word copy / fill loop | Copy engine, Fwd_copy (GC), Wblit_word, Make_fill, Afill, Rg_fill, Weak_fill, Floatblock, Get/Setfloat, Rf_read, Hash_enqueue |
| Allocate, write header + k fields, one per state | Rnv, Bs_w, Rf_b, Bc_w, Iv_*, Ge_some, Op_claim, Fl_alloc... (~11 families) |
| Read N fields into registers, one per state | Bs_f, Bb_f, Bas, Rf_f, Fr, Fl_a/b, Cmp_double/boxed, Lx_load, Ab, Cas, Afill...: ~12 chains, ~50 states |
| Micro-subroutine return address | `after`, `gc_ret`, `mix_ret`, `iv_ret`, `iv_after`, `lx_ret`: 6 |
| "Value into accu, pop n, pc + 2" | ~60 sites, with 4 different pop registers |
| Fall back to the host | ~65 sites, each with its own allocate check |
| Allocation check `heap + n > from_hi` | ~100 instances |
| Restoring divider | DIVINT (32-bit), boxed (64-bit), Fi_digit (powers of ten) |
| 64-bit compare with NaN handling | Fl_op, Cmp_double, Cmp_boxed |
| Frame pop (pc, env, extra_args, trap) one word per state | Return, Raise, Parent, Resume |
| GC "classify pointee" (from-space, header, infix, forwarded) | Fwd, Ep_key, Ep_data, Wk_key, Wk_data |

**Private scratch registers.** Of ~8,400 flip-flops, ~7,300 belong to one
feature each: input_value ~910 bits, lexer ~940, GC ~1000, boxed ints
~620, compare ~520, hash ~450, Fmt buffers ~350. They are never live at
the same time (one primitive or the GC runs at once). The flops are cheap;
the cost is that each is a separate source into the shared muxes.

## What each family costs

Measured (December 20) by synthesising the core out of context with one
family's states emptied (`tools/measure-core.sh core-without ...`), against
43,566 LUTs:

| Family | LUTs |
|---|---|
| float strings (Fs_, Ff_; incl. Fmt_float 2.4K) | 3981 |
| effects (Perform, Resume, Reperform, Parent, Fiber) | 3254 |
| boxed ints (Box_) | 3012 |
| lexer (Lx_) | 2646 |
| GC (Gc_, Fwd_, Scan_, Ep_, Wk_) | 2518 |
| misc primitives (Prim_, Rnv_, Cas_, Make_, Weak_, ...) | 2452 |
| input_value (Iv_) | 2268 |
| floats (Fl_, Tm_, Floatblock...; incl. Powi 1.0K) | 2070 |
| compare (Cmp_) | 1766 |
| channels (Ch_, In_, Tp_) | 1687 |
| hash (Hash_, Mix) | 1534 |
| bigarray (Bs_, Bb_, Bc_, Bas_) | 1525 |
| blits (Blit, Ab_, Afill, Fb_) | 1222 |
| methods (Method) | 1100 |
| int strings (Fi_, Ios_) | 910 |
| (reify, files: not measured) | |

Together 31945; the remaining ~11621 are the opcode pipeline, the shared
machinery (Copy/Write, Memory/Load, GC entry...), reify and files. No
single family dominates: the restructuring has to make each of them
cheaper, by sharing.

## The target

A microcoded machine with a small shared datapath, instead of one state
machine with a private datapath per feature.

1. **Registers.** The architectural registers (accu, sp, pc, env,
   extra_args, heap, globals, trap_off, cur_rec, cur_limit) plus a shared
   scratch bank: ~16 x 32-bit and ~4 x 64-bit, used by every primitive and
   the GC under per-feature names (aliases), with a small number of read
   ports. Feature registers that genuinely persist (oo_id, cycles, collections,
   weak_head...) stay.
2. **Registered memory addresses.** Every data/code RAM address comes from
   a register (an address generator: base select + index select << scale
   + constant), never combinationally from `data_q`/`code_q`. This removes
   the RAM-to-RAM paths at the root rather than one at a time.
3. **One ALU** for opcode arithmetic, compare-and-branch and microcode
   arithmetic (add/sub with flags, logic, one shifter), and one 64-bit
   unit (add/sub/compare/shift, the shared restoring divider, the existing
   DSP multipliers) for boxed ints, compare and floats' keys.
4. **Decode by table.** A 256-entry opcode ROM (length, push flag, address
   selects, class, implemented, C_CALL arity) and a primitive ROM indexed
   by id (class, operand prologue, first micro-step, parameters such as
   kind/pop/nargs) generated from `isa/primitive.ml`, replacing the
   comparison chains.
5. **Common micro-steps, called as subroutines** through one return
   mechanism (a return-state register with a depth-2 stack):
   - operand prologue: A = accu, B = sp[0], C = sp[1]... into the bank;
   - header classifier: read header of A, latch size/tag, flags (block,
     string, double, double array, custom, closure, infix, 254);
   - string length (padding byte);
   - field loader: read k fields at base+offsets into bank registers;
   - byte stream: a cursor with a cached word, read or write mode, byte or
     16-bit, one lane mux and one lane merge;
   - block move: copy or fill, words or bytes, up or down, to data or code
     RAM (absorbs Copy, Fwd_copy, blits, fills, Rf_read);
   - block builder: allocate n words, write a header and a queue of field
     values one per cycle (absorbs `sequence ~writes` and the hand-chained
     header+field states);
   - string walk: equal / ordered / hash-feed;
   - allocation check: one comparator on a `words` register;
   - finish: value into accu, pop n, pc + k, Fetch;
   - host fallback: one state, nargs from a register.
6. **Features become short microprograms** over these steps; what is
   genuinely special stays special (input_value's opcode decode, the
   lexer's automaton, Rf's opcode-length tracking, MIX, method lookup,
   effects, the GC's algorithm), but expressed with the shared steps.

Expected effect: the wide muxes shrink to a few sources each, the
private scratch disappears into the bank, ~400 states become ~150-200
(many being microprogram steps of common shape), and timing is governed
by registered addresses rather than by whatever a feature last added. The
cost is cycles: an extra cycle here and there (registered addresses,
subroutine call/return). The machine is not cycle-bound for the
toplevel's use (the core runs ~0.7 s of a 1 s session, mostly the
console), so a few percent is acceptable; we measure it.

## How to get there safely

The lockstep tests (every test program compared instruction by instruction
with ocamlrund) are the safety net; they stay green at every step. Each
step is a commit with its LUT count (core synthesised out of context,
`generate.exe part core`, a few minutes) and, at milestones, a full Vivado
build and a board run.

0. **Baseline and tooling.** A script for the out-of-context core LUT count
   (and the critical path estimate). Baseline: 44.0K.
1. **Uniform epilogues and checks.** One `finish` state (value, pop, pc
   step), one host-fallback state, one allocation check, one pop register.
   Mechanical; touches ~150 sites.
2. **Decode tables.** Opcode ROM; primitive ROM and operand prologue; the
   comparison chains go.
3. **Shared scratch bank.** Move feature registers onto the bank (aliases),
   feature by feature, starting with the largest (lexer, input_value,
   compare, hash, GC, boxed).
4. **Shared engines,** one at a time, porting their users: header
   classifier and string length; byte stream (input_value, lexer, Ios,
   Fs, console output and input, blits, Setbyte); block move (Copy,
   Fwd_copy, blits, fills, Rf_read); block builder; string walk (Ge, Cmp,
   Hash); one divider; one 64-bit comparator; frame pop.
5. **Registered addresses and the address generator,** once most address
   expressions have been funnelled through the engines.
6. **Opcode path:** push flag, pc + length, one ALU for binops and
   compare-branch, the generic effective-address load/store.

Order is chosen so that early steps are mechanical and low-risk, and the
big structural changes (5, 6) come when there are few remaining direct
users of the wide muxes.
