# sml-vm

[![CI](https://github.com/sjqtentacles/sml-vm/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-vm/actions/workflows/ci.yml)

A small **stack-based bytecode virtual machine**, a textual **assembler** with
labels, and a **disassembler**, in pure Standard ML.

No dependencies, no FFI, no threads, no clock, no randomness: the same program
and initial stack always produce the same result under **MLton** and
**Poly/ML**. Execution is bounded by a configurable step cap, so malformed or
looping programs terminate rather than hang.

## The machine

- An **operand stack** of `int` (head = top of stack). Integers are 32-bit
  signed on both compilers; a result outside `[-2147483648, 2147483647]` faults
  with `integer overflow` instead of raising or wrapping.
- A fixed bank of **local slots** (`numLocals` = 16) addressed by `LOAD`/`STORE`.
- A separate **call stack** of return addresses for `CALL`/`RET`.
- A program counter and an append-only **output** buffer fed by `PRINT`.

### Instruction set

```sml
datatype instr =
    PUSH of int | POP | DUP | SWAP
  | ADD | SUB | MUL | DIV | MOD | NEG
  | EQ | LT | GT | AND | OR | NOT
  | JMP of int | JZ of int | JNZ of int
  | LOAD of int | STORE of int
  | CALL of int | RET
  | PRINT | HALT
```

Semantics (all binary operators take the **right** operand from the top of the
stack, so `push a; push b; SUB` computes `a - b`):

| Group | Instructions | Effect |
|-------|--------------|--------|
| Stack | `PUSH n` `POP` `DUP` `SWAP` | push literal / drop / duplicate top / swap top two |
| Arithmetic | `ADD` `SUB` `MUL` `DIV` `MOD` `NEG` | `DIV`/`MOD` truncate toward zero (`Int.quot`/`Int.rem`); `÷0` faults |
| Comparison | `EQ` `LT` `GT` | push `1` for true, `0` for false |
| Logic | `AND` `OR` `NOT` | non-zero is true; push `1`/`0` |
| Control | `JMP t` `JZ t` `JNZ t` | `JZ`/`JNZ` pop and test the top of stack |
| Locals | `LOAD i` `STORE i` | read / pop-and-write slot `i` (`0 ≤ i < 16`) |
| Calls | `CALL t` `RET` | push return address / pop it (top-level `RET` ends the run) |
| I/O | `PRINT` | pop the top and append `value\n` to the output buffer |
| Stop | `HALT` | stop the machine |

## Assembly syntax

One instruction per line; case-insensitive mnemonics. `;` begins a comment that
runs to the end of the line; blank lines are ignored.

- **Labels** are written `name:` or `label name:`. A label denotes the index of
  the next instruction. A name must be non-empty, defined only once, and not
  itself an integer literal (`5:` could never be jumped to).
- **Jump/call operands** (`jmp`, `jz`, `jnz`, `call`) may be a **label name** or
  a literal instruction index.
- **`push`/`load`/`store`** take an integer literal (a leading `-` is accepted). The
  whole token must be the literal: `12abc` and `0x1F` are rejected.
  Integer operands are parsed via `IntInf` and bounded to the fixed 32-bit
  range `[-2147483648, 2147483647]`; an out-of-range literal is rejected with
  `Assemble`, identically on MLton (32-bit `int`) and Poly/ML (63-bit `int`).

```asm
; sum 1..10 into local slot 0
push 0
store 0
push 1
store 1
label loop:
load 1
push 10
gt
jnz end          ; while i <= 10
load 0
load 1
add
store 0          ; sum += i
load 1
push 1
add
store 1          ; i += 1
jmp loop
label end:
load 0
halt
```

`assemble` resolves label names to indices in two passes (so forward jumps work)
and raises `Assemble msg` on a syntax error, a duplicate or invalid label,
or an undefined label. `disassemble`
renders a program back to canonical text with **numeric** jump targets, and
`assemble o disassemble` is the identity on programs.

## API

```sml
structure Vm : sig
  datatype instr = (* ... see above ... *)
  type program = instr vector

  datatype status = Halted | Returned | Fell | StepLimit | Faulted of string
  type state  = { stack : int list, locals : int list, output : string,
                  pc : int, steps : int, status : status }
  type result = { stack : int list, output : string }

  val numLocals      : int    (* 16 *)
  val defaultStepCap : int    (* 1000000 *)

  val run     : program -> state                 (* empty stack, default cap *)
  val runWith : program -> int list -> result    (* initial stack -> stack+output *)
  val exec    : int -> program -> int list -> state   (* explicit step cap *)

  val assemble      : string -> program
  val disassemble   : program -> string
  val instrToString : instr -> string
  exception Assemble of string
end
```

A run ends with one of: `Halted` (`HALT`), `Returned` (`RET` with an empty call
stack), `Fell` (ran off the end), `StepLimit` (hit the cap — likely an infinite
loop), or `Faulted reason` (stack underflow, division by zero, integer
overflow, bad slot, jump out of range, …).

## Example

```sml
val prog = Vm.assemble "push 2\npush 3\nadd\npush 4\nmul\nhalt\n"
val st   = Vm.run prog
val 20   = hd (#stack st)                 (* (2 + 3) * 4 *)

val { stack = [7], ... } = Vm.runWith (Vm.assemble "add\nhalt\n") [3, 4]
```

Running [`examples/demo.sml`](examples/demo.sml) with `make example` prints:

```
Disassembly of (2+3)*4:
push 2
push 3
add
push 4
mul
halt

(2+3)*4              = 20
sum 1..10 (loop)     = 55
5! (recursive)       = 120

Running the 'squares' program (PRINT output):
1
4
9
```

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both
make example     # build + run the demo
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-vm
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-vm/vm.mlb` from your own `.mlb`
(MLton / MLKit), or feed `sources.mlb` to `tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg                                   smlpkg manifest
Makefile                                  MLton + Poly/ML targets
.github/workflows/ci.yml                  CI: MLton + Poly/ML
lib/github.com/sjqtentacles/sml-vm/
  vm.sig     VM signature
  vm.sml     interpreter + assembler + disassembler
  sources.mlb / vm.mlb
examples/
  demo.sml   assemble + run sample programs
test/
  harness.sml   shared assertion harness
  test.sml      reference programs + op/round-trip vectors (88 checks)
  entry.sml / main.sml
tools/polybuild  Poly/ML build wrapper
```

## Tests

88 deterministic checks. Reference programs with hand-computed results:
`(2+3)*4 = 20`, a counted loop summing `1..10 = 55`, a recursive `CALL`/`RET`
factorial (`5! = 120`, `8! = 40320`), and a `max`-of-two conditional. Plus full
coverage of stack/arithmetic/comparison/logic ops, `PRINT` transcripts,
`LOAD`/`STORE` locals, `runWith` with an initial stack, fault and step-cap
behaviour, and assembler↔disassembler round-trips (`assemble o disassemble` is
the identity; disassembly is stable; label and numeric jump targets assemble
alike), and rejection of out-of-range integer operands (bounded to 32-bit so
the assembler behaves identically — no `Overflow` — under both compilers). Run
`make all-tests` to verify identical output under both compilers.

## License

MIT. See [LICENSE](LICENSE).
