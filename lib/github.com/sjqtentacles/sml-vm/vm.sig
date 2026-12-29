(* vm.sig

   A small stack-based bytecode virtual machine, a textual assembler with
   labels, and a disassembler, in pure Standard ML.

   The machine has:
     - an operand stack of `int` (the working stack; head = top),
     - a fixed bank of local slots (`numLocals`, default 16) addressed by
       LOAD/STORE,
     - a separate call stack of return addresses for CALL/RET,
     - a program counter, and an append-only output buffer fed by PRINT.

   Everything is deterministic: no FFI, threads, clock or randomness. The same
   program and initial stack always produce the same result under MLton and
   Poly/ML. Execution is bounded by a configurable step cap so malformed or
   looping programs terminate rather than hang.

   Binary arithmetic/comparison operators take the right operand from the top
   of the stack: `push a; push b; SUB` computes `a - b`. DIV and MOD truncate
   toward zero (Int.quot / Int.rem); dividing by zero faults. Integers are
   32-bit signed on every compiler: an arithmetic result or PUSH operand outside
   [-2^31, 2^31-1] faults with "integer overflow". Comparisons and
   logical operators push 1 for true and 0 for false; logical operators treat
   any non-zero value as true. JZ/JNZ pop and test the top of stack. *)

signature VM =
sig
  datatype instr =
      PUSH of int | POP | DUP | SWAP
    | ADD | SUB | MUL | DIV | MOD | NEG
    | EQ | LT | GT | AND | OR | NOT
    | JMP of int | JZ of int | JNZ of int
    | LOAD of int | STORE of int
    | CALL of int | RET
    | PRINT | HALT

  type program = instr vector

  (* How a run finished:
       Halted    - executed HALT
       Returned  - RET with an empty call stack (top-level return)
       Fell      - ran off the end of the program
       StepLimit - hit the step cap (possible infinite loop)
       Faulted s - a runtime error (stack underflow, div-by-zero, integer
                   overflow, bad slot, out-of-range jump, ...) with a
                   human-readable reason *)
  datatype status =
      Halted | Returned | Fell | StepLimit | Faulted of string

  (* Full final machine state. `stack` head is the top of stack; `locals` is
     the slot bank (length numLocals); `output` is the concatenated PRINT
     transcript. *)
  type state =
    { stack : int list, locals : int list, output : string,
      pc : int, steps : int, status : status }

  (* Compact result: final stack (head = top) and PRINT transcript. *)
  type result = { stack : int list, output : string }

  val numLocals      : int    (* number of LOAD/STORE slots *)
  val defaultStepCap : int    (* step cap used by run / runWith *)

  (* Run with an empty initial stack and the default step cap. *)
  val run     : program -> state
  (* Run with a given initial stack (head becomes top) and default cap;
     returns the compact result. *)
  val runWith : program -> int list -> result
  (* Run with an explicit step cap and initial stack; returns full state. *)
  val exec    : int -> program -> int list -> state

  (* Assemble textual source into a program. See README for the grammar:
     one instruction per line; `;` begins a comment; labels are `name:` or
     `label name:`; jump/call operands may be a label name or a literal index.
     A label name must be non-empty, unique, and not itself an integer literal.
     Raises `Assemble msg` on a syntax error, bad label or unknown label. *)
  val assemble    : string -> program
  (* Render a program back to canonical assembly text (numeric jump targets,
     one instruction per line, trailing newline). assemble o disassemble is the
     identity on programs. *)
  val disassemble : program -> string

  (* Render a single instruction as it appears in disassembly. *)
  val instrToString : instr -> string

  exception Assemble of string
end
