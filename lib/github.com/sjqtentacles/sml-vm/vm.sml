(* vm.sml - a stack-based bytecode VM, textual assembler, and disassembler.

   The interpreter is a tail-recursive loop over an instruction vector. Locals
   live in a fresh `int array` per run (internal mutation only; runs are pure
   from the outside). The operand stack and call stack are immutable lists. *)

structure Vm :> VM =
struct

  datatype instr =
      PUSH of int | POP | DUP | SWAP
    | ADD | SUB | MUL | DIV | MOD | NEG
    | EQ | LT | GT | AND | OR | NOT
    | JMP of int | JZ of int | JNZ of int
    | LOAD of int | STORE of int
    | CALL of int | RET
    | PRINT | HALT

  type program = instr vector

  datatype status =
      Halted | Returned | Fell | StepLimit | Faulted of string

  type state =
    { stack : int list, locals : int list, output : string,
      pc : int, steps : int, status : status }

  type result = { stack : int list, output : string }

  val numLocals = 16
  val defaultStepCap = 1000000

  exception Assemble of string

  (* Format an int with a leading '-' for negatives (not SML's '~'), so PRINT
     transcripts and disassembly read naturally and parse back cleanly. *)
  fun fmtInt i =
    let val s = Int.toString i
    in if String.isPrefix "~" s
       then "-" ^ String.extract (s, 1, NONE)
       else s
    end

  (* ---------------- interpreter ---------------- *)

  exception RT of string

  (* Machine integers are 32-bit signed on every compiler. Arithmetic is done
     in IntInf, so it cannot raise Overflow whatever the width of `int`, and a
     result outside the 32-bit range is a runtime fault. *)
  fun inRange (k : IntInf.int) = k >= ~2147483648 andalso k <= 2147483647
  fun word32 (k : IntInf.int) : int =
    if inRange k then IntInf.toInt k else raise RT "integer overflow"
  fun arith f (a, b) = word32 (f (IntInf.fromInt a, IntInf.fromInt b))

  fun exec stepCap (prog : program) (initStack : int list) : state =
    let
      val n = Vector.length prog
      val locals = Array.array (numLocals, 0)

      fun localsList () = Array.foldr op:: [] locals

      fun done (stack, pc, steps, out, status) : state =
        { stack = stack, locals = localsList (),
          output = String.concat (List.rev out),
          pc = pc, steps = steps, status = status }

      fun loop (stack, cs, pc, steps, out) =
        if pc = n then done (stack, pc, steps, out, Fell)
        else if pc < 0 orelse pc > n then
          done (stack, pc, steps, out, Faulted "pc out of range")
        else if steps >= stepCap then
          done (stack, pc, steps, out, StepLimit)
        else
          let
            val ins = Vector.sub (prog, pc)
            fun pop1 (x :: s) = (x, s)
              | pop1 [] = raise RT "stack underflow"
            (* pop two: top is the right operand b, next is left operand a *)
            fun pop2 s =
              let val (b, s1) = pop1 s
                  val (a, s2) = pop1 s1
              in (a, b, s2) end
            fun bin f = let val (a, b, s) = pop2 stack
                        in loop (f (a, b) :: s, cs, pc + 1, steps + 1, out) end
            fun cmp f = bin (fn (a, b) => if f (a, b) then 1 else 0)
            fun slot i = if i < 0 orelse i >= numLocals
                         then raise RT "local slot out of range" else i
          in
            (case ins of
               PUSH k => loop (word32 (IntInf.fromInt k) :: stack, cs, pc + 1, steps + 1, out)
             | POP => let val (_, s) = pop1 stack
                      in loop (s, cs, pc + 1, steps + 1, out) end
             | DUP => let val (x, _) = pop1 stack
                      in loop (x :: stack, cs, pc + 1, steps + 1, out) end
             | SWAP => let val (b, s1) = pop1 stack
                           val (a, s2) = pop1 s1
                       in loop (a :: b :: s2, cs, pc + 1, steps + 1, out) end
             | ADD => bin (arith IntInf.+)
             | SUB => bin (arith IntInf.-)
             | MUL => bin (arith (IntInf.* ))
             | DIV => bin (fn (a, b) => if b = 0 then raise RT "division by zero"
                                        else arith IntInf.quot (a, b))
             | MOD => bin (fn (a, b) => if b = 0 then raise RT "division by zero"
                                        else arith IntInf.rem (a, b))
             | NEG => let val (x, s) = pop1 stack
                      in loop (arith IntInf.- (0, x) :: s, cs, pc + 1, steps + 1, out) end
             | EQ => cmp (fn (a, b) => a = b)
             | LT => cmp (fn (a, b) => a < b)
             | GT => cmp (fn (a, b) => a > b)
             | AND => bin (fn (a, b) => if a <> 0 andalso b <> 0 then 1 else 0)
             | OR  => bin (fn (a, b) => if a <> 0 orelse b <> 0 then 1 else 0)
             | NOT => let val (x, s) = pop1 stack
                      in loop ((if x = 0 then 1 else 0) :: s,
                               cs, pc + 1, steps + 1, out) end
             | JMP t => loop (stack, cs, t, steps + 1, out)
             | JZ t => let val (v, s) = pop1 stack
                       in loop (s, cs, if v = 0 then t else pc + 1,
                                steps + 1, out) end
             | JNZ t => let val (v, s) = pop1 stack
                        in loop (s, cs, if v <> 0 then t else pc + 1,
                                 steps + 1, out) end
             | LOAD i => loop (Array.sub (locals, slot i) :: stack,
                               cs, pc + 1, steps + 1, out)
             | STORE i => let val (v, s) = pop1 stack
                          in Array.update (locals, slot i, v);
                             loop (s, cs, pc + 1, steps + 1, out) end
             | CALL t => loop (stack, (pc + 1) :: cs, t, steps + 1, out)
             | RET => (case cs of
                         (ret :: cs') => loop (stack, cs', ret, steps + 1, out)
                       | [] => done (stack, pc, steps + 1, out, Returned))
             | PRINT => let val (v, s) = pop1 stack
                        in loop (s, cs, pc + 1, steps + 1,
                                 (fmtInt v ^ "\n") :: out) end
             | HALT => done (stack, pc, steps + 1, out, Halted))
            handle RT msg => done (stack, pc, steps + 1, out, Faulted msg)
          end
    in
      loop (initStack, [], 0, 0, [])
    end

  fun run prog = exec defaultStepCap prog []

  fun runWith prog initStack =
    let val { stack, output, ... } = exec defaultStepCap prog initStack
    in { stack = stack, output = output } end

  (* ---------------- disassembler ---------------- *)

  fun instrToString ins =
    case ins of
      PUSH n => "push " ^ fmtInt n
    | POP => "pop"
    | DUP => "dup"
    | SWAP => "swap"
    | ADD => "add"
    | SUB => "sub"
    | MUL => "mul"
    | DIV => "div"
    | MOD => "mod"
    | NEG => "neg"
    | EQ => "eq"
    | LT => "lt"
    | GT => "gt"
    | AND => "and"
    | OR => "or"
    | NOT => "not"
    | JMP t => "jmp " ^ Int.toString t
    | JZ t => "jz " ^ Int.toString t
    | JNZ t => "jnz " ^ Int.toString t
    | LOAD i => "load " ^ Int.toString i
    | STORE i => "store " ^ Int.toString i
    | CALL t => "call " ^ Int.toString t
    | RET => "ret"
    | PRINT => "print"
    | HALT => "halt"

  fun disassemble (prog : program) =
    Vector.foldr (fn (ins, acc) => instrToString ins ^ "\n" ^ acc) "" prog

  (* ---------------- assembler ---------------- *)

  (* Is the whole token an integer literal: digits with an optional sign?
     IntInf.fromString alone would accept any numeric prefix ("12abc", "0x1F")
     and ignore the rest. *)
  fun isLiteral s =
    let
      val digits =
        if s <> "" andalso Char.contains "-~+" (String.sub (s, 0))
        then String.extract (s, 1, NONE) else s
    in digits <> "" andalso CharVector.all Char.isDigit digits end

  (* parse a possibly '-'/'~'-prefixed integer literal.
     Parse via IntInf and bound to the fixed 32-bit range so the result is
     identical on MLton (default 32-bit int) and Poly/ML (63-bit int): an
     operand outside [~2^31, 2^31-1] yields NONE (the assembler then raises
     `Assemble`) rather than raising Overflow on MLton / silently accepting a
     huge value on Poly/ML. Int operands must fit `int` on every target. *)
  fun parseInt s =
    if not (isLiteral s) then NONE else
    let val s' = if String.isPrefix "-" s
                 then "~" ^ String.extract (s, 1, NONE)
                 else s
    in case IntInf.fromString s' of
         SOME n =>
           if inRange n
           then SOME (IntInf.toInt n)
           else NONE
       | NONE => NONE
    end

  fun lower s = String.map Char.toLower s

  (* strip a trailing comment beginning at ';' *)
  fun stripComment line =
    case CharVector.findi (fn (_, c) => c = #";") line of
      SOME (i, _) => String.substring (line, 0, i)
    | NONE => line

  fun tokens line =
    String.tokens (fn c => c = #" " orelse c = #"\t" orelse c = #"\r") line

  (* An item produced by the first pass. *)
  datatype item =
      Label of string
    | Ins0 of instr                    (* fully-resolved nullary/literal instr *)
    | InsJump of (int -> instr) * string  (* jump ctor + unresolved target *)

  fun mnemonic0 m =
    case m of
      "pop" => SOME POP | "dup" => SOME DUP | "swap" => SOME SWAP
    | "add" => SOME ADD | "sub" => SOME SUB | "mul" => SOME MUL
    | "div" => SOME DIV | "mod" => SOME MOD | "neg" => SOME NEG
    | "eq" => SOME EQ | "lt" => SOME LT | "gt" => SOME GT
    | "and" => SOME AND | "or" => SOME OR | "not" => SOME NOT
    | "ret" => SOME RET | "print" => SOME PRINT | "halt" => SOME HALT
    | _ => NONE

  (* mnemonics taking an integer literal operand *)
  fun mnemonicInt m =
    case m of
      "push" => SOME PUSH | "load" => SOME LOAD | "store" => SOME STORE
    | _ => NONE

  (* mnemonics taking a jump target (label or literal index) *)
  fun mnemonicJump m =
    case m of
      "jmp" => SOME JMP | "jz" => SOME JZ | "jnz" => SOME JNZ
    | "call" => SOME CALL
    | _ => NONE

  fun stripColon s =
    if String.isSuffix ":" s then String.substring (s, 0, String.size s - 1)
    else s

  fun assemble (src : string) : program =
    let
      val rawLines = String.fields (fn c => c = #"\n") src

      (* first pass: classify each non-blank line into an item *)
      fun classify line =
        let val ts = tokens (stripComment line)
        in
          case ts of
            [] => NONE
          | [t] =>
              if String.isSuffix ":" t then SOME (Label (stripColon t))
              else
                (case mnemonic0 (lower t) of
                   SOME i => SOME (Ins0 i)
                 | NONE => raise Assemble ("unknown or incomplete instruction: " ^ t))
          | (t0 :: t1 :: rest) =>
              let val m = lower t0 in
                if m = "label" then
                  (case rest of
                     [] => SOME (Label (stripColon t1))
                   | _ => raise Assemble ("malformed label: " ^ line))
                else if not (null rest) then
                  raise Assemble ("too many tokens: " ^ line)
                else
                  (case mnemonicInt m of
                     SOME ctor =>
                       (case parseInt t1 of
                          SOME k => SOME (Ins0 (ctor k))
                        | NONE => raise Assemble ("expected integer operand: " ^ line))
                   | NONE =>
                     (case mnemonicJump m of
                        SOME ctor => SOME (InsJump (ctor, t1))
                      | NONE => raise Assemble ("unknown instruction: " ^ t0)))
              end
        end

      val items = List.mapPartial classify rawLines

      (* assign instruction indices and collect labels *)
      fun scan ([], _, labs, code) = (List.rev labs, List.rev code)
        | scan (Label name :: rest, idx, labs, code) =
            if name = "" then raise Assemble "empty label name"
            else if isLiteral name then
              (* a jump to it would be read as an instruction index *)
              raise Assemble ("label name is an integer: " ^ name)
            else if List.exists (fn (k, _) => k = name) labs then
              raise Assemble ("duplicate label: " ^ name)
            else
            scan (rest, idx, (name, idx) :: labs, code)
        | scan (it :: rest, idx, labs, code) =
            scan (rest, idx + 1, labs, it :: code)

      val (labels, codeItems) = scan (items, 0, [], [])

      fun lookup name =
        case List.find (fn (k, _) => k = name) labels of
          SOME (_, idx) => idx
        | NONE => raise Assemble ("undefined label: " ^ name)

      fun resolveTarget s =
        case parseInt s of
          SOME k => k                  (* literal index *)
        | NONE => lookup s             (* label name *)

      fun resolve (Ins0 i) = i
        | resolve (InsJump (ctor, tgt)) = ctor (resolveTarget tgt)
        | resolve (Label _) = raise Assemble "internal: label in code"
    in
      Vector.fromList (List.map resolve codeItems)
    end
end
