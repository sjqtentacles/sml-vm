(* Tests for sml-vm: the assembler, disassembler, and stack-machine
   interpreter. Reference programs with known results:
     - (2+3)*4 = 20
     - sum of 1..10 = 55 (a counted loop)
     - factorial of n via a recursive CALL/RET subroutine (5! = 120)
     - max of two values (a conditional)
   plus stack/arithmetic/logic op coverage, PRINT transcripts, fault and
   step-cap behaviour, and assembler<->disassembler round-trips. *)

structure Tests =
struct
  open Harness
  structure V = Vm

  (* top of the final stack, or a sentinel if empty *)
  fun top (st : V.state) =
    case #stack st of x :: _ => x | [] => ~999999

  fun statusStr s =
    case s of
      V.Halted => "halted"
    | V.Returned => "returned"
    | V.Fell => "fell"
    | V.StepLimit => "steplimit"
    | V.Faulted m => "faulted:" ^ m

  fun isFault (V.Faulted _) = true
    | isFault _ = false

  (* assemble + run with empty stack, default cap *)
  fun go src = V.run (V.assemble src)

  fun toL (p : V.program) = Vector.foldr op:: [] p

  (* ---- reference programs ---- *)

  val pArith = "push 2\npush 3\nadd\npush 4\nmul\nhalt\n"

  val pSum =
      "; sum 1..10 into slot 0 using i in slot 1\n\
      \push 0\nstore 0\n\
      \push 1\nstore 1\n\
      \label loop:\n\
      \load 1\npush 10\ngt\n\
      \jnz end\n\
      \load 0\nload 1\nadd\nstore 0\n\
      \load 1\npush 1\nadd\nstore 1\n\
      \jmp loop\n\
      \label end:\n\
      \load 0\nhalt\n"

  (* recursive factorial: argument on the stack, result on the stack *)
  fun pFac n =
      "push " ^ Int.toString n ^ "\n\
      \call fac\nhalt\n\
      \label fac:\n\
      \dup\npush 2\nlt\n\
      \jz rec\n\
      \pop\npush 1\nret\n\
      \label rec:\n\
      \dup\npush 1\nsub\ncall fac\nmul\nret\n"

  fun pMax a b =
      "push " ^ Int.toString a ^ "\npush " ^ Int.toString b ^ "\n\
      \store 1\nstore 0\n\
      \load 0\nload 1\ngt\n\
      \jz takeb\n\
      \load 0\njmp done\n\
      \label takeb:\n\
      \load 1\n\
      \label done:\nhalt\n"

  fun runAll () =
    let
      val () = section "assemble / disassemble basics"
      val a = V.assemble pArith
      val () = checkInt "program length" (6, Vector.length a)
      val () = checkString "disassembly of (2+3)*4"
                 ("push 2\npush 3\nadd\npush 4\nmul\nhalt\n", V.disassemble a)
      val () = checkEq "first instr is PUSH 2"
                 (V.PUSH 2, Vector.sub (a, 0))

      val () = section "reference: (2+3)*4 = 20"
      val r1 = go pArith
      val () = checkInt "top of stack" (20, top r1)
      val () = checkString "status halted" ("halted", statusStr (#status r1))
      val () = checkString "no output" ("", #output r1)

      val () = section "stack ops"
      val () = checkInt "dup then add = 14" (14, top (go "push 7\ndup\nadd\nhalt\n"))
      val () = checkInt "swap then sub = 3" (3, top (go "push 5\npush 8\nswap\nsub\nhalt\n"))
      val () = checkInt "pop leaves below" (1, top (go "push 1\npush 2\npop\nhalt\n"))
      val () = checkInt "neg" (~6, top (go "push 6\nneg\nhalt\n"))

      val () = section "arithmetic"
      val () = checkInt "add" (9, top (go "push 4\npush 5\nadd\nhalt\n"))
      val () = checkInt "sub (a-b)" (3, top (go "push 10\npush 7\nsub\nhalt\n"))
      val () = checkInt "mul" (42, top (go "push 6\npush 7\nmul\nhalt\n"))
      val () = checkInt "div (truncates toward 0)" (~3, top (go "push 10\npush 3\nneg\ndiv\nhalt\n")) (* 10 / -3 = -3 *)
      val () = checkInt "div 17/5" (3, top (go "push 17\npush 5\ndiv\nhalt\n"))
      val () = checkInt "mod 17%5" (2, top (go "push 17\npush 5\nmod\nhalt\n"))

      val () = section "comparison / logic (1=true, 0=false)"
      val () = checkInt "eq true" (1, top (go "push 4\npush 4\neq\nhalt\n"))
      val () = checkInt "eq false" (0, top (go "push 4\npush 5\neq\nhalt\n"))
      val () = checkInt "lt true" (1, top (go "push 3\npush 9\nlt\nhalt\n"))
      val () = checkInt "lt false" (0, top (go "push 9\npush 3\nlt\nhalt\n"))
      val () = checkInt "gt true" (1, top (go "push 9\npush 3\ngt\nhalt\n"))
      val () = checkInt "and" (1, top (go "push 2\npush 3\nand\nhalt\n"))
      val () = checkInt "and false" (0, top (go "push 0\npush 3\nand\nhalt\n"))
      val () = checkInt "or" (1, top (go "push 0\npush 3\nor\nhalt\n"))
      val () = checkInt "or false" (0, top (go "push 0\npush 0\nor\nhalt\n"))
      val () = checkInt "not 0 -> 1" (1, top (go "push 0\nnot\nhalt\n"))
      val () = checkInt "not 5 -> 0" (0, top (go "push 5\nnot\nhalt\n"))

      val () = section "reference: loop sum 1..10 = 55"
      val rSum = go pSum
      val () = checkInt "sum top" (55, top rSum)
      val () = checkString "loop halted" ("halted", statusStr (#status rSum))

      val () = section "reference: factorial via CALL/RET"
      val () = checkInt "0! = 1" (1, top (go (pFac 0)))
      val () = checkInt "1! = 1" (1, top (go (pFac 1)))
      val () = checkInt "2! = 2" (2, top (go (pFac 2)))
      val () = checkInt "5! = 120" (120, top (go (pFac 5)))
      val () = checkInt "6! = 720" (720, top (go (pFac 6)))
      val () = checkInt "8! = 40320" (40320, top (go (pFac 8)))

      val () = section "reference: max (conditional)"
      val () = checkInt "max 7 3" (7, top (go (pMax 7 3)))
      val () = checkInt "max 3 9" (9, top (go (pMax 3 9)))
      val () = checkInt "max 5 5" (5, top (go (pMax 5 5)))
      val () = checkInt "max -2 -8" (~2, top (go (pMax ~2 ~8)))

      val () = section "locals: LOAD / STORE"
      val () = checkInt "store/load slot" (42, top (go "push 42\nstore 3\npush 0\nload 3\nadd\nhalt\n"))

      val () = section "PRINT transcript"
      val rP = go "push 1\nprint\npush 2\nprint\npush 3\nprint\nhalt\n"
      val () = checkString "prints 1 2 3" ("1\n2\n3\n", #output rP)
      val () = checkString "print negative" ("-5\n", #output (go "push 5\nneg\nprint\nhalt\n"))

      val () = section "runWith initial stack"
      val rW = V.runWith (V.assemble "add\nhalt\n") [3, 4] (* top=3, below=4 -> 4+3 *)
      val () = checkInt "uses initial stack" (7, hd (#stack rW))
      val () = checkString "runWith no output" ("", #output rW)

      val () = section "step cap & faults"
      val rLoop = V.exec 1000 (V.assemble "label l:\njmp l\n") []
      val () = checkString "infinite loop -> steplimit"
                 ("steplimit", statusStr (#status rLoop))
      val () = check "underflow faults" (isFault (#status (go "add\nhalt\n")))
      val () = check "div by zero faults"
                 (isFault (#status (go "push 1\npush 0\ndiv\nhalt\n")))
      val () = check "bad local slot faults"
                 (isFault (#status (go "push 1\nstore 99\nhalt\n")))
      val () = check "fell off end is not a fault"
                 (statusStr (#status (go "push 1\n")) = "fell")
      val () = checkRaises "assemble unknown instr"
                 (fn () => V.assemble "frobnicate 3\n")
      val () = checkRaises "assemble undefined label"
                 (fn () => V.assemble "jmp nowhere\nhalt\n")

      val () = section "RET at top level returns"
      val () = checkString "top-level ret"
                 ("returned", statusStr (#status (go "push 9\nret\n")))

      val () = section "disassemble / assemble round-trips"
      val () = checkEq "assemble o disassemble = id (arith)"
                 (toL a, toL (V.assemble (V.disassemble a)))
      val () = checkEq "assemble o disassemble = id (sum)"
                 (toL (V.assemble pSum),
                  toL (V.assemble (V.disassemble (V.assemble pSum))))
      val () = checkEq "assemble o disassemble = id (fac)"
                 (toL (V.assemble (pFac 5)),
                  toL (V.assemble (V.disassemble (V.assemble (pFac 5)))))
      val () = checkString "disassembly is stable"
                 (V.disassemble (V.assemble pSum),
                  V.disassemble (V.assemble (V.disassemble (V.assemble pSum))))

      val () = section "labels vs numeric targets are equivalent"
      val byLabel = V.assemble "push 1\njmp skip\npush 2\nlabel skip:\nhalt\n"
      val byIndex = V.assemble "push 1\njmp 3\npush 2\nhalt\n"
      val () = checkEq "label and index assemble alike" (toL byLabel, toL byIndex)
      val () = checkInt "jump skips the dead push" (1, top (V.run byLabel))

      val () = section "comments and blank lines ignored"
      val () = checkInt "comment-only lines"
                 (5, top (go "; a comment\n\npush 2   ; inline\npush 3\nadd\nhalt\n"))

      val () = section "oversized integer operands (cross-compiler bounded parse)"
      (* An operand past the fixed 32-bit range must be rejected with the
         documented `Assemble` exception, never a raw `Overflow`. MLton's
         `Int.fromString` raises `Overflow` past 2^31 while Poly/ML accepts up
         to 2^62, so an unbounded parse both crashes MLton and diverges across
         compilers on byte-identical output. `parseInt` must return NONE out of
         range, letting `assemble` raise `Assemble` uniformly. *)
      fun assembleErr src =
        (ignore (V.assemble src); "no-exn")
        handle V.Assemble _ => "assemble"
             | Overflow    => "overflow"
             | _           => "other"
      val () = checkString "push 2147483648 -> Assemble, not Overflow"
                 ("assemble", assembleErr "push 2147483648\nhalt\n")
      val () = checkString "push 999999999999 -> Assemble, not Overflow"
                 ("assemble", assembleErr "push 999999999999\nhalt\n")
      val () = checkString "push -2147483649 -> Assemble, not Overflow"
                 ("assemble", assembleErr "push -2147483649\nhalt\n")
      val () = checkString "jmp 999999999999 -> Assemble (bad label), not Overflow"
                 ("assemble", assembleErr "jmp 999999999999\nhalt\n")
      (* the in-range boundary values still assemble and run *)
      val () = checkInt "push 2147483647 (max 32-bit) still works"
                 (2147483647, top (go "push 2147483647\nhalt\n"))
      val () = checkInt "push -2147483648 (min 32-bit) still works"
                 (~2147483648, top (go "push -2147483648\nhalt\n"))
      val () = checkInt "normal small operand still works"
                 (42, top (go "push 42\nhalt\n"))

      val () = section "32-bit arithmetic: overflow faults on both compilers"
      fun ends src =
        let val st = go src
        in String.concatWith "," (List.map Int.toString (#stack st)) ^ "|"
           ^ statusStr (#status st) end
        handle Overflow => "raised Overflow"
      fun checkOvf name src =
        checkString name ("|faulted:integer overflow", "|" ^ statusStr (#status (go src)))
        handle Overflow => check (name ^ " (raised Overflow)") false
      val () = checkOvf "max + 1" "push 2147483647\npush 1\nadd\nhalt\n"
      val () = checkOvf "min - 1" "push -2147483648\npush 1\nsub\nhalt\n"
      val () = checkOvf "65536 * 65536" "push 65536\ndup\nmul\nhalt\n"
      val () = checkOvf "neg min" "push -2147483648\nneg\nhalt\n"
      val () = checkOvf "min / -1" "push -2147483648\npush -1\ndiv\nhalt\n"
      val () = checkString "min % -1 = 0"
                 ("0|halted", ends "push -2147483648\npush -1\nmod\nhalt\n")
      val () = checkString "max - 1 + 1 = max"
                 ("2147483647|halted", ends "push 2147483646\npush 1\nadd\nhalt\n")
      val () = checkString "neg max"
                 ("~2147483647|halted", ends "push 2147483647\nneg\nhalt\n")
      val () = checkString "-65536 * 32768 = min"
                 ("~2147483648|halted", ends "push -65536\npush 32768\nmul\nhalt\n")
      (* only a compiler with a wider int can build this program at all *)
      val widest = valOf Int.maxInt handle Option => 2147483647
      val () = check "hand-built PUSH above 32 bits faults"
                 (widest <= 2147483647
                  orelse isFault (#status (V.run (Vector.fromList [V.PUSH widest]))))

      val () = section "malformed integer operands"
      fun assembleMsg src =
        (V.disassemble (V.assemble src)) handle V.Assemble m => "Assemble: " ^ m
      val () = checkString "push 0x1F" ("Assemble: expected integer operand: push 0x1F",
                                        assembleMsg "push 0x1F\n")
      val () = checkString "push 12abc" ("Assemble: expected integer operand: push 12abc",
                                         assembleMsg "push 12abc\n")
      val () = checkString "load 1-" ("Assemble: expected integer operand: load 1-",
                                      assembleMsg "load 1-\n")
      val () = checkString "push -" ("Assemble: expected integer operand: push -",
                                     assembleMsg "push -\n")
      val () = checkString "push ~7" ("push -7\n", assembleMsg "push ~7\n")
      val () = checkString "jmp 1st resolves the label, not index 1"
                 ("jmp 2\nhalt\nhalt\n", assembleMsg "jmp 1st\nhalt\n1st:\nhalt\n")

      val () = section "label definitions are validated"
      val () = checkString "duplicate label"
                 ("Assemble: duplicate label: a",
                  assembleMsg "a:\npush 1\nlabel a:\npush 2\njmp a\n")
      val () = checkString "integer label"
                 ("Assemble: label name is an integer: 5", assembleMsg "jmp 5\n5:\nhalt\n")
      val () = checkString "negative integer label"
                 ("Assemble: label name is an integer: -5", assembleMsg "label -5:\nhalt\n")
      val () = checkString "bare colon"
                 ("Assemble: empty label name", assembleMsg ":\nhalt\n")
      val () = checkString "label with empty name"
                 ("Assemble: empty label name", assembleMsg "label :\nhalt\n")
      val () = checkString "names differing in case stay distinct"
                 ("jmp 1\nhalt\n", assembleMsg "a:\njmp A\nA:\nhalt\n")
    in
      Harness.run ()
    end

  val run = runAll
end
