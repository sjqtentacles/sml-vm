(* demo.sml - assemble and run a few programs on the bytecode VM. Deterministic:
   identical output on every run and under both compilers. *)

structure V = Vm

fun line s = print (s ^ "\n")

fun topOf st = case #stack st of x :: _ => Int.toString x | [] => "(empty)"

(* (2 + 3) * 4 *)
val arith = "push 2\npush 3\nadd\npush 4\nmul\nhalt\n"

(* sum 1..10 with an explicit counted loop *)
val sumLoop =
    "push 0\nstore 0\n\
    \push 1\nstore 1\n\
    \label loop:\n\
    \load 1\npush 10\ngt\njnz end\n\
    \load 0\nload 1\nadd\nstore 0\n\
    \load 1\npush 1\nadd\nstore 1\n\
    \jmp loop\n\
    \label end:\nload 0\nhalt\n"

(* recursive factorial via CALL/RET *)
val fac5 =
    "push 5\ncall fac\nhalt\n\
    \label fac:\n\
    \dup\npush 2\nlt\njz rec\n\
    \pop\npush 1\nret\n\
    \label rec:\n\
    \dup\npush 1\nsub\ncall fac\nmul\nret\n"

(* print the squares 1, 4, 9 *)
val squares =
    "push 1\ndup\nmul\nprint\n\
    \push 2\ndup\nmul\nprint\n\
    \push 3\ndup\nmul\nprint\nhalt\n"

val () = line "Disassembly of (2+3)*4:"
val () = print (V.disassemble (V.assemble arith))

val () = line ""
val () = line ("(2+3)*4              = " ^ topOf (V.run (V.assemble arith)))
val () = line ("sum 1..10 (loop)     = " ^ topOf (V.run (V.assemble sumLoop)))
val () = line ("5! (recursive)       = " ^ topOf (V.run (V.assemble fac5)))

val () = line ""
val () = line "Running the 'squares' program (PRINT output):"
val () = print (#output (V.runWith (V.assemble squares) []))
