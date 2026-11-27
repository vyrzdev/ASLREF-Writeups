"""Compile the document's example; check representation errors and both pass orders."""
from pathlib import Path
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parent
COMPILER = ["opam", "exec", "--switch=aslref", "--", "ocamlfind", "ocamlc",
            "-package", "zarith", "-w", "+8", "-warn-error", "+8"]

SEMANTICS = r'''
open Shared_ast
open Passes
module Values = Map.Make (Int)

let rec named_expression env = function
  | IntegerLiteral value -> value
  | IntegerReference name -> Names.find name env
  | IntegerIntegerAdd {left; right} ->
      Z.add (named_expression env left) (named_expression env right)

type execution = Continuing of Z.t Names.t | Returned of Z.t

let rec named_statement env = function
  | Pass -> Continuing env
  | Sequence (left, right) ->
      (match named_statement env left with
       | Continuing env -> named_statement env right
       | Returned _ as result -> result)
  | MutableIntegerDeclaration {name; initialiser} ->
      Continuing (Names.add name (named_expression env initialiser) env)
  | IntegerAssignment {target; value} ->
      assert (Names.mem target env);
      Continuing (Names.add target (named_expression env value) env)
  | IntegerReturn value -> Returned (named_expression env value)

let named_function = function
  | Function {body} ->
      match named_statement Names.empty body with
      | Returned value -> value
      | Continuing _ -> failwith "source function fell through"

let ssa_expression env = function
  | IntegerLiteral value -> value
  | SSAReference identity -> Values.find identity env
  | SSAIntegerIntegerAdd {left; right} ->
      Z.add (Values.find left env) (Values.find right env)

(* Checking while evaluating catches duplicate IDs and forward/missing uses. *)
let definition env {identity; value} =
  assert (not (Values.mem identity env));
  let value = ssa_expression env value in
  Values.add identity value env

let computation env {intermediates; result} =
  let env = List.fold_left definition env intermediates in
  let env = definition env result in
  env, Values.find result.identity env

let ssa_function = function
  | BlockFunction {body} ->
      let env = List.fold_left (fun env
          (operation : (ssa, block_terminators) statement) ->
        match operation with
        | IntegerDefinition value -> fst (computation env value)
      ) Values.empty body.operations in
      match body.terminator with
      | SSAReturnInteger value -> snd (computation env value)

let lit n = IntegerLiteral (Z.of_int n)
let ref_ name = IntegerReference name
let add left right = IntegerIntegerAdd {left; right}
let seq left right = Sequence (left, right)
let local name initialiser = MutableIntegerDeclaration {name; initialiser}
let assign target value = IntegerAssignment {target; value}
let ret value = IntegerReturn value

let cases = [
  ret (add (ref_ "a") (add (lit 2) (lit 3)));
  seq (local "x" (add (ref_ "a") (lit 1)))
    (seq (assign "x" (add (ref_ "x") (add (lit 2) (lit 3)))) (ret (ref_ "x")));
  seq (local "x" (ref_ "a"))
    (seq (assign "x" (add (ref_ "x") (ref_ "x")))
      (seq (assign "x" (add (ref_ "x") (lit (-7)))) (ret (ref_ "x"))));
  seq Pass (seq (ret (ref_ "a")) Pass);
  seq (local "x" (lit 0))
    (seq (ret (ref_ "a")) (assign "x" (lit 100)));
  seq (seq (ret (ref_ "a")) (ret (lit 999))) (ret (lit 1000));
  seq (seq (local "x" (ref_ "a")) (assign "x" (lit 42)))
    (seq Pass (ret (ref_ "x")));
  seq (local "x" (ref_ "a"))
    (seq (local "y" (ref_ "x"))
      (seq (assign "x" (lit 19)) (ret (ref_ "y"))));
]

let inputs = [Z.of_int (-9); Z.zero; Z.one;
  Z.of_string "10000000000000000000000000000000000000000000"]

let () =
  List.iter (fun body ->
    List.iter (fun input ->
      let source = Function {
        body = seq (local "a" (IntegerLiteral input)) body;
      } in
      let control_first = lower_ssa (lower_control [source]) in
      let ssa_first = lower_control (lower_ssa [source]) in
      assert (control_first = ssa_first);
      let expected = named_function source in
      assert (Z.equal expected (ssa_function (List.hd control_first)));
      assert (Z.equal expected (ssa_function (List.hd ssa_first))))
      inputs
  ) cases;
  (match control_body (Pass : (named, statement_tree) statement) with
   | exception Invalid_argument _ -> ()
   | _ -> failwith "fallthrough was accepted");
  print_endline "8 programs x 4 inputs: both orders agree with source; IDs are valid"
'''

REJECTED = {
    "assignment in SSA": """
let bad : (ssa, statement_tree) statement =
  IntegerAssignment {target = "x"; value = IntegerLiteral Z.zero}
""",
    "return in block operations": """
let bad : named block = {
  operations = [IntegerReturn (IntegerLiteral Z.zero)];
  terminator = ReturnInteger (IntegerLiteral Z.zero);
}
""",
    "nested expression as SSA operand": """
let sum = SSAIntegerIntegerAdd {left = 0; right = 1}
let bad = SSAIntegerIntegerAdd {left = sum; right = 1}
""",
    "literal as SSA operand": """
let bad = SSAIntegerIntegerAdd {left = IntegerLiteral Z.zero; right = 1}
""",
    "named return in SSA function": """
let bad : (ssa, statement_tree) declaration =
  Function {body = IntegerReturn (IntegerLiteral Z.zero)}
""",
    "incorrect result kind": """
type boolean = Boolean_kind
let bad : (boolean, named) expression = IntegerIntegerAdd {
  left = IntegerLiteral Z.zero; right = IntegerLiteral Z.one;
}
""",
}


def run(args, cwd):
    return subprocess.run(args, cwd=cwd, text=True, capture_output=True)


with tempfile.TemporaryDirectory(prefix="representation-example-") as directory:
    build = Path(directory)
    for name in ("shared_ast", "passes"):
        (build / f"{name}.ml").write_text((ROOT / f"{name}.ml").read_text())
    (build / "semantics.ml").write_text(SEMANTICS)
    result = run(COMPILER + ["-linkpkg", "shared_ast.ml", "passes.ml", "semantics.ml",
                            "-o", "check"], build)
    if result.returncode:
        raise SystemExit(result.stdout + result.stderr)
    result = run(["opam", "exec", "--switch=aslref", "--", str(build / "check")], build)
    if result.returncode:
        raise SystemExit(result.stdout + result.stderr)
    print(result.stdout.strip())
    for name, source in REJECTED.items():
        (build / "rejected.ml").write_text("open Shared_ast\n" + source)
        result = run(COMPILER + ["-c", "rejected.ml"], build)
        if result.returncode == 0 or "Error:" not in result.stderr:
            raise SystemExit(f"Expected a type error: {name}\n{result.stderr}")
    print(f"{len(REJECTED)} incompatible constructions rejected")
