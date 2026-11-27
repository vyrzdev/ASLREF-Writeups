open Shared_ast

(* The fragment has no branches. A return discards the remaining suffix;
   a function that falls through is outside the normalisation contract. *)
let prepend operation = Option.map (fun block ->
  {block with operations = operation :: block.operations})

let rec gather : type v.
    (v, statement_tree) statement -> v block option -> v block option =
  fun statement suffix ->
    match statement with
    | Pass -> suffix
    | Sequence (left, right) -> gather left (gather right suffix)
    | IntegerReturn value ->
        Some {operations = []; terminator = ReturnInteger value}
    | SSAIntegerReturn value ->
        Some {operations = []; terminator = SSAReturnInteger value}
    | MutableIntegerDeclaration {name; initialiser} ->
        prepend (MutableIntegerDeclaration {name; initialiser}) suffix
    | IntegerAssignment {target; value} ->
        prepend (IntegerAssignment {target; value}) suffix
    | IntegerDefinition computation ->
        prepend (IntegerDefinition computation) suffix

let control_body statement =
  match gather statement None with
  | Some block -> block
  | None -> invalid_arg "integer function falls through"

let control_declaration : type v.
    (v, statement_tree) declaration -> (v, block_terminators) declaration =
  function
  | Function {body} ->
      BlockFunction {body = control_body body}

let lower_control : type v.
    (v, statement_tree) program -> (v, block_terminators) program =
  fun program -> List.map control_declaration program

module Names = Map.Make (String)
type environment = value_id Names.t

let fresh_supply () =
  let next = ref 0 in
  fun () -> let identity = !next in incr next; identity

let define fresh value = {identity = fresh (); value}

(* Each source expression becomes a computation. In particular, a return
   owns its computation in both control forms: no block is needed here. *)
let rec lower_expression fresh env = function
  | IntegerLiteral value ->
      {intermediates = []; result = define fresh (IntegerLiteral value)}
  | IntegerReference name ->
      {intermediates = [];
       result = define fresh (SSAReference (Names.find name env))}
  | IntegerIntegerAdd {left; right} ->
      let left = lower_expression fresh env left in
      let right = lower_expression fresh env right in
      {intermediates =
         left.intermediates @ [left.result] @
         right.intermediates @ [right.result];
       result = define fresh (SSAIntegerIntegerAdd {
         left = left.result.identity;
         right = right.result.identity;
       })}

let lower_binding fresh env target value =
  let computation = lower_expression fresh env value in
  Names.add target computation.result.identity env, computation

let lower_return fresh env value = lower_expression fresh env value

(* The Boolean records termination of the processed prefix. Do not visit
   an unreachable suffix just to rebuild it for the other control pass. *)
let rec ssa_tree fresh env = function
  | Pass -> env, Pass, false
  | Sequence (left, right) ->
      let env, left, returns = ssa_tree fresh env left in
      if returns then env, left, true
      else
        let env, right, returns = ssa_tree fresh env right in
        env, Sequence (left, right), returns
  | MutableIntegerDeclaration {name; initialiser} ->
      let env, computation = lower_binding fresh env name initialiser in
      env, IntegerDefinition computation, false
  | IntegerAssignment {target; value} ->
      let env, computation = lower_binding fresh env target value in
      env, IntegerDefinition computation, false
  | IntegerReturn value ->
      env, SSAIntegerReturn (lower_return fresh env value), true

let ssa_operation fresh env
    (operation : (named, block_terminators) statement)
    : environment * (ssa, block_terminators) statement =
  match operation with
  | MutableIntegerDeclaration {name; initialiser} ->
      let env, computation = lower_binding fresh env name initialiser in
      env, IntegerDefinition computation
  | IntegerAssignment {target; value} ->
      let env, computation = lower_binding fresh env target value in
      env, IntegerDefinition computation

let ssa_block fresh env block =
  let env, reversed = List.fold_left (fun (env, operations) operation ->
    let env, operation = ssa_operation fresh env operation in
    env, operation :: operations
  ) (env, []) block.operations in
  let terminator = match block.terminator with
    | ReturnInteger value -> SSAReturnInteger (lower_return fresh env value)
  in
  {operations = List.rev reversed; terminator}

let ssa_declaration : type c.
    (named, c) declaration -> (ssa, c) declaration = function
  | Function {body} ->
      let fresh = fresh_supply () in
      let _, body, _ = ssa_tree fresh Names.empty body in
      Function {body}
  | BlockFunction {body} ->
      let fresh = fresh_supply () in
      BlockFunction {body = ssa_block fresh Names.empty body}

let lower_ssa : type c. (named, c) program -> (ssa, c) program =
  fun program -> List.map ssa_declaration program
