type name = string
type value_id = int
type integer = Integer_kind
type named = Named
type ssa = SSA
type statement_tree = Statement_tree
type block_terminators = Block_terminators

type ('kind, 'value_form) expression =
  | IntegerLiteral : Z.t -> (integer, 'value_form) expression
  | IntegerReference : name -> (integer, named) expression
  | IntegerIntegerAdd : {
      left : (integer, named) expression;
      right : (integer, named) expression;
    } -> (integer, named) expression
  | SSAReference : value_id -> ('kind, ssa) expression
  | SSAIntegerIntegerAdd : {
      left : value_id;
      right : value_id;
    } -> (integer, ssa) expression

type 'kind definition = {
  identity : value_id;
  value : ('kind, ssa) expression;
}

type 'kind computation = {
  intermediates : integer definition list;
  result : 'kind definition;
}

type ('value_form, 'control_form) statement =
  | Pass : ('value_form, statement_tree) statement
  | Sequence :
      ('value_form, statement_tree) statement *
      ('value_form, statement_tree) statement ->
      ('value_form, statement_tree) statement

  | MutableIntegerDeclaration : {
      name : name;
      initialiser : (integer, named) expression;
    } -> (named, 'control_form) statement
  | IntegerAssignment : {
      target : name;
      value : (integer, named) expression;
    } -> (named, 'control_form) statement
  | IntegerReturn :
      (integer, named) expression -> (named, statement_tree) statement

  | IntegerDefinition :
      integer computation -> (ssa, 'control_form) statement
  | SSAIntegerReturn :
      integer computation -> (ssa, statement_tree) statement

type 'value_form terminator =
  | ReturnInteger :
      (integer, named) expression -> named terminator
  | SSAReturnInteger : integer computation -> ssa terminator

type 'value_form block = {
  operations : ('value_form, block_terminators) statement list;
  terminator : 'value_form terminator;
}

type ('value_form, 'control_form) declaration =
  | Function : {
      body : ('value_form, statement_tree) statement;
    } -> ('value_form, statement_tree) declaration
  | BlockFunction : {
      body : 'value_form block;
    } -> ('value_form, block_terminators) declaration

type ('value_form, 'control_form) program =
  ('value_form, 'control_form) declaration list

type typed_ast = (named, statement_tree) program
type named_blocks = (named, block_terminators) program
type ssa_blocks = (ssa, block_terminators) program
