open Ast.Ast_types
open Core

let indent_space = "   "

let rec pprint_expr ppf ~indent expr =
    let print_expr = Fmt.pf ppf "%sExpr: %s@." indent in
    let new_indent = indent_space ^ indent in
    match expr with
    | Int (_, i) -> print_expr (Fmt.str "Int:%d" i)
    | Float (_, f) -> print_expr (Fmt.str "Float:%f" f)
    | String (_, i) -> print_expr (Fmt.str "StringLit: %s" i)
    | Neg (_, un) -> 
            print_expr (Fmt.str "Neg: ");
            pprint_expr ppf ~indent:new_indent un
    | Identifier (_, id) -> (
        match id with
            | Variable var_name ->
                    print_expr (Fmt.str "Var: %s" (Var_name.to_string var_name))
    )
    | If (_, cond_expr, then_expr, else_expr) -> (
            print_expr "If";
            pprint_expr ppf ~indent:new_indent cond_expr;
            pprint_block_expr ppf ~indent:new_indent ~block_name: "Then" then_expr;
            match else_expr with
                | Some expr -> pprint_block_expr ppf ~indent:new_indent ~block_name: "Else" expr
                | None -> print_expr ""
    )

    | BinOp (_, bin_op, expr1, expr2) ->
            print_expr (Fmt.str "Bin Op: %s" (string_of_bin_op bin_op));
            pprint_expr ppf ~indent:new_indent expr1;
            pprint_expr ppf ~indent:new_indent expr2;
    | Array (_, exprs) ->
            List.iter ~f:(pprint_expr ppf ~indent:new_indent) exprs
    | MemberAccess (_, expr, parent) ->
            print_expr (Fmt.str "Access:%s" parent);
            pprint_expr ppf ~indent:new_indent expr
    | Call (_, expr, args) ->
            print_expr "CallFn";
            pprint_expr ppf ~indent:new_indent expr;
            print_expr "Args: ";
            List.iter ~f:(pprint_expr ppf ~indent) args

and pprint_stmts ppf ~indent stmt =
    let print_stmt = Fmt.pf ppf "%sStmt: %s@." indent in
    let new_indent = indent_space ^ indent in
    match stmt with
    | ExprStmt (_, bound_expr) ->
            pprint_expr ppf ~indent:new_indent bound_expr
    | Let (_, var_name, bound_expr) ->
            print_stmt (Fmt.str "Let var: %s" (Var_name.to_string var_name));
            pprint_expr ppf ~indent:new_indent bound_expr
    | Const (_, const_name, bound_expr) ->
            print_stmt (Fmt.str "Const var: %s" (Var_name.to_string const_name));
            pprint_expr ppf ~indent:new_indent bound_expr
    | Loop (_, stmts) -> List.iter ~f:(pprint_stmts ppf ~indent) stmts


and pprint_args ppf ~indent = function
    | []   -> Fmt.pf ppf "%s()@." indent
    | args -> List.iter ~f:(pprint_expr ppf ~indent) args

and pprint_block_expr ppf ~indent ~block_name (Block (_, stmts, _)) = 
    let new_indent = indent_space ^ indent in
    Fmt.pf ppf "%s%s block@." indent block_name;
    List.iter ~f:(pprint_stmts ppf ~indent:new_indent) stmts

let pprint_program ppf (Func (_, name, _, main_stmt)) =
    Fmt.pf ppf "Program@.";
    let indent = "└──" in
    List.iter ~f:(pprint_stmts ppf ~indent) main_stmt

