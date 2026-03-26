(** Part 1: Parsing *)
let parse_exp_tests : (string * exp option) list = [
  ("", None);
  ("1", Some (ConstI 1));
  ("1+1", Some (PrimBop (ConstI 1, Plus, ConstI 1)));
  ("true", Some (ConstB true));
  ("12345", Some (ConstI 12345));
  ("(123)"), Some (ConstI 123);
  ("x", Some (Var "x")); 
  

  
  
]

let rec exp_parser i =
  let open Parser in
  (** Use [identifier] and [keyword] in your implementation,
      not [identifier_except] and [keyword_among] directly *)
  let identifier, keyword =
    let keywords = ["true"; "false"; "let"; "in"; "end"; "if"; "then"; "else"; "fn"; "rec"] in
    identifier_except keywords, keyword_among keywords
  in
  (** You may need to define helper parsers depending on [exp_parser] here *)
  let exp_parser_impl =
    
  
    fun input ->
      let atomic_exp_parser: exp Parser.t = 
        let open Parser in
        first_of [
          lexeme (const_map (ConstB true) (accept_string "true"));
          lexeme (const_map (ConstB false) (accept_string "false"));
          map (fun digits_str -> ConstI (int_of_string digits_str)) digits; 
          map (fun var_str -> Var var_str) (identifier_except ["true"; "false"; "let"; "in"; "end"; "if"; "then"; "else"; "fn"; "rec"]);
          between (symbol "(") (symbol ")") exp_parser 
        ]

      in 
      
      let applicative_exp_parser =
        atomic_exp_parser |*> fun first_exp ->
          many (spaces |>> atomic_exp_parser) |*> fun exp_list ->
            of_value (List.fold_left (fun acc exp -> Apply (acc, exp)) first_exp exp_list)
      in
      
      let negatable_exp_parser i =
        let ident_parser = identifier_except ["let"; "in"; "end"; "if"; "then"; "else"; "fn"; "rec"; "true"; "false"] in
        let let_comma_parser =
          symbol "let" |>> symbol "(" |>> ident_parser |*> fun ident1 ->
              symbol "," |>> ident_parser |*> fun ident2 ->
                  symbol ")" |>> symbol "=" |>> exp_parser |*> fun exp1 ->
                      symbol "in" |>> exp_parser |*> fun exp2 ->
                          symbol "end" |>> 
                          of_value (LetComma(ident1, ident2, exp1, exp2))
        in
        let let_binding_parser =
          symbol "let" |>> ident_parser |*> fun ident ->
              symbol "=" |>> exp_parser |*> fun exp1 ->
                  symbol "in" |>> exp_parser |*> fun exp2 ->
                      symbol "end" |>> 
                      of_value (Let(ident, exp1, exp2))
        in
        let if_then_else_parser: exp Parser.t =
          
          symbol "if" |>> exp_parser |*> fun cond ->
              symbol "then" |>> exp_parser |*> fun exp1 ->
                  symbol "else" |>> exp_parser |*> fun exp2 ->
                      of_value (If(cond, exp1, exp2))
        in
        let fn_parser =
          symbol "fn" |>> ident_parser |*> fun ident ->
              optional (symbol ":" |>> typ_parser) |*> fun type_opt ->
                symbol "=>" |>> exp_parser |*> fun body ->
                    of_value (Fn(ident, type_opt, body))
        in
        let rec_parser =
          symbol "rec" |>> ident_parser |*> fun ident ->
              optional (symbol ":" |>> typ_parser) |*> fun type_opt ->
                symbol "=>" |>> exp_parser |*> fun body ->
                    of_value (Rec(ident, type_opt, body))
        in

        first_of [
          let_comma_parser;
          let_binding_parser;
          if_then_else_parser; 
          fn_parser;
          rec_parser;
          applicative_exp_parser
        ] i
      in
      
      let negation_exp_parser : exp Parser.t =
        let open Parser in
        prefix_op 
          (map (fun _ -> Negate) (symbol "-")) 
          negatable_exp_parser 
          (fun op e -> match op with 
             | Negate -> PrimUop (Negate, e)
             | _ -> failwith "Unexpected operator")
      in
      
      let rec multiplicative_exp_parser =
        let open Parser in 
        map2 (List.fold_left (fun acc (op, neg_exp) -> PrimBop(acc, op, neg_exp)))
          negation_exp_parser
          (many (symbol "*" |*> fun _ -> negation_exp_parser |*> fun exp -> of_value (Times, exp)))
      in
      
      let additive_exp_parser =
        let open Parser in
        let multiplicative_exp = multiplicative_exp_parser in
        let add_op = symbol "+" |>> of_value (fun (e1, e2) -> PrimBop(e1, Plus, e2)) in
        let sub_op = symbol "-" |>> of_value (fun (e1, e2) -> PrimBop(e1, Minus, e2)) in
        let operation = first_of [add_op; sub_op] in
        left_assoc_op operation multiplicative_exp (fun e op e' -> op (e, e'))

      in
      
      let comparative_exp_parser: exp Parser.t =
        let open Parser in
        let equals_op = symbol "=" |>> of_value Equals in
        let less_than_op = symbol "<" |>> of_value LessThan in
        let comparison_op = first_of [equals_op; less_than_op] in
        let parser_helper =
          (additive_exp_parser |*> fun left_exp ->
              optional (comparison_op |*> fun op -> additive_exp_parser |*> fun right_exp -> of_value (op, right_exp))
              |*> function
                | Some (op, right_exp) -> of_value (PrimBop(left_exp, op, right_exp))
                | None -> of_value left_exp
          )
        in
        parser_helper
      in
      
      let exp_parser: exp Parser.t =
        let open Parser in
        let comma_op = symbol "," in
        comparative_exp_parser |*> fun first_exp ->
          optional (comma_op |>> comparative_exp_parser) |*> function
            | Some second_exp -> of_value (Comma(first_exp, second_exp))
            | None -> of_value first_exp
      in
      
      
      exp_parser input
      
      

  in
  exp_parser_impl i

(** DO NOT Change This Definition *)
let parse_exp : string -> exp option =
  let open Parser in
  run (between spaces eof exp_parser)

    































(** Part 2: Type Inference *)
let typ_infer_test_helper_tests : ((Context.t * exp) * typ option) list = [
  ((Context.empty, ConstB true), Some Bool)
]


let rec typ_infer (ctx : Context.t) (e : exp) : typ =
  match e with
  | ConstI _ -> Int
  | PrimBop (e1, bop, e2) ->
      let ((t1, t2), t3) = bop_type bop in
      if typ_infer ctx e1 = t1 && typ_infer ctx e2 = t2
      then t3
      else raise TypeInferenceError
  | PrimUop (uop, e') ->
      let (t1, t2) = uop_type uop in
      if typ_infer ctx e' = t1
      then t2
      else raise TypeInferenceError

  | ConstB _ -> Bool
  | If (e', e1, e2) -> if typ_infer ctx e' = Bool
      then
        let t1 = typ_infer ctx e1 in
        let t2 = typ_infer ctx e2 in
        if t1 = t2 then t1 else raise TypeInferenceError
      else raise TypeInferenceError

  | Comma (e1, e2) -> Pair (typ_infer ctx e1, typ_infer ctx e2)
  | LetComma (x, y, e1, e2) -> let t1 = typ_infer ctx e1 in
      (match t1 with
       | Pair (tx, ty) ->
           let ctx_x = Context.extend ctx (x, tx) in
           let ctx' = Context.extend ctx_x (y, ty) in
           typ_infer ctx' e2
       | _ -> raise TypeInferenceError)
  | Fn (x, Some t, e') -> 
      let ctx' = Context.extend ctx (x, t) in
      let body_type = typ_infer ctx' e' in
      Arrow(t, body_type)
  | Apply (e1, e2) -> 
      let t1 = typ_infer ctx e1 in
      let t2 = typ_infer ctx e2 in
      (match t1 with
       | Arrow (param_type, return_type) ->
           if param_type = t2 then return_type
           else raise TypeInferenceError
       | _ -> raise TypeInferenceError)

  | Rec (f, Some t, e') -> 
      let ctx' = Context.extend ctx (f, t) in
      let inferred_body_type = typ_infer ctx' e' in
      if inferred_body_type = t then t
      else raise TypeInferenceError
  | Let (x, e1, e2) -> 
      let t1 = typ_infer ctx e1 in
      let ctx' = Context.extend ctx (x, t1) in
      typ_infer ctx' e2
  | Var x ->
      begin
        match Context.lookup ctx x with
        | Some t -> t
        | None -> raise TypeInferenceError
      end

  (** You can ignore these cases for Part 2 *)
  | Fn (_, None, _) -> raise IgnoredInPart2
  | Rec (_, None, _) -> raise IgnoredInPart2

(** DO NOT Change This Definition *)
let typ_infer_test_helper ctx e =
  try
    Some (typ_infer ctx e)
  with
  | TypeInferenceError -> None
    
    













(** Part 3: Substitution & Evaluation *)
let free_vars_test_helper_tests : (exp * ident list) list = [
  (ConstI 5, []);
  (Var "x", ["x"])
]

let rec free_vars (e : exp) : IdentSet.t =
  match e with
  | ConstI _ -> IdentSet.empty
  | PrimBop (e1, _, e2) -> IdentSet.union (free_vars e1) (free_vars e2)
  | PrimUop (_, e') -> free_vars e'

  | ConstB _ -> IdentSet.empty
  | If (e', e1, e2) -> IdentSet.union (free_vars e') (IdentSet.union (free_vars e1) (free_vars e2))

  | Comma (e1, e2) -> IdentSet.union (free_vars e1) (free_vars e2)
  | LetComma (x, y, e1, e2) -> let e1_fvs = free_vars e1 in
      let e2_fvs = IdentSet.remove y (IdentSet.remove x (free_vars e2)) in
      IdentSet.union e1_fvs e2_fvs
  | Fn (x, tOpt, e') -> IdentSet.remove x (free_vars e')
  | Apply (e1, e2) ->  IdentSet.union (free_vars e1) (free_vars e2)

  | Rec (f, tOpt, e') -> IdentSet.remove f (free_vars e')
  | Let (x, e1, e2) -> IdentSet.union (free_vars e1) (IdentSet.remove x (free_vars e2))
  | Var x -> IdentSet.singleton x

(** DO NOT Change This Definition *)
let free_vars_test_helper e = IdentSet.elements (free_vars e)

let subst_tests : (((exp * ident) * exp) * exp) list = [
  (((ConstI 5, "x"), PrimBop (ConstI 2, Plus, Var "x")), PrimBop (ConstI 2, Plus, ConstI 5))
]





let rec subst ((d, z) : exp * ident) (e : exp) : exp =
  let rename ((x, e) : ident * exp) : ident * exp =
    let x' = fresh_ident x in
    (x', subst (Var x', x) e)
  in
  match e with
  | ConstI _ -> e
  | PrimBop (e1, bop, e2) -> PrimBop (subst (d, z) e1, bop, subst (d, z) e2)
  | PrimUop (uop, e') -> PrimUop (uop, subst (d, z) e')

  | ConstB _ -> e
  | If (e', e1, e2) -> If (subst (d, z) e', subst (d, z) e1, subst (d, z) e2)

  | Comma (e1, e2) -> Comma (subst (d, z) e1, subst (d, z) e2)
  | LetComma (x, y, e1, e2) -> 
      let e1' = subst (d, z) e1 in
      let (x', e2') = if x = z || IdentSet.mem x (free_vars d) then
          let x_new = fresh_ident x in
          (x_new, subst (Var x_new, x) e2)
        else
          (x, e2)
      in
      let (y', e2'') = if y = z || IdentSet.mem y (free_vars d) then
          let y_new = fresh_ident y in
          (y_new, subst (Var y_new, y) e2')
        else
          (y, e2')
      in
      LetComma (x', y', e1', subst (d, z) e2'')
        
        



  | Fn (x, tOpt, e') -> if x = z then
        Fn (x, tOpt, e')  
      else
        let (x', e'') = if IdentSet.mem x (free_vars d) then rename (x, e') else (x, e') in
        Fn (x', tOpt, subst (d, z) e'')
  | Apply (e1, e2) -> Apply (subst (d, z) e1, subst (d, z) e2)

  | Rec (f, tOpt, e') -> if f = z then
        Rec (f, tOpt, e')  
      else
        let (f', e'') = if IdentSet.mem f (free_vars d) then rename (f, e') else (f, e') in
        Rec (f', tOpt, subst (d, z) e'')

  | Let (x, e1, e2) -> let e1' = subst (d, z) e1 in
      let e1' = subst (d, z) e1 in
      if x = z || IdentSet.mem x (free_vars d) then
        let x' = fresh_ident x in 
        let e2' = subst (Var x', x) e2 in 
        Let (x', e1', subst (d, z) e2')
      else 
        Let (x, e1', subst (d, z) e2)
 
  
  
  
  | Var x ->
      if x = z
      then d
      else e

let eval_test_helper_tests : (exp * exp option) list = [
  (Var "x", None);
  (ConstI 5, Some (ConstI 5));
  (PrimBop (ConstI 5, Minus, ConstI 5), Some (ConstI 0))
]










let rec eval (e : exp) : exp =
  match e with
  | ConstI _ -> e
  | PrimBop (e1, bop, e2) ->
      begin
        match eval e1, eval e2 with
        | ConstI n1, ConstI n2 ->
            begin
              match bop with
              | Equals -> ConstB (n1 = n2)
              | LessThan -> ConstB (n1 < n2)
              | Plus -> ConstI (n1 + n2)
              | Minus -> ConstI (n1 - n2)
              | Times -> ConstI (n1 * n2)
            end
        | _ -> raise EvaluationStuck
      end
  | PrimUop (_, e) ->
      begin
        match eval e with
        | ConstI n -> ConstI (- n)
        | _ -> raise EvaluationStuck
      end

  | ConstB _ -> e
  | If (e', e1, e2) -> (match eval e' with
      | ConstB true -> eval e1
      | ConstB false -> eval e2
      | _ -> raise EvaluationStuck)

  | Comma (e1, e2) -> Comma (eval e1, eval e2)
  | LetComma (x, y, e1, e2) -> (
      match eval e1 with
      |Comma (vx,vy) -> 
          let r' = subst (vy,y) e2 in
          let s' = subst (vx,x) r' in
          eval s'
      |_ -> raise EvaluationStuck)
      
      
      
  | Fn (x, tOpt, e') -> Fn (x, tOpt, e')
                          
                          

  | Apply (e1, e2) -> (
      match eval e1 with 
      |Fn (x, tOpt, e1') -> 
          let v2 = eval e2 in 
          let v = subst (v2,x) e1' in 
          eval v
      |_ -> raise EvaluationStuck
    )
      
      
      
      
      
      
      

  | Rec (f, tOpt, e') ->(
      eval (subst (Rec (f, tOpt, e'), f) e')

            
    )
      
      
  | Let (x, e1, e2) -> (
      let v1 = eval e1  in
      let v = eval (subst (v1,x) e2)
      in v
            
    )
          
      
      
  | Var _ -> raise EvaluationStuck

(** DO NOT Change This Definition *)
let eval_test_helper e =
  try
    Some (eval e)
  with
  | EvaluationStuck -> None
    
    






















(** Part 4: Unification & Advanced Type Inference *)
let unify_test_case1 () =
  let x = new_tvar () in
  let y = new_tvar () in
  y := Some Int;
  (TVar x, TVar y)

let unify_test_case2 () =
  let x = new_tvar () in
  (TVar x, Arrow (TVar x, TVar x))

let unify_test_helper_tests : ((unit -> typ * typ) * bool) list = [
  ((fun () -> (Int, Int)), true);
  ((fun () -> (Int, Bool)), false);
  (unify_test_case1, true);
  (unify_test_case2, false)
]

let rec unify : typ -> typ -> unit =
  let rec occurs_check (x : typ option ref) (t : typ) : bool =
    let t = rec_follow_tvar t in
    match t with
    | Int -> false
    | Bool -> false
    | Pair (t1, t2) -> occurs_check x t1 || occurs_check x t2
    | Arrow (t1, t2) -> occurs_check x t1 || occurs_check x t2
    | TVar y -> if is_same_tvar x y then true else (match !y with None -> false | Some ty -> occurs_check x ty)
  in
  fun ta tb ->
    let ta = rec_follow_tvar ta in
    let tb = rec_follow_tvar tb in
    match ta, tb with
    | Int, Int -> ()
    | Bool, Bool -> ()
    | Pair (ta1, ta2), Pair (tb1, tb2) -> unify ta1 tb1; unify ta2 tb2
    | Arrow (ta1, ta2), Arrow (tb1, tb2) -> unify ta1 tb1; unify ta2 tb2
    | TVar xa, TVar xb when is_same_tvar xa xb -> ()
    | TVar xa, _ -> if occurs_check xa tb then raise OccursCheckFailure
        else xa := Some tb
    | _, TVar xb -> unify tb ta
    | _, _ -> raise UnificationFailure

(** DO NOT Change This Definition *)
let unify_test_helper f =
  let ta, tb = f () in
  try
    unify ta tb; true
  with
  | UnificationFailure -> false
  | OccursCheckFailure -> false

let adv_typ_infer_test_case1 =
  let x = new_tvar () in
  ((Context.empty, Fn ("y", None, Var "y")), Some (Arrow (TVar x, TVar x)))

let adv_typ_infer_test_helper_tests : ((Context.t * exp) * typ option) list = [
  adv_typ_infer_test_case1
]

let rec adv_typ_infer (ctx : Context.t) (e : exp) : typ =
  match e with
  | ConstI n -> Int
  | PrimBop (e1, bop, e2) -> let t1 = adv_typ_infer ctx e1 in
      let t2 = adv_typ_infer ctx e2 in
      let ((t_op1, t_op2), t_res) = bop_type bop in
      unify t1 t_op1;
      unify t2 t_op2;
      t_res
  | PrimUop (uop, e') -> 
      let t = adv_typ_infer ctx e' in
      let (t_op, t_res) = uop_type uop in
      unify t t_op;
      t_res

  | ConstB b -> Bool
  | If (e', e1, e2) -> 
      let t' = adv_typ_infer ctx e' in
      unify t' Bool;
      let t1 = adv_typ_infer ctx e1 in
      let t2 = adv_typ_infer ctx e2 in
      unify t1 t2;
      t1

  | Comma (e1, e2) -> let t1 = adv_typ_infer ctx e1 in
      let t2 = adv_typ_infer ctx e2 in
      Pair (t1, t2)
  | LetComma (x, y, e1, e2) -> let t1 = adv_typ_infer ctx e1 in
      let t1 = adv_typ_infer ctx e1 in
      (match rec_follow_tvar t1 with
       | Pair (tx, ty) ->
           let ctx_x = Context.extend ctx (x, tx) in
           let ctx_xy = Context.extend ctx_x (y, ty) in
           adv_typ_infer ctx_xy e2
       | TVar _ ->
           
           let tx = new_tvar () in
           let ty = new_tvar () in
           unify t1 (Pair (TVar tx, TVar ty));
           let ctx_x = Context.extend ctx (x, TVar tx) in
           let ctx_xy = Context.extend ctx_x (y, TVar ty) in
           adv_typ_infer ctx_xy e2
       | _ -> raise TypeInferenceError) 
  | Fn (x, Some t, e') -> 
      let ctx' = Context.extend ctx (x, t) in
      let body_type = adv_typ_infer ctx' e' in
      Arrow (t, body_type)
  | Fn (x, None, e') -> 
      let t_x = TVar (new_tvar ()) in
      let ctx' = Context.extend ctx (x, t_x) in
      let body_type = adv_typ_infer ctx' e' in
      Arrow (t_x, body_type)
  | Apply (e1, e2) -> 
      let t1 = adv_typ_infer ctx e1 in
      let t2 = adv_typ_infer ctx e2 in
      let result_type = new_tvar () in  
      begin
        match t1 with
        | Arrow (param_type, return_type) ->
            unify param_type t2;  
            unify (TVar result_type) return_type;  
            TVar result_type
        | TVar _ ->
            unify t1 (Arrow (t2, TVar result_type));
            TVar result_type
        | _ -> raise TypeInferenceError  
      end

  | Rec (f, Some t, e') -> 
      let ctx' = Context.extend ctx (f, t) in
      let inferred_body_type = adv_typ_infer ctx' e' in
      unify inferred_body_type t;
      t
  | Rec (f, None, e') -> 
      let t_f = TVar (new_tvar ()) in
      let ctx' = Context.extend ctx (f, t_f) in
      let inferred_body_type = adv_typ_infer ctx' e' in
      unify inferred_body_type t_f;
      t_f

  | Let (x, e1, e2) -> 
      let t1 = adv_typ_infer ctx e1 in
      let ctx' = Context.extend ctx (x, t1) in
      adv_typ_infer ctx' e2
  | Var x -> 
      (match Context.lookup ctx x with
       | Some t -> t
       | None -> raise TypeInferenceError)

(** DO NOT Change This Definition *)
let adv_typ_infer_test_helper ctx e =
  try
    Some (adv_typ_infer ctx e)
  with
  | UnificationFailure -> None
  | OccursCheckFailure -> None
  | TypeInferenceError -> None

(**
 ************************************************************
 You Don't Need to Modify Anything After This Line
 ************************************************************

 Following definitions are the helper entrypoints
 so that you can do some experiments in the top-level.
 Once you implement [exp_parser], [typ_infer], and [eval],
 you can test them with [infer_main] in the top-level.
 Likewise, once you implement [exp_parser], [adv_typ_infer], and [eval],
 you can test them with [adv_infer_main] in the top-level.
 *)
let infer_main exp_str =
  match parse_exp exp_str with
  | None -> raise ParserFailure
  | Some e ->
      print_string "input expression       : "; print_exp e; print_newline ();
      let t = typ_infer Context.empty e in
      print_string "type of the expression : "; print_typ t; print_newline ();
      print_string "evaluation result      : "; print_exp (eval e); print_newline ()

let adv_infer_main exp_str =
  match parse_exp exp_str with
  | None -> raise ParserFailure
  | Some e ->
      print_string "input expression       : "; print_exp e; print_newline ();
      let t = adv_typ_infer Context.empty e in
      print_string "type of the expression : "; print_typ t; print_newline ();
      print_string "evaluation result      : "; print_exp (eval e); print_newline ()
