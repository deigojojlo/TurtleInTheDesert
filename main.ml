open Ast
open Graphics

exception Eval_error of string (* Exception to build the error message *)
exception Run_error of string (* Exception to stop the program *)

(* Type declaration *)
type value =
    | VInt   of int
    | VBool  of bool
    | VColor of Ast.color
    | VFun   of string list * expression

type memory = (string * value option) list

(* Return exception *)
exception Return_excep of memory * value

(* Variable declaration *)
let angle  = ref (Float.pi /. 2.0)
let width  = ref 1
let color  = ref black
let status = ref 0
let x      = ref 400.
let y      = ref 400.

(* Special variable: stack checkpoint (like rbp in assembly) *)
let mem_ref = ref None

(* Utility functions *)
let deg_to_rad n = n *. Float.pi /. 180.

let check_x_y () =
    if !x < 0. || !y < 0. || !x > 800. || !y > 800. then
    raise (Eval_error "Out of bounds")

let hex_to_int n =
    int_of_string ("0x" ^ n)

let print_stack mem = (Printf.printf "%s\n" (String.concat " ;" (List.map (fun (a,b) -> a ^ " : "^ match b with | None -> "None" | Some v -> begin match v with | VInt a -> string_of_int a | VBool a -> string_of_bool a | VColor a -> color_as_string a | _ -> "" end) mem)))

(* Power by binary exponentiation (from EA4 course) *)
let rec pow a b = match b with
    | 0 -> 1
    | 1 -> a
    | n -> let b = pow a (n / 2) in
    b * b * (if n mod 2 = 0 then 1 else a)

(* Monad-like functions *)
let as_int = function
    | VInt i -> i
    | _ -> raise (Eval_error "expected int")

let as_bool = function
    | VBool b -> b
    | _ -> raise (Eval_error "expected bool")

(* Ensure that if an ID evaluates to an integer, it is treated as a hex value for correct evaluation *)
let as_color = function
    | VColor c  -> c
    | VInt c    -> Hex (Printf.sprintf "%X" c)
    | _ -> raise (Eval_error "expected color")

(* Turtle instructions *)
let tourner n =
    angle := !angle +. deg_to_rad (float_of_int n)

let avancer n =
    let dx = (float_of_int n *. cos !angle) in
    let dy = (float_of_int n *. sin !angle) in
    if !status = 0 then rmoveto (int_of_float dx) (int_of_float dy) else rlineto (int_of_float dx) (int_of_float dy);
    x := !x +. dx;
    y := !y +. dy;
    check_x_y ()

let lever () = status := 0
let baisser () = status := 1

let set_largeur n =
    if n < 0 then raise (Eval_error "negative width")
    else (width := n; set_line_width n)

let set_couleur = function
    | Black  -> set_color black
    | Red    -> set_color red
    | Yellow -> set_color yellow
    | Green  -> set_color green
    | Blue   -> set_color blue
    | Hex c  -> set_color (hex_to_int c)

(* Memory actions *)
let rec extract mem x =
    match List.assoc_opt x mem with
    | None -> raise (Eval_error ("undeclared variable " ^ x))
    | Some None -> raise (Eval_error ("uninitialized variable " ^ x))
    | Some (Some v) -> mem, v

and declare mem x y =
    let mem, val_y =
        match y with
        | Some (Call (name, args)) ->
            let mem, r = eval_function mem name args in
            begin
                match r with
                | None -> raise (Eval_error "return None")
                | Some v -> mem, Some v
            end
        | Some y' -> let mem, v = eval_expr mem y' in mem, Some v
        | None -> mem, None
    in
    match List.assoc_opt x mem with
    | None -> (x, val_y) :: mem
    | _ -> raise (Eval_error ("This variable is already declared: " ^ x))

and assign mem x y =
    match List.assoc_opt x mem with
    | None -> raise (Eval_error ("Assign to a non-declared value: " ^ x))
    | _ ->
        let mem, val_y =
            match y with
            | Call (name, args) ->
                let mem, r = eval_function mem name args in
                begin
                    match r with
                    | None -> raise (Eval_error "return None")
                    | Some v -> mem, Some v
                end
            | _ -> let mem, v = eval_expr mem y in mem, Some v
        in
        List.map (fun (a, b) -> if a = x then (x, val_y) else (a, b)) mem

(* Loop evaluation *)
and restore top = function
    | []              -> []
    | (x,_) :: t as m -> if x = top then m else restore top t

and for_loop mem exp instruction =
    let mem, i_val = eval_expr mem exp in
    let i = as_int i_val in
    if i = 0
        then mem
    else
        let mem_local_check = mem in
        let mem = eval mem instruction in
        let mem = for_loop mem (Number (i-1)) instruction in
        match mem_local_check with
        | (top,_) :: _  -> restore top mem
        | []            -> []

and while_loop mem condition instruction =
    let mem_ref = ref mem in
    while
        let mem, cond_val = eval_expr !mem_ref condition in
        (mem_ref := mem ;as_bool cond_val)
    do
        mem_ref := eval !mem_ref instruction
    done;
    match mem with
    | (top,_) :: _ -> restore top !mem_ref
    | []           -> []

and fori_loop mem id e1 e2 i =
    let mem,eval_1 = eval_expr mem e1 in
    let mem,eval_2 = eval_expr mem e2 in
    let mem' = ref ((id,Some eval_1)::mem) in
    for n=(as_int eval_1) to (as_int eval_2) do
        mem' := assign !mem' id (Number n);
        mem' := eval !mem' i
    done ;
    match restore id !mem' with
    | _ :: t -> t
    | []     -> raise (Eval_error "corrupted stack")

(* Do not touch the overflow between 'over' and 'under', but for the common part, keep the 'under' one *)
and keep_args_update_global over under =
    match (over,under) with
    | [],[]             -> []
    | (a,b) :: t, (a',_) :: _   ->
        if a = a' then under
        else (a,b) :: keep_args_update_global t under
    | _                 -> raise (Eval_error "an error has occurred")

and eval_function mem name args =
    (* Check if we are in main *)
    let check_mem, is_main =
        match !mem_ref with
            | None   -> mem_ref := Some mem ; (mem, true) (* Save the stack checkpoint *)
            | Some m -> (m, false)
    in
    let expected_args, instruction =
        match List.assoc_opt name mem with
        | None            -> raise (Eval_error "call to undeclared function")
        | Some None       -> raise (Eval_error "call to an undeclared variable")
        | Some (Some (VFun (a, i))) -> a, i
        | _               -> raise (Eval_error "call to non-callable object")
    in
    let mem, args_assoc = eval_args mem expected_args args in
    (* Update global memory with actual values *)
    let global_mem = match check_mem with
        | (top,_) :: _ -> restore top mem
        | []           -> []
    in
    (* call_mem: the stack with the arguments at the top *)
    let call_mem = List.append args_assoc global_mem in
    try
        (* mem: the call memory updated after function evaluation *)
        let call_mem = eval call_mem instruction in
        (* The global part after execution *)
        let g_mem = match check_mem with
            | (top,_):: _   -> restore top call_mem
            | []            -> []
        in
        (* If we are in the first layer, declare that we are in main *)
        let _ = if is_main then (mem_ref := None) in
        (* Restore potential arguments *)
        (keep_args_update_global mem g_mem, None)
    with
        | Return_excep (call_mem, v) ->
            let g_mem = match check_mem with
                | (top,_):: _   -> restore top call_mem
                | []            -> []
            in
            let _ = if is_main then (mem_ref := None) in
            (keep_args_update_global mem g_mem, Some v)

and register_function mem name args instruction =
    match List.assoc_opt name mem with
    | None    -> (name,Some(VFun(args,instruction))) :: mem
    | Some _  -> List.map (fun (a,b) -> if a = name then (a,Some (VFun (args,instruction))) else (a,b)) mem

and eval_args mem names values =
    match names,values with
    | [],[]       -> mem, []
    | _,[]        -> raise (Eval_error "too few args")
    | [],_        -> raise (Eval_error "too many args")
    | h::t,h'::t' ->
        let mem, v = eval_expr mem h' in
        let mem, args = eval_args mem t t' in
        mem, (h, Some v) :: args

(* Modified to return (memory * value) *)
and eval_expr mem exp : memory * value =
    try
        (* Recover the last update *)
        match exp with
        (* Primitives *)
        | Number n -> mem, VInt n
        | Bool b   -> mem, VBool b
        | Id x     ->
            let mem, v = extract mem x in
            mem, v
        | Color c  -> mem, VColor c
        (* Operations *)
        | UMinus e ->
            let mem, v = eval_expr mem e in
            mem, VInt (-as_int v)
        | Plus (a,b) ->
            let mem, a_val = eval_expr mem a in
            let mem, b_val = eval_expr mem b in
            mem, VInt (as_int a_val + as_int b_val)
        | Minus (a,b) ->
            let mem, a_val = eval_expr mem a in
            let mem, b_val = eval_expr mem b in
            mem, VInt (as_int a_val - as_int b_val)
        | Times (a,b) ->
            let mem, a_val = eval_expr mem a in
            let mem, b_val = eval_expr mem b in
            mem, VInt (as_int a_val * as_int b_val)
        | Div (a,b) ->
            let mem, a_val = eval_expr mem a in
            let mem, b_val = eval_expr mem b in
            if as_int b_val = 0 then raise (Eval_error "division by zero");
            mem, VInt (as_int a_val / as_int b_val)
        | Land (a,b) ->
            let mem, a_val = eval_expr mem a in
            let mem, b_val = eval_expr mem b in
            mem, VBool (as_bool a_val && as_bool b_val)
        | Lor (a,b) ->
            let mem, a_val = eval_expr mem a in
            let mem, b_val = eval_expr mem b in
            mem, VBool (as_bool a_val || as_bool b_val)
        | Lneg a ->
            let mem, a_val = eval_expr mem a in
            mem, VBool (not (as_bool a_val))
        | Le (a,b) ->
            let mem, a_val = eval_expr mem a in
            let mem, b_val = eval_expr mem b in
            mem, VBool (as_int a_val <= as_int b_val)
        | Lt (a,b) ->
            let mem, a_val = eval_expr mem a in
            let mem, b_val = eval_expr mem b in
            mem, VBool (as_int a_val < as_int b_val)
        | Ge (a,b) ->
            let mem, a_val = eval_expr mem a in
            let mem, b_val = eval_expr mem b in
            mem, VBool (as_int a_val >= as_int b_val)
        | Gt (a,b) ->
            let mem, a_val = eval_expr mem a in
            let mem, b_val = eval_expr mem b in
            mem, VBool (as_int a_val > as_int b_val)
        | Leq (a,b) ->
            let mem, a_val = eval_expr mem a in
            let mem, b_val = eval_expr mem b in
            mem, VBool (a_val = b_val)
        | Ldif (a,b) ->
            let mem, a_val = eval_expr mem a in
            let mem, b_val = eval_expr mem b in
            mem, VBool (a_val <> b_val)
        | Mod (a,b) ->
            let mem, a_val = eval_expr mem a in
            let mem, b_val = eval_expr mem b in
            mem, VInt (as_int a_val mod as_int b_val)
        | Pow (a,b) ->
            let mem, a_val = eval_expr mem a in
            let mem, b_val = eval_expr mem b in
            mem, VInt (pow (as_int a_val) (as_int b_val))
        | Randb (a,b) ->
            let mem, a_val = eval_expr mem a in
            let mem, b_val = eval_expr mem b in
            mem, VInt (Random.int_in_range ~min:(as_int a_val) ~max:(as_int b_val))
        | Randl l ->
            let len = List.length l in
            let mem, selected_val = eval_expr mem (List.nth l (Random.int_in_range ~min:0 ~max:(len-1))) in
            mem, selected_val
        | Call (name,args)  ->
            begin
            let mem, r = eval_function mem name args in
            begin
            match r with
                | None  -> raise (Eval_error "the function returned None")
                | Some v -> mem, v
            end
            end
        | _ ->
            raise (Eval_error "invalid expression")
    with Eval_error text -> raise (Run_error ("Error at line " ^ string_of_int !Lexer.line^ ":\n" ^ as_string exp ^ "\n" ^ text))

and eval mem exp =
    try
        match exp with
        | Nop                   -> mem
        | Down                  -> baisser (); mem
        | Up                    -> lever (); mem
        | Move e                ->
            let mem, v = eval_expr mem e in avancer (as_int v); mem
        | Turn e                ->
            let mem, v = eval_expr mem e in tourner (as_int v); mem
        | Width e               ->
            let mem, v = eval_expr mem e in set_largeur (as_int v); mem
        | ColorExpr c           ->
            let mem, v = eval_expr mem c in set_couleur (as_color v); mem
        | Bloc_instruction (a,b) ->
            let mem = eval mem a in eval mem b
        | Da (x,y)              -> declare mem x y
        | Assign (x,y)          -> assign mem x y
        | If (c,i)              ->
            let mem, cond_val = eval_expr mem c in
            if as_bool cond_val then eval mem i else mem
        | Ife (c,i1,i2)         ->
            let mem, cond_val = eval_expr mem c in
            if as_bool cond_val then eval mem i1 else eval mem i2
        | While (c,i)           -> while_loop mem c i
        | For (e,i)             -> for_loop mem e i
        | Fori (id,e1,e2,i)     -> fori_loop mem id e1 e2 i
        (* Use a loop for local declaration: a block is a loop that runs once *)
        | Block b               -> for_loop mem (Number 1) b
        | Fun (name,args,instructions)    -> register_function mem name args instructions
        | Call (name,args)                ->
            let mem, _ = eval_function mem name args in mem
        | Return e                        -> raise
            (Return_excep (mem, (eval_expr mem e |> snd)))
        | s                               -> raise
            (Eval_error ("invalid instruction at line " ^ string_of_int !Lexer.line^":\n" ^ as_string s))
    with Eval_error text -> raise (Run_error ("Error at line " ^ string_of_int !Lexer.line^ ":\n" ^ as_string exp ^ "\n" ^ text))

let lexbuf = Lexing.from_channel stdin
let ast =
    try
        Parser.main Lexer.token lexbuf
    with
        | _ -> (
    let pos = lexbuf.lex_curr_p in
    let line_num = pos.pos_lnum in
    let line_start = pos.pos_bol in
    let line_end =
    try
        let buffer = lexbuf.lex_buffer in
        let len = Bytes.length buffer in
        let rec find_newline i =
        if i >= len then len
        else if Bytes.get buffer i = '\n' then i
        else find_newline (i + 1)
        in
        find_newline line_start
    with _ -> Bytes.length lexbuf.lex_buffer
    in
    let line_length = line_end - line_start in
    let line_content = Bytes.sub_string lexbuf.lex_buffer line_start line_length in

    Printf.eprintf "Parsing error at line %d, column %d:\n" line_num (pos.pos_cnum - line_start + 1);
    Printf.eprintf "%s\n" line_content;
    Printf.eprintf "%*s^\n" (pos.pos_cnum - line_start) "" ;exit(1))

let () =
    Random.self_init ();
    open_graph " 800x800";
    moveto 400 400;
    set_color !color;
    set_line_width !width;
    Printf.printf "%s%!" (as_string ast); (* Flush output to avoid errors appearing first *)
    (try
        ignore (eval [] ast);
    with
        | Run_error text -> Printf.eprintf "%s\n" text; exit(1));
    ignore (read_key ());
    close_graph ()