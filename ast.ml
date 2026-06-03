type color =
  | Black
  | Red
  | Yellow
  | Green
  | Blue
  | Hex of string

and expression =
  | Nop
  | Down
  | Up
  | Number      of int
  | Bool        of bool
  | Id          of string
  | Color       of color
  | Plus        of expression * expression
  | Minus       of expression * expression
  | Times       of expression * expression
  | Div         of expression * expression
  | UMinus      of expression
  | Land        of expression * expression
  | Lor         of expression * expression
  | Lneg        of expression
  | Leq         of expression * expression
  | Ldif        of expression * expression
  | Le          of expression * expression
  | Lt          of expression * expression
  | Ge          of expression * expression
  | Gt          of expression * expression
  | Width       of expression
  | Turn        of expression
  | Move        of expression
  | Da          of string * expression option
  | Assign      of string * expression
  | Bloc_instruction of expression * expression
  | Block       of expression
  | If          of expression * expression
  | Ife         of expression * expression * expression
  | While       of expression * expression
  | For         of expression * expression
  | Fun         of string * string list * expression
  | Call        of string * expression list
  | ColorExpr   of expression
  | Fori        of string * expression * expression * expression
  | Mod         of expression * expression
  | Pow         of expression * expression
  | Randb       of expression * expression
  | Randl       of expression list
  | Return      of expression

let color_as_string = function
  | Black  -> "black"
  | Red    -> "red"
  | Yellow -> "yellow"
  | Green  -> "green"
  | Blue   -> "blue"
  | Hex c  -> "#" ^ c

let depth = ref 0
let rec as_string = function
  | Nop             -> ""
  (* Instructions simples *)
  | Down            -> "BaisserPinceau"
  | Up              -> "LeverPinceau"
  (* Valeurs *)
  | Number n        -> string_of_int n
  | Bool b          -> string_of_bool b
  | Id x            -> x
  | Color c         -> "Couleur " ^ color_as_string c
  (* Opérations arithmétiques *)
  | UMinus e        -> "(-" ^ as_string e ^ ")"
  | Plus (a,b)      -> "(" ^ as_string a ^ " + " ^ as_string b ^ ")"
  | Minus (a,b)     -> "(" ^ as_string a ^ " - " ^ as_string b ^ ")"
  | Times (a,b)     -> "(" ^ as_string a ^ " * " ^ as_string b ^ ")"
  | Div (a,b)       -> "(" ^ as_string a ^ " / " ^ as_string b ^ ")"
  (* Logique *)
  | Land (a,b)      -> "(" ^ as_string a ^ " && " ^ as_string b ^ ")"
  | Lor (a,b)       -> "(" ^ as_string a ^ " || " ^ as_string b ^ ")"
  | Lneg a          -> "(!" ^ as_string a ^ ")"
  (* Comparaisons *)
  | Leq (a,b)       -> "(" ^ as_string a ^ " == " ^ as_string b ^ ")"
  | Ldif (a,b)      -> "(" ^ as_string a ^ " != " ^ as_string b ^ ")"
  | Le (a,b)        -> "(" ^ as_string a ^ " <= " ^ as_string b ^ ")"
  | Lt (a,b)        -> "(" ^ as_string a ^ " < "  ^ as_string b ^ ")"
  | Ge (a,b)        -> "(" ^ as_string a ^ " >= " ^ as_string b ^ ")"
  | Gt (a,b)        -> "(" ^ as_string a ^ " > "  ^ as_string b ^ ")"
  (* Commandes *)
  | Width e         -> "Largeur " ^ as_string e
  | Turn e          -> "Tourner " ^ as_string e
  | Move e          -> "Avancer " ^ as_string e
  (* Variables *)
  | Da (x,None)     -> "Var " ^ x
  | Da (x,Some e)   -> "Var " ^ x ^ " = " ^ as_string e
  | Assign (x,e)    -> x ^ " = " ^ as_string e
  (* Contrôle *)
  | If (c,i)        -> "Si (" ^ as_string c ^ ") Alors (" ^ as_string i ^ ")"
  | Ife (c,i1,i2)   -> "Si (" ^ as_string c ^ ") Alors (" ^ as_string i1 ^") Sinon (" ^ as_string i2 ^ ")"
  | While (c,i)     -> "Tant que " ^ as_string c ^ " Faire\n" ^ as_string i
  | For (e,i)       -> "Repeter " ^ as_string e ^ " Fois\n" ^ as_string i
  | Block b         -> let deb = level_as_string Nop in let _ = depth := !depth + 1 in let r = "{\n" ^ as_string b in (depth := !depth - 1; deb ^ r ^ level_as_string Nop ^ "}")
  (* Bloc *)
  | Bloc_instruction (i,bi) -> level_as_string i ^ ";\n" ^ as_string bi
  (* Fonctions *)
  | Fun (name,args,body) ->
      "fun " ^ name ^ "(" ^ String.concat ", " args ^ ")"
      ^ as_string body
  | Call (name,args) ->
      name ^ "(" ^ String.concat ", " (List.map as_string args) ^ ")"
  | ColorExpr c     -> "CouleurPinceau " ^ as_string c
  | Fori (id,e1,e2,i) -> "Pour " ^ id ^ " = " ^ as_string e1 ^ " à " ^ as_string e2 ^ " Faire " ^ as_string i ^ " Fin "
  | Mod (a,b)       -> "(" ^ as_string a ^ " % "  ^ as_string b ^ ")"
  | Pow (a,b)       -> "(" ^ as_string a ^ " ** "  ^ as_string b ^ ")"
  | Randb (a,b)     -> "Rand(" ^ as_string a ^ ", " ^ as_string b ^ ")"
  | Randl l         -> "Rand(" ^ String.concat ", " (List.map as_string l) ^")"
  | Return e        -> "Retourne " ^ as_string e

and level_as_string exp =
  let buf = ref ""in
  for _ = 0 to !depth -1 do
    buf := !buf ^ "\t"
  done;
  !buf ^ as_string exp