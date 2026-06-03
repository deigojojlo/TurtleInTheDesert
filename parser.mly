%{
  open Ast
%}
%token EOF
%token PLUS MINUS TIMES DIV                         (* Partie 1 *)
%token MOVE TURN UP DOWN                            (* Partie 1 *)
%token RPAR LPAR                                    (* Partie 1 *)
%token EOI                                          (* Partie 1 *)
%token<int> NUMBER                                  (* Partie 1 *)


%token BLACK BLUE GREEN YELLOW RED COLOR WIDTH      (* Partie 2 *)
%token<string> HEX                                  (* Partie 2 *)

%token VAR EQ                                       (* Partie 3 *)
%token<string> ID                                   (* Partie 3 *)

%token FOR RANGE WHILE DO                           (* Partie 4 *)
%token IF THEN ELSE                                 (* Partie 4 *)
%token LAND LOR LNEG                                (* Partie 4 | && || !   *)
%token LEQ LDIF                                     (* Partie 4 | == !=     *)
%token LE LT GE GT                                  (* Partie 4 | <= < >= > *)
%token TRUE FALSE                                   (* Partie 4 *)
%token BEGIN END                                    (* Partie 4 *)

%token FROM TO MOD
%token RANDL RANDB
%token FUN COMMA
%token RETURN
(* Entrée *)
%start<Ast.expression> main

(* Priorité *)
%left MINUS PLUS LT LE GE GT LEQ LDIF MOD          (* priorité gauche classique et evite les r/r s/r*)
%left TIMES DIV
%right LOR
%right LAND
%nonassoc LNEG
%nonassoc THEN
%nonassoc ELSE
%%

main:
  | bi=bloc_instruction EOF { bi }

bloc_instruction:
  | i=instruction EOI bi=bloc_instruction { Bloc_instruction (i, bi) }
  |                                       { Nop }

instruction:
  | DOWN                                                    { Down }
  | UP                                                      { Up }
  | MOVE  e=expr                                            { Move e }
  | TURN  e=expr                                            { Turn e }
  | COLOR e=cexpr                                           { ColorExpr e }
  | RETURN e=expr                                           { Return e }
  | WIDTH e=expr                                            { Width e }
  | VAR id=HEX                                              { Da (id, None)}
  | VAR id=HEX EQ e=expr                                    { Da (id, Some e) }
  | VAR id=ID                                               { Da (id, None) }
  | VAR id=ID EQ e=expr                                     { Da (id, Some e) }
  | id=ID EQ e=expr                                         { Assign (id, e) }
  | IF e=expr THEN i1=instruction ELSE i2=instruction       { Ife (e, i1, i2) }
  | IF e=expr THEN i=instruction                            { If (e, i) }
  | WHILE e=expr DO i=instruction                           { While (e, i) }
  | FOR e=expr RANGE i=instruction                          { For (e, i) }
  | FROM id=ID EQ e1=expr TO e2=expr i=instruction          { Fori (id,e1,e2,i) }
  | BEGIN bi=bloc_instruction END                           { Block bi }
  | FUN id=ID LPAR ar=separated_list(COMMA,ID) RPAR i=instruction
                                                            { Fun (id, ar, i) }
  | id=ID LPAR ar=separated_list(COMMA, expr) RPAR
                                                            { Call (id, ar) }

(* traite mieux les couleurs que juste expr, ici tout nombre est traité en héxa*)
cexpr:
  | n=NUMBER                                                  { Color (Hex (string_of_int n)) }
  | id=ID                                                     { Id id }
  | TRUE                                                      { Bool true }
  | FALSE                                                     { Bool false }
  | BLACK                                                     { Color Black }
  | BLUE                                                      { Color Blue }
  | GREEN                                                     { Color Green }
  | RED                                                       { Color Red }
  | YELLOW                                                    { Color Yellow }
  | c=HEX                                                     { Color (Hex c) }
  | LPAR e=cexpr RPAR                                         { e }
  | MINUS e=cexpr                                             { UMinus e }
  | e1=cexpr PLUS  e2=cexpr                                   { Plus  (e1,e2) }
  | e1=cexpr MINUS e2=cexpr                                   { Minus (e1,e2) }
  | e1=cexpr TIMES e2=cexpr                                   { Times (e1,e2) }
  | e1=cexpr TIMES TIMES e2=cexpr                             { Pow   (e1,e2) }
  | e1=cexpr DIV   e2=cexpr                                   { Div   (e1,e2) }
  | e1=cexpr LEQ  e2=cexpr                                    { Leq  (e1,e2) }
  | e1=cexpr LDIF e2=cexpr                                    { Ldif (e1,e2) }
  | e1=cexpr LT   e2=cexpr                                    { Lt   (e1,e2) }
  | e1=cexpr LE   e2=cexpr                                    { Le   (e1,e2) }
  | e1=cexpr GT   e2=cexpr                                    { Gt   (e1,e2) }
  | e1=cexpr GE   e2=cexpr                                    { Ge   (e1,e2) }
  | e1=cexpr LAND e2=cexpr                                    { Land (e1,e2) }
  | e1=cexpr LOR  e2=cexpr                                    { Lor  (e1,e2) }
  | e1=cexpr MOD e2=cexpr                                     { Mod   (e1,e2) }
  | LNEG e=cexpr                                              { Lneg e }
  | RANDB LPAR e1=cexpr COMMA e2=cexpr RPAR                   { Randb(e1,e2) }
  | RANDL LPAR ar=separated_nonempty_list(COMMA,cexpr) RPAR   { Randl(ar) }
  
expr:
  | n=NUMBER                                                  { Number n }
  | id=ID LPAR ar=separated_list(COMMA, expr) RPAR
                                                              { Call (id, ar) }
  | id=ID                                                     { Id id }
  | TRUE                                                      { Bool true }
  | FALSE                                                     { Bool false }
  | BLACK                                                     { Color Black }
  | BLUE                                                      { Color Blue }
  | GREEN                                                     { Color Green }
  | RED                                                       { Color Red }
  | YELLOW                                                    { Color Yellow }
  | c=HEX                                                     { Color (Hex c) }
  | LPAR e=expr RPAR                                          { e }
  | MINUS e=expr                                              { UMinus e }
  | e1=expr PLUS  e2=expr                                     { Plus  (e1,e2) }
  | e1=expr MINUS e2=expr                                     { Minus (e1,e2) }
  | e1=expr TIMES e2=expr                                     { Times (e1,e2) }
  | e1=expr TIMES TIMES e2=expr                               { Pow   (e1,e2) }
  | e1=expr DIV   e2=expr                                     { Div   (e1,e2) }
  | e1=expr LEQ  e2=expr                                      { Leq  (e1,e2) }
  | e1=expr LDIF e2=expr                                      { Ldif (e1,e2) }
  | e1=expr LT   e2=expr                                      { Lt   (e1,e2) }
  | e1=expr LE   e2=expr                                      { Le   (e1,e2) }
  | e1=expr GT   e2=expr                                      { Gt   (e1,e2) }
  | e1=expr GE   e2=expr                                      { Ge   (e1,e2) }
  | e1=expr LAND e2=expr                                      { Land (e1,e2) }
  | e1=expr LOR  e2=expr                                      { Lor  (e1,e2) }
  | e1=expr MOD e2=expr                                       { Mod   (e1,e2) }
  | LNEG e=expr                                               { Lneg e }
  | RANDB LPAR e1=expr COMMA e2=expr RPAR                     { Randb(e1,e2) }
  | RANDL LPAR ar=separated_nonempty_list(COMMA,expr) RPAR    { Randl(ar) }
  