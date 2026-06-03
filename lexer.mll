{
  open Parser
  let line = ref 1
}

let layout        = [ ' ' '\t' ]
let number        = ['0'-'9']
let start_id      = ['a'-'z''A'-'Z']

rule token = parse
  | '\n'                                                      { line := !line + 1 ; token lexbuf}
  | layout                                                    { token lexbuf }
  | number+ as n                                              { NUMBER (int_of_string n) }
  (* arith *)
  | "+"                                                       { PLUS }
  | "*"                                                       { TIMES }
  | "-"                                                       { MINUS }
  | "/"                                                       { DIV }
  (* bool *)
  | "vrai"                                                    { TRUE  }
  | "faux"                                                    { FALSE }
  | "=="                                                      { LEQ   }
  | "!="                                                      { LDIF  }
  | "&&"                                                      { LAND  }
  | "||"                                                      { LOR   }
  | "!"                                                       { LNEG  }
  | "<="                                                      { LE    }
  | ">="                                                      { GE    }
  | "<"                                                       { LT    }
  | ">"                                                       { GT    }
  (* bloc and loop *)
  | "Si"                                                      { IF    }
  | "Alors"                                                   { THEN  }
  | "Sinon"                                                   { ELSE  }
  | "Tant que"                                                { WHILE }
  | "Faire"                                                   { DO    }
  | "Repeter"                                                 { FOR   }
  | "Fois"                                                    { RANGE }
  | "Debut"                                                   { BEGIN }
  | "Fin"                                                     { END }
  | "Pour"                                                    { FROM }
  | "à"                                                       { TO }
  | "mod"                                                     { MOD }
  | ";"                                                       { EOI }
  | "Avancer"                                                 { MOVE}
  | "Tourner"                                                 { TURN }
  | "BaisserPinceau"                                          { DOWN }
  | "LeverPinceau"                                            { UP }
  | "CouleurPinceau"                                          { COLOR }
  | "LargeurPinceau"                                          { WIDTH }
  | "("                                                       { LPAR }
  | ")"                                                       { RPAR }
  | "noir"                                                    { BLACK }
  | "bleu"                                                    { BLUE }
  | "rouge"                                                   { RED }
  | "vert"                                                    { GREEN }
  | "jaune"                                                   { YELLOW }
  | "Var"                                                     { VAR }
  | "Fonction"                                                { FUN }
  | "Retourne"                                                { RETURN }
  | "randList"                                                { RANDL }
  | "randBound"                                               { RANDB }
  | ","                                                       { COMMA }
  | (number | ['A'-'F'])+ as c                                { HEX (c)}
  | (start_id (number | start_id)*) as id                     { ID id}
  | "="                                                       { EQ }
  | eof                                                       { EOF }
   (* Commentaire suivi d'un retour à la ligne *)
  | '#' ([^ '\n']* ) '\n'                                     { token lexbuf }
  (* Commentaire en fin de programme *)
  | '#' ([^ '\n']* )                                          { EOF }
  | _ as c                                                    { failwith ("Invalid syntax : " ^ String.make 1 c) }