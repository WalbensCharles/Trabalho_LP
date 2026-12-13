{
module Parser where
import Lexer
}

%name parser
%tokentype { Token }
%error { parseError }

%token
    num     { TokNum $$ }
    bool    { TokBool $$ }
    id      { TokId $$ }
    '+'     { TokSum }
    '*'     { TokMult }
    '=='    { TokEqual }
    if      { TokIf }
    then    { TokThen }
    else    { TokElse }
    '\\'    { TokLam }
    ':'     { TokColon }
    '->'    { TokArrow }
    let     { TokLet }
    '='     { TokAssign }
    in      { TokIn }
    ','     { TokComma }
    fst     { TokFst }
    snd     { TokSnd }
    Int     { TokTInt }
    Bool    { TokTBool }
    '('     { TokOpenPar }
    ')'     { TokClosePar }

%%

Exp : '\\' id ':' AtomType '->' Exp  { Lam $2 $4 $6 }
    | let id '=' Exp in Exp          { Let $2 $4 $6 }
    | if Exp then Exp else Exp       { If $2 $4 $6 }
    | EqExp                          { $1 }

EqExp : AddExp '==' AddExp           { Equal $1 $3 }
      | AddExp                       { $1 }

AddExp : AddExp '+' MultExp          { Sum $1 $3 }
       | MultExp                     { $1 }

MultExp : MultExp '*' AppExp         { Mult $1 $3 }
        | AppExp                     { $1 }

AppExp : AppExp Atom                 { App $1 $2 }
       | fst Atom                    { Fst $2 }
       | snd Atom                    { Snd $2 }
       | Atom                        { $1 }

Atom : num                           { Num $1 }
     | bool                          { Boolean $1 }
     | id                            { Var $1 }
     | '(' Exp ')'                   { $2 }
     | '(' Exp ',' Exp ')'           { Tuple $2 $4 }

Type : AtomType '->' Type            { TFun $1 $3 }
     | AtomType                      { $1 }

AtomType : Int                       { TInt }
         | Bool                      { TBool }
         | '(' Type ')'              { $2 }
         | '(' Type ',' Type ')'     { TTuple $2 $4 }

{
parseError :: [Token] -> a
parseError tokens = error ("Erro sintatico! Tokens restantes: " ++ show tokens)
}