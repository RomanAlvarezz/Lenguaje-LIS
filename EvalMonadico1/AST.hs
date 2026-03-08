module AST where

-- Esta version NO tiene control de errores en el evaluador

-- Identificadores de Variable
type Variable = String

-- Expresiones Aritmeticas
data IntExp = Const Int
            | Var Variable
            | UMinus IntExp
            | Plus IntExp IntExp
            | Minus IntExp IntExp
            | Times IntExp IntExp
            | Div IntExp IntExp
            -- | Tup [IntExp]
            -- | Swap IntExp
            -- | Fst IntExp
            -- | Snd IntExp
            -- | FuncCall String [IntExp]
 deriving (Show,Eq)

-- Expresiones Booleanas
data BoolExp = BTrue
             | BFalse
             | Eq IntExp IntExp
             | Lt IntExp IntExp
             | Gt IntExp IntExp
             | And BoolExp BoolExp
             | Or BoolExp BoolExp
             | Not BoolExp
 deriving (Show,Eq)

-- Comandos (sentencias)
-- Observar que solo se permiten variables de un tipo (entero)
data Comm = Skip
          | Let Variable IntExp
          | Seq Comm Comm
          | Cond BoolExp Comm Comm
          | While BoolExp Comm
          | Repeat Comm BoolExp
        --   | ForIn Variable IntExp IntExp Comm
        --   | FuncDef String [Variable] Comm IntExp
 deriving (Show,Eq)
