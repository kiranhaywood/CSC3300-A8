main :: IO ()
main = putStrLn "Hello, World!"

-- data NumC = NumC { r :: Double } deriving (Show, Eq)
-- data IdC = IdC { i :: String } deriving (Show, Eq)
-- data StrC = StrC { s :: String } deriving (Show, Eq)
-- data IfC = IfC { c :: ExprC, t :: ExprC, f :: ExprC } deriving (Show, Eq)
-- data AppC = AppC { c :: ExprC, args :: [ExprC] } deriving (Show, Eq)
-- data LambdaC = LambdaC { pl :: [IdC], b :: ExprC } deriving (Show, Eq)
data ExprC = NumC { numc :: Double } 
            | IdC { idc :: String }
            | StrC { strc :: String }
            | IfC { ifc :: ExprC, truec :: ExprC, falsec :: ExprC }
            | AppC { appc :: ExprC, argsc :: [ExprC] }
            | LambdaC { paramc :: [String], bodyc :: ExprC }
            deriving (Show, Eq)

-- data NumV = NumV { r :: Double } deriving (Show, Eq)
-- data BoolV = BoolV { b :: Bool } deriving (Show, Eq)
-- data StrV = StrV { s :: String } deriving (Show, Eq)
-- data CloV = CloV { pc :: [String], b :: ExprC, clo_env :: Env } deriving (Show, Eq)
data PrimOp = OpAdd | OpSub | OpMult | OpDiv | OpLe | OpSubStr | OpStrLen | OpEq | OpErr deriving (Show, Eq)
data Value = NumV { numv :: Double } 
            | BoolV { boolv :: Bool } 
            | StrV { strv :: String } 
            | CloV { clov :: [String], bodyv :: ExprC, clo_env :: Env } 
            | PrimV { op :: PrimOp } 
            deriving (Show, Eq)

data Env = Env { le :: [Binding] } deriving (Show, Eq)
data Binding = Binding { paramb :: String, valueb :: Value } deriving (Show, Eq)

top_env :: Env
top_env = Env { le = [Binding "+" (PrimV OpAdd), Binding "-" (PrimV OpSub), 
                    Binding "*" (PrimV OpMult), Binding "/" (PrimV OpDiv), 
                    Binding "<=" (PrimV OpLe), Binding "equal?" (PrimV OpEq), 
                    Binding "true" (BoolV True), Binding "false" (BoolV False), 
                    Binding "substring" (PrimV OpSubStr), Binding "strlen" (PrimV OpStrLen), 
                    Binding "error" (PrimV OpErr)]}

