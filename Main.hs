main :: IO ()
main = putStrLn "Hello, World!"

data NumC = NumC { r :: Double } deriving (Show, Eq)
data IdC = IdC { i :: String } deriving (Show, Eq)
data StrC = StrC { s :: String } deriving (Show, Eq)
data IfC = IfC { c :: ExprC, t :: ExprC, f :: ExprC } deriving (Show, Eq)
data AppC = AppC { c :: ExprC, args :: [ExprC] } deriving (Show, Eq)
data LambdaC = LambdaC { p :: [IdC], b :: ExprC } deriving (Show, Eq)
data ExprC = NumC | IdC | StrC | IfC | AppC | LambdaC

data Env = Env { l :: [Binding] } deriving (Show, Eq)
data Binding = Binding { p :: IdC, v :: Value } deriving (Show, Eq)

data NumV = NumV { r :: Double } deriving (Show, Eq)
data BoolV = BoolV { b :: Bool } deriving (Show, Eq)
data StrV = StrV { s :: String } deriving (Show, Eq)
data CloV = StrV { p :: [String], b :: ExprC, cloenv :: Env } deriving (Show, Eq)
data PrimV = StrV { op :: "+" | "-" | "*" | "/" | "<=" | "substring" | "strlen" | "equal?" | "error" } deriving (Show, Eq)
data Value = NumV | BoolV | StrV | CloV | PrimV