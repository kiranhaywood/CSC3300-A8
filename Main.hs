import Test.HUnit

data ExprC = NumC { numc :: Double } 
            | IdC { idc :: String }
            | StrC { strc :: String }
            | IfC { ifc :: ExprC, truec :: ExprC, falsec :: ExprC }
            | AppC { appc :: ExprC, argsc :: [ExprC] }
            | LambdaC { paramc :: [String], bodyc :: ExprC }
            deriving (Show, Eq)

data PrimOp = OpAdd | OpSub | OpMult | OpDiv | OpLe | OpSubStr | OpStrLen | OpEq | OpErr deriving (Show, Eq)
data Value = NumV { numv :: Double } 
            | BoolV { boolv :: Bool } 
            | StrV { strv :: String } 
            | CloV { clov :: [String], bodyv :: ExprC, clo_env :: Env } 
            | PrimV { op :: PrimOp } 
            deriving (Show, Eq)

data Env = Env { le :: [Binding] } deriving (Show, Eq)
data Binding = Binding { paramb :: String, valueb :: Value } deriving (Show, Eq)

-- top level environment
top_env :: Env
top_env = Env { le = [Binding "+" (PrimV OpAdd), Binding "-" (PrimV OpSub), 
                    Binding "*" (PrimV OpMult), Binding "/" (PrimV OpDiv), 
                    Binding "<=" (PrimV OpLe), Binding "equal?" (PrimV OpEq), 
                    Binding "true" (BoolV True), Binding "false" (BoolV False), 
                    Binding "substring" (PrimV OpSubStr), Binding "strlen" (PrimV OpStrLen), 
                    Binding "error" (PrimV OpErr)]}

-- converts the AST to a Value
-- need an arrow between every parameter in the definition, the last element is still the return
-- note a lot less parens needed, but indentation matters now
interp :: ExprC -> Env -> Value
interp exp env = case exp of
    NumC n -> NumV n
    StrC s -> StrV s
    IdC s -> (find_param_env s env)
    IfC c t f -> case (interp c env) of
        BoolV True -> (interp t env)
        BoolV False -> (interp f env)
        _ -> error "interp IfC non boolean result"
    LambdaC p b -> CloV p b env
    AppC f a -> 
        -- it's like local in DRMG
        let funval = (interp f env)
            argv = map (\(arg) -> (interp arg env)) a
        in case funval of
            CloV p b clo_env | (length p) == (length argv) -> let new_env = (extend_env clo_env p argv)
                                                            in (interp b new_env)
                            | otherwise -> error "interp AppC inequal parameters/arguments" 
            PrimV v -> (prim_eval v argv)
            _ -> error "interp got wrong funval"

-- helper function for primitives,
-- cons combine the operator and arguments because I think that makes it easier to check types
prim_eval :: PrimOp -> [Value] -> Value
prim_eval v l = case (v, l) of
    (OpAdd, [NumV ls, NumV rs]) -> NumV (ls + rs)
    (OpSub, [NumV ls, NumV rs]) -> NumV (ls - rs)
    (OpMult, [NumV ls, NumV rs]) -> NumV (ls * rs)
    (OpDiv, [NumV ls, NumV rs]) -> NumV (ls / rs)
    (OpLe, [NumV ls, NumV rs]) -> BoolV (ls <= rs)
    (OpEq, [ls, rs]) -> BoolV (ls == rs)
    (OpStrLen, [StrV s]) -> NumV (fromIntegral (length s))
    (OpSubStr, [StrV s, NumV start, NumV stop]) 
        | and [fromInteger (round start) == start,
            fromInteger (round stop) == stop,
            start <= stop, (round stop) <= (length s)] -> StrV (drop (round start) (take (round stop) s))
        | otherwise -> error "prim_eval bad substring arguments"
    (OpErr, [e]) -> error (serialize e)
    _ -> error "prim_eval got wrong arguments"

-- helper function for finding parameters in the environment
-- (x:xs) is equivalent to (cons l r), also a good example of guard statements
find_param_env :: String -> Env -> Value
find_param_env s env = case env of
    Env e -> case e of
        (x:xs) -> case x of 
            Binding p v | p==s -> v
                        | otherwise -> (find_param_env s (Env xs))
        [] -> error "find_param_env parameter not found"

-- helper function for extending the environment in the case of a closure
-- zipWith is used because there is some annoying stuff with multiple parameters in a lambda and lists
extend_env :: Env -> [String] -> [Value] -> Env
extend_env env p r = case env of
    Env e -> (Env (zipWith Binding p r ++ e))

-- helper function to show the output and for test cases
serialize :: Value -> String
serialize v = case v of 
    NumV n -> show n
    StrV s -> show s
    BoolV b -> show b
    CloV c b e -> "#<procedure>"
    PrimV o -> "#<primop>"

-- not really the same functionality, does not parse anything
top_interp :: ExprC -> String
top_interp e = (serialize (interp e top_env))





tests :: Test
tests = TestList [ 
    TestCase (assertEqual "Interp NumC" (NumV 4) (interp (NumC 4) top_env)), 
    TestCase (assertEqual "Interp IdC" (BoolV True) (interp (IdC "true") top_env)), 
    TestCase (assertEqual "Interp StrC" (StrV "hello") (interp (StrC "hello") top_env)),
    TestCase (assertEqual "Interp IfC True" (NumV 1) (interp (IfC (IdC "true") (NumC 1) (NumC 2)) top_env)),
    TestCase (assertEqual "Interp IfC False" (StrV "2") (interp (IfC (IdC "false") (StrC "1") (StrC "2")) top_env)),
    TestCase (assertEqual "Interp AppC +" (NumV 13) (interp (AppC (IdC "+") [(NumC 4), (NumC 9)]) top_env)),
    TestCase (assertEqual "Interp AppC substring" (StrV "llo") (interp (AppC (IdC "substring") [(StrC "Hello World"), (NumC 2), (NumC 5)]) top_env)),
    TestCase (assertEqual "Interp LambdaC >=" (CloV ["x", "y"] (AppC (IdC "<=") [(IdC "y"), (IdC "x")]) top_env) (interp (LambdaC ["x", "y"] (AppC (IdC "<=") [(IdC "y"), (IdC "x")])) top_env)),
    TestCase (assertEqual "Interp Apply LambdaC >=" (BoolV True) (interp (AppC (LambdaC ["x", "y"] (AppC (IdC "<=") [(IdC "y"), (IdC "x")])) [(NumC 3), (NumC (-2))]) top_env))
    
    ]








main :: IO Counts
main = runTestTT tests

