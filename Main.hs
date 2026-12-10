-- for coverage, run 
-- rm -f program.tix
-- ghc -fhpc Main.hs -o program
-- ./program
-- hpc markup program.tix

-- for the top level declarations
-- hpc report program.tix --decl-list
import Test.HUnit
import Control.Exception
import Data.List (isInfixOf)

-- Expressions
data ExprC = NumC Double 
            | IdC String
            | StrC String
            | IfC ExprC ExprC ExprC
            | AppC ExprC [ExprC]
            | LamC [String] ExprC
            deriving (Show, Eq)

-- Values
data PrimOp = OpAdd | OpSub | OpMult | OpDiv | OpLe | OpSubStr | OpStrLen | OpEq | OpErr deriving (Show, Eq)
data Value = NumV Double
            | BoolV Bool
            | StrV String
            | CloV [String] ExprC Env
            | PrimV PrimOp
            deriving (Show, Eq)

-- Environment
data Env = Env [Binding] deriving (Show, Eq)
data Binding = Binding String Value deriving (Show, Eq)

top_env :: Env
top_env = Env [
    Binding "+" (PrimV OpAdd), 
    Binding "-" (PrimV OpSub), 
    Binding "*" (PrimV OpMult), 
    Binding "/" (PrimV OpDiv), 
    Binding "<=" (PrimV OpLe), 
    Binding "equal?" (PrimV OpEq), 
    Binding "true" (BoolV True), 
    Binding "false" (BoolV False), 
    Binding "substring" (PrimV OpSubStr), 
    Binding "strlen" (PrimV OpStrLen), 
    Binding "error" (PrimV OpErr)]


-- converts the AST to a Value
-- need an arrow between every parameter in the definition, the last element is still the return
-- note a lot less parens needed, but indentation matters now
interp :: ExprC -> Env -> Value
interp e env = case e of
    NumC n -> NumV n
    IdC name -> (find_param_env name env)
    StrC s -> StrV s
    IfC test t f -> case (interp test env) of
        BoolV True -> (interp t env)
        BoolV False -> (interp f env)
        _ -> error ("interp: IfC test does not evaluate to boolean: " ++ show e)
    LamC params body -> CloV params body env
    AppC fun args -> 
        let funval = (interp fun env)
            argvals = map (\(arg) -> (interp arg env)) args
        in case funval of
            CloV params body clo_env | (length params) == (length argvals) -> (interp body (extend_env clo_env params argvals))
                            | otherwise -> error ("interp: AppC parameter and argument lengths don't match" ++ show e)
            PrimV op -> (prim_eval op argvals)
            _ -> error ("interp: AppC function does not evaluate to CloV or PrimV" ++ show e)


-- Returns the value returned from applying an operation to its args
prim_eval :: PrimOp -> [Value] -> Value
prim_eval op args = case (op, args) of
    (OpAdd, [NumV a, NumV b]) -> NumV (a + b)
    (OpSub, [NumV a, NumV b]) -> NumV (a - b)
    (OpMult, [NumV a, NumV b]) -> NumV (a * b)
    (OpDiv, [NumV a, NumV b]) -> NumV (a / b)
    (OpLe, [NumV a, NumV b]) -> BoolV (a <= b)
    (OpEq, [NumV a, NumV b]) -> BoolV (a == b)
    (OpEq, [BoolV a, BoolV b]) -> BoolV (a == b)
    (OpEq, [StrV a, StrV b]) -> BoolV (a == b)
    (OpEq, [a, b]) -> BoolV False
    (OpStrLen, [StrV s]) -> NumV (fromIntegral (length s))
    (OpSubStr, [StrV s, NumV start, NumV stop]) 
        | fromInteger (round start) == start 
        && fromInteger (round stop) == stop
        && start >= 0
        && start <= stop
        && stop <= (fromIntegral (length s))
            -> StrV (drop (round start) (take (round stop) s))
        | otherwise -> error ("prim_eval: invalid substring arguments: " ++ s ++ " from " ++ show (round start) ++ " to " ++ show (round stop))
    (OpErr, [e]) -> error (serialize e)
    _ -> error ("prim_eval: invalid operation: " ++ show op ++ " " ++ show args)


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


-- Checks whether expected is contained inside the error returned from evaluating expression
assertError :: String -> a -> Assertion
assertError expected expression = do
    result <- try (evaluate expression >> return ())
              :: IO (Either ErrorCall ())
    case result of
        Left err ->
            assertBool ("Unexpected error: " ++ show err)
                (expected `isInfixOf` show err)
        Right _ ->
            assertFailure "Expected an error, but none occurred"

-- Test Cases
tests :: Test
tests = TestList [ 
    TestCase (assertEqual "interp NumC" (NumV 4) (interp (NumC 4) top_env)), 
    TestCase (assertEqual "interp IdC" (BoolV True) (interp (IdC "true") top_env)), 
    TestCase (assertEqual "interp StrC" (StrV "hello") (interp (StrC "hello") top_env)),
    TestCase (assertEqual "interp IfC True" (NumV 1) (interp (IfC (IdC "true") (NumC 1) (NumC 2)) top_env)),
    TestCase (assertEqual "interp IfC False" (StrV "2") (interp (IfC (IdC "false") (StrC "1") (StrC "2")) top_env)),
    TestCase (assertEqual "interp AppC +" (NumV 13) (interp (AppC (IdC "+") [(NumC 4), (NumC 9)]) top_env)),
    TestCase (assertEqual "interp AppC substring" (StrV "llo") (interp (AppC (IdC "substring") [(StrC "Hello World"), (NumC 2), (NumC 5)]) top_env)),
    TestCase (assertEqual "interp LamC >=" (CloV ["x", "y"] (AppC (IdC "<=") [(IdC "y"), (IdC "x")]) top_env) (interp (LamC ["x", "y"] (AppC (IdC "<=") [(IdC "y"), (IdC "x")])) top_env)),
    TestCase (assertEqual "interp Apply LamC >=" (BoolV True) (interp (AppC (LamC ["x", "y"] (AppC (IdC "<=") [(IdC "y"), (IdC "x")])) [(NumC 3), (NumC (-2))]) top_env)),
    TestCase (assertError "interp: IfC test does not evaluate to boolean" (interp (IfC (NumC 5) (NumC 1) (NumC 2)) top_env)),
    TestCase (assertError "interp: AppC parameter and argument lengths don't match" (interp (AppC (LamC ["x"] (IdC "x")) [(NumC 22), (NumC 15)]) top_env)),
    TestCase (assertError "interp: AppC function does not evaluate to CloV or PrimV" (interp (AppC (IdC "false") [(NumC 3)]) top_env)),

    TestCase (assertEqual "prim_eval +" (NumV 6) (prim_eval OpAdd [(NumV 2), (NumV 4)])),
    TestCase (assertEqual "prim_eval -" (NumV (-2)) (prim_eval OpSub [(NumV 2), (NumV 4)])),
    TestCase (assertEqual "prim_eval *" (NumV 8) (prim_eval OpMult [(NumV 2), (NumV 4)])),
    TestCase (assertEqual "prim_eval /" (NumV 0.5) (prim_eval OpDiv [(NumV 2), (NumV 4)])),
    TestCase (assertEqual "prim_eval <=" (BoolV True) (prim_eval OpLe [(NumV 2), (NumV 4)])),
    TestCase (assertEqual "prim_eval substring" (StrV " two") (prim_eval OpSubStr [(StrV "one two three"), (NumV 3), (NumV 7)])),
    TestCase (assertEqual "prim_eval strlen" (NumV 13) (prim_eval OpStrLen [(StrV "one two three")])),
    TestCase (assertEqual "prim_eval =" (BoolV False) (prim_eval OpEq [(NumV 2), (NumV 4)])),
    TestCase (assertEqual "prim_eval =" (BoolV True) (prim_eval OpEq [(StrV "hello"), (StrV "hello")])),
    TestCase (assertEqual "prim_eval =" (BoolV True) (prim_eval OpEq [(BoolV False), (BoolV False)])),
    TestCase (assertEqual "prim_eval =" (BoolV False) (prim_eval OpEq [(PrimV OpSub), (PrimV OpSub)])),
    TestCase (assertError "prim_eval: invalid substring arguments: hello from 5 to 3" (prim_eval OpSubStr [(StrV "hello"), (NumV 5), (NumV 3)])),
    TestCase (assertError "test error" (prim_eval OpErr [(StrV "test error")])),
    TestCase (assertError "prim_eval: invalid operation: OpAdd" (prim_eval OpAdd [(StrV "hello"), (NumV 2)])),
    TestCase (assertEqual "show ExprC" "NumC 1.0" (show (NumC 1))),
    TestCase (assertBool "equal ExprC" (NumC 1 == NumC 1)),
    TestCase (assertBool "values are not equal (not equal test)" (NumV 1 /= NumV 2)),
    TestCase (assertBool "expressions differ" (NumC 1 /= NumC 2)),
    TestCase (assertBool "operations differ" (OpAdd /= OpSub)),
    TestCase (assertBool "environments differ" (Env [] /= top_env)),
    TestCase (assertBool "bindings differ" (Binding "x" (NumV 1) /= Binding "y" (NumV 1))),
    TestCase (assertEqual "serialize number" "4.0" (serialize (NumV 4))),
    TestCase (assertEqual "serialize string" "\"hello\"" (serialize (StrV "hello"))),
    TestCase (assertEqual "serialize boolean" "True" (serialize (BoolV True))),
    TestCase (assertEqual "serialize closure" "#<procedure>" (serialize (CloV ["x"] (IdC "x") top_env))),
    TestCase (assertEqual "serialize primitive" "#<primop>" (serialize (PrimV OpAdd)))
    ]




main :: IO Counts
main = runTestTT tests

