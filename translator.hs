import Data.List
import System.IO

-- Data type to represent expressions
data Expr
    = Add Expr Expr
    | Mul Expr Expr
    | Var String
    | Num Int
    deriving Show

-- Parser for expressions
parseExpr :: [String] -> Expr
parseExpr [x] 
    | all (`elem` "0123456789") x = Num (read x)
    | otherwise = Var x

parseExpr [a,"+",b] = Add (parseExpr [a]) (parseExpr [b])
parseExpr [a,"*",b] = Mul (parseExpr [a]) (parseExpr [b])

parseExpr _ = error "Invalid expression"

-- Convert expression to procedural style code
translate :: String -> Expr -> String
translate fname expr =
    "function " ++ fname ++ "(x) {\n    return " ++ gen expr ++ ";\n}"

-- Generate expression output
gen :: Expr -> String
gen (Add a b) = gen a ++ " + " ++ gen b
gen (Mul a b) = gen a ++ " * " ++ gen b
gen (Var x) = x
gen (Num n) = show n

main :: IO ()
main = do
    putStrLn "Enter function name:"
    fname <- getLine

    putStrLn "Enter functional expression (example: x * x):"
    line <- getLine

    let tokens = words line
    let ast = parseExpr tokens

    putStrLn "\nTranslated Code:\n"
    putStrLn (translate fname ast)