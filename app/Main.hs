module Main where

import Data.Char (isSpace)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hFlush, hPutStr, hPutStrLn, isEOF, stderr, stdout)
import Text.Read (readMaybe)

data HaspExp
  = Integer Integer
  | Symbol String
  | List [HaspExp]
  | Lambda [String] HaspExp

type Environment = [(String, HaspExp)]

atom :: String -> HaspExp
atom token = maybe (Symbol token) Integer (readMaybe token)

readFromTokens :: [String] -> Either String ([String], HaspExp)
readFromTokens [] = Left "unexpected EOF while reading"
readFromTokens ("(" : tokens) = readListExp [] tokens
readFromTokens (")" : _) = Left "unexpected )"
readFromTokens (token : tokens) = Right (tokens, atom token)

readListExp :: [HaspExp] -> [String] -> Either String ([String], HaspExp)
readListExp _ [] = Left "unexpected EOF while reading"
readListExp revExprs (")" : rest) = Right (rest, List (reverse revExprs))
readListExp revExprs tokens = do
  (rest, expr) <- readFromTokens tokens
  readListExp (expr : revExprs) rest

tokenize :: String -> [String]
tokenize [] = []
tokenize (c : cs)
  | isSpace c = tokenize cs
  | isParen c = [c] : tokenize cs
  | otherwise =
      let (token, rest) = span (\x -> not (isSpace x || isParen x)) cs
       in (c : token) : tokenize rest
  where
    isParen x = x == '(' || x == ')'

readLineExp :: String -> Either String (Maybe HaspExp)
readLineExp input = case tokenize input of
  [] -> Right Nothing
  tokens -> do
    (rest, expr) <- readFromTokens tokens
    case rest of
      [] -> Right (Just expr)
      _ -> Left "extra tokens after expression"

evaluate :: Environment -> HaspExp -> Either String (Environment, HaspExp)
evaluate env expr = do
  (definitions, result) <- eval env expr
  pure (definitions ++ env, result)

-- Return only explicit definitions, not the temporary bindings used by a call.
eval :: Environment -> HaspExp -> Either String (Environment, HaspExp)
eval _ value@(Integer _) = Right ([], value)
eval env (Symbol name) = case lookup name env of
  Just value -> Right ([], value)
  Nothing -> Left ("Undefined symbol: " ++ name)
eval _ value@(Lambda _ _) = Right ([], value)
eval _ value@(List []) = Right ([], value)
eval _ (List [Symbol "quote", value]) = Right ([], value)
eval env (List [Symbol "if", condition, thenExp, elseExp]) = do
  value <- snd <$> eval env condition
  case value of
    Integer 0 -> eval env elseExp
    _ -> eval env thenExp
eval _ (List [Symbol "lambda", List params, body]) = do
  names <- mapM parameterName params
  pure ([], Lambda names body)
  where
    parameterName (Symbol name) = Right name
    parameterName _ = Left "Lambda parameters must be symbols"
eval env (List [Symbol "def", Symbol name, value]) = do
  evaluatedValue <- snd <$> eval env value
  pure ([(name, evaluatedValue)], evaluatedValue)
eval env (List (func : args)) = do
  evaluatedFunc <- snd <$> eval env func
  case evaluatedFunc of
    Lambda params body
      | length params == length args -> do
          evaluatedArgs <- mapM (fmap snd . eval env) args
          eval (zip params evaluatedArgs ++ env) body
      | otherwise ->
          Left ("Wrong number of arguments: expected " ++ show (length params) ++ ", got " ++ show (length args))
    _ -> Left ("Not a function: " ++ showValue evaluatedFunc)

showValue :: HaspExp -> String
showValue (Integer n) = show n
showValue (Symbol s) = s
showValue (List xs) = "(" ++ unwords (map showValue xs) ++ ")"
showValue (Lambda params _) = "#<lambda:" ++ unwords params ++ ">"

printError :: String -> IO ()
printError message = hPutStrLn stderr ("Error: " ++ message)

repl :: Environment -> IO ()
repl env = do
  putStr "> "
  hFlush stdout
  eof <- isEOF
  if eof
    then pure ()
    else do
      input <- getLine
      case readLineExp input of
        Left message -> printError message >> repl env
        Right Nothing -> repl env
        Right (Just expr) -> case evaluate env expr of
          Left message -> printError message >> repl env
          Right (newEnv, result) -> putStrLn (showValue result) >> repl newEnv

runBatch :: Environment -> [String] -> IO ()
runBatch _ [] = pure ()
runBatch env tokens = case readFromTokens tokens of
  Left message -> printError message >> exitFailure
  Right (rest, expr) -> case evaluate env expr of
    Left message -> printError message >> exitFailure
    Right (newEnv, result) -> putStrLn (showValue result) >> runBatch newEnv rest

usage :: String
usage =
  unlines
    [ "Usage: hasp [--batch | --help]",
      "Without options, start an interactive session.",
      "With --batch, evaluate expressions from stdin without prompts."
    ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> repl []
    ["--batch"] -> getContents >>= runBatch [] . tokenize
    ["--help"] -> putStr usage
    _ -> printError "unrecognized arguments" >> hPutStr stderr usage >> exitFailure
