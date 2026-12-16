module Main where

import Control.Monad (unless)
import System.Exit (ExitCode (..), exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)

type Transcript = (ExitCode, String, String)

check :: String -> [String] -> String -> Transcript -> IO ()
check name args input expected = do
  actual <- readProcessWithExitCode "hasp" args input
  unless (actual == expected) $ do
    hPutStrLn stderr (name ++ "\n  expected: " ++ show expected ++ "\n  actual:   " ++ show actual)
    exitFailure

main :: IO ()
main = do
  check "REPL treats EOF as normal" [] "" (ExitSuccess, "> ", "")
  check
    "REPL keeps definitions after read and evaluation errors"
    []
    "(def x 7)\n(def x missing)\n)\n(quote (a\n1 2\n\t  \nx"
    ( ExitSuccess,
      "> 7\n> > > > > > 7\n> ",
      unlines
        [ "Error: Undefined symbol: missing",
          "Error: unexpected )",
          "Error: unexpected EOF while reading",
          "Error: extra tokens after expression"
        ]
    )
  check
    "REPL keeps the documented Lisp forms and printed values"
    []
    "(quote (a -42 ()))\n(if 0 2 3)\n(if -1 2 missing)\n(def f (lambda (a) (if a 2 3)))\n(f 1)\n(f 0)\n"
    (ExitSuccess, "> (a -42 ())\n> 3\n> 2\n> #<lambda:a>\n> 2\n> 3\n> ", "")
  check
    "Parameters do not leak; dynamic scope and explicit definitions are retained"
    ["--batch"]
    ( unlines
        [ "(def x 5)",
          "(def read-x (lambda () x))",
          "((lambda (x) (read-x)) 9)",
          "x",
          "((lambda (x) (def y x)) 6)",
          "x y",
          "(if 1 (def z 8) missing)",
          "z"
        ]
    )
    (ExitSuccess, unlines ["5", "#<lambda:>", "9", "5", "6", "5", "6", "8", "8"], "")
  check
    "Arguments are evaluated even when the function ignores them"
    ["--batch"]
    "((lambda (unused) 1) missing)"
    (ExitFailure 1, "", "Error: Undefined symbol: missing\n")
  check
    "Invalid parameters are diagnosed before a definition is installed"
    []
    "(def f (lambda (1) 3))\nf\n"
    (ExitSuccess, "> > > ", "Error: Lambda parameters must be symbols\nError: Undefined symbol: f\n")
  check
    "Bad applications produce errors without breaking the REPL"
    []
    "((lambda () 1) missing)\n(1 2)\n1\n"
    (ExitSuccess, "> > > 1\n> ", "Error: Wrong number of arguments: expected 0, got 1\nError: Not a function: 1\n")
  check
    "Batch mode accepts multiline forms and adjacent expressions"
    ["--batch"]
    "\r\n(def a\n  1)(if a 2 3)\t(quote (x (y)))\n()"
    (ExitSuccess, "1\n2\n(x (y))\n()\n", "")
  check
    "Batch mode accepts empty input"
    ["--batch"]
    " \t\n"
    (ExitSuccess, "", "")
  check
    "Batch mode stops on a read error after printing prior results"
    ["--batch"]
    "1 ) 2"
    (ExitFailure 1, "1\n", "Error: unexpected )\n")
  check
    "Batch mode reports an unfinished final form"
    ["--batch"]
    "1 (quote (x)"
    (ExitFailure 1, "1\n", "Error: unexpected EOF while reading\n")
  check
    "Batch mode stops on an evaluation error after printing prior results"
    ["--batch"]
    "1 missing 2"
    (ExitFailure 1, "1\n", "Error: Undefined symbol: missing\n")
  check
    "Help explains interactive and batch operation"
    ["--help"]
    ""
    (ExitSuccess, unlines usage, "")
  check
    "Unrecognized arguments fail with usage"
    ["--bad-option"]
    ""
    (ExitFailure 1, "", unlines ("Error: unrecognized arguments" : usage))
  putStrLn "All hasp CLI tests passed."
  where
    usage =
      [ "Usage: hasp [--batch | --help]",
        "Without options, start an interactive session.",
        "With --batch, evaluate expressions from stdin without prompts."
      ]
