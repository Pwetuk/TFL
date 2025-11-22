module Main where
import Testing
import System.Random(randomIO)

import Control.Monad (when)


main :: IO ()
main = do
    let iterations = 100000000
    seed <- randomIO :: IO Int
    putStrLn $ show seed
    let testAutos = False
    {-
    resNFA <- testNFA iterations seed
    if resNFA 
        then putStrLn "NFA tested"
        else putStrLn "Something went wrong with NFA"

    resDFA <- testDFA iterations seed
    if resDFA 
        then putStrLn "DFA tested"
        else putStrLn "Something went wrong with DFA"
    
    resDFAMinimized <- testDFAMinimized iterations seed
    if resDFAMinimized 
        then putStrLn "Minimized DFA tested"
        else putStrLn "Something went wrong with minimized DFA"
    
    putStrLn $ show (isInLangConstructedNFA "ababbabbbbbbb")
    ^(ab(ab*(bab)*)?|bbab)*$
    ^((bb)?ab|abab*(bab)*)*$
    -}

    when (testAutos) (do
        resNFA <- randomTestNFA iterations
        if resNFA 
            then putStrLn "NFA tested"
            else putStrLn "Something went wrong with NFA"

        resDFAMinimized <- randomTestDFAMinimized iterations
        if resDFAMinimized 
            then putStrLn "Minimized DFA tested"
            else putStrLn "Something went wrong with minimized DFA"

        resDFA <- randomTestDFA iterations
        if resDFA 
            then putStrLn "DFA tested"
            else putStrLn "Something went wrong with DFA")
    

    resRegex <- randomTestRegex iterations
    if resRegex 
        then putStrLn "DFA tested"
        else putStrLn "Something went wrong with DFA"

-- (ba abababab b ba