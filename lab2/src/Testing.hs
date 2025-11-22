module Testing where 
import GenerateString
import NFAFuncs(isInLangConstructedNFA)
import DFA(isInLangConstructedDFA, isInLangMinimizedDFA)
import System.Random(randomRs, mkStdGen)
import Text.Regex.PCRE ((=~))
import Control.Monad(when)

import System.Random(randomIO)

testedRegExpr = "^((bba|a)b|abab*(bab)*)*$"

testNFA :: Int -> Int -> IO Bool
testNFA 0 _ = return True
testNFA count seed = do
    let testStr = generateCorrectString seed
    case isInLangConstructedNFA testStr of
        True -> testNFA (count - 1) $ head (randomRs (0, 100000) $ mkStdGen seed)
        False -> do
            putStrLn testStr
            testNFA (count - 1) $ head (randomRs (0, 100000) $ mkStdGen seed)
            return False


testDFA :: Int -> Int -> IO Bool
testDFA 0 _ = return True
testDFA count seed = do
    let testStr = generateCorrectString seed
    case isInLangConstructedDFA testStr of
        True -> testDFA (count - 1) $ head (randomRs (0, 100000) $ mkStdGen seed)
        False -> do
            putStrLn testStr
            testDFA (count - 1) $ head (randomRs (0, 100000) $ mkStdGen seed)
            return False


testDFAMinimized :: Int -> Int -> IO Bool
testDFAMinimized 0 _ = return True
testDFAMinimized count seed = do
    let testStr = generateCorrectString seed
    case isInLangMinimizedDFA testStr of
        True -> testDFAMinimized (count - 1) $ head (randomRs (0, 100000) $ mkStdGen seed)
        False -> do
            putStrLn testStr
            testDFAMinimized (count - 1) $ head (randomRs (0, 100000) $ mkStdGen seed)
            return False



randomTestNFA :: Int -> IO Bool
randomTestNFA 0  = return True
randomTestNFA count = do
    newseed <- randomIO :: IO Int
    let testStr = generateString newseed
    let res = (testStr =~ testedRegExpr) :: Bool
    case (==) res $ isInLangConstructedNFA testStr of
        True -> randomTestNFA (count - 1)
        False -> do
            putStrLn (testStr ++ show res)
            randomTestNFA (count - 1)
            return False


randomTestDFA :: Int -> IO Bool
randomTestDFA 0 = return True
randomTestDFA count = do
    newseed <- randomIO :: IO Int
    let testStr = generateString newseed
    let res = (testStr =~ testedRegExpr) :: Bool
    case (==) res $ isInLangConstructedDFA testStr of
        True -> randomTestDFA (count - 1)
        False -> do
            putStrLn (testStr ++ show res)
            randomTestDFA (count - 1)
            return False


randomTestDFAMinimized :: Int -> IO Bool
randomTestDFAMinimized 0 = return True
randomTestDFAMinimized count = do
    newseed <- randomIO :: IO Int
    let testStr = generateString newseed
    let res = (testStr =~ testedRegExpr) :: Bool
    case (==) res $ isInLangMinimizedDFA testStr of
        True -> randomTestDFAMinimized (count - 1)
        False -> do
            putStrLn (testStr ++ show res)
            randomTestDFAMinimized (count - 1)
            return False


randomTestRegex :: Int -> IO Bool
randomTestRegex 0 = return True
randomTestRegex count = do
    newseed <- randomIO :: IO Int
    let testStr = generateString newseed
    let res = (testStr =~ testedRegExpr) :: Bool
    --let res1 = (testStr =~ "^(((bb)?ab|aba)((?<=a)(b*(bab)*))?)*$") :: Bool
    --Не понятно, когда нужно заканчивать итерацию первой регулярки. Возможно надо зацепиться за то, что подстрок bbb после b* быть не может. Но опять не понятно как тут быть(look ahead)
    let res2 = (testStr =~ "^(((bb)?ab|aba((?!bbb)(?!abab)(a|b))*((?=bbb)b)?((?=abab)ab)?))*$")
    let res1 = (testStr =~ "^((b|a)((?<=a)(b*(bab)*))?)*$")
    case (==) res $ (&&) res1 res2 of
        True -> randomTestRegex (count - 1)
        False -> do
            putStrLn (testStr ++ " " ++ show res)
            randomTestRegex (count - 1)
            return False