module StringGeneration where
import System.Random (randomRs, mkStdGen)

possibleSubstrings = ["a", "b", "c", "d", "caa", "adb", "daaa", "bd", "acdb", "addb", "bad", "accb", "acddb", "baad", "bacadb", "caadb", "caacdb", "caaddb", "caccb", "caacddb", "daaacdb", "daaaddb", "daaaccb", "daaacddb", "bdaaa", "badaaa", "daadaaa"]

generateString :: Int -> String
genFunc :: Int -> [Int] -> String

generateString seed = genFunc (head $ randomRs (20, 30) $ mkStdGen seed) (randomRs (0, length possibleSubstrings-1) $ mkStdGen seed)


genFunc 0 _ = []
genFunc a (x:xs) = possibleSubstrings !! x ++ (genFunc (a-1) xs)


alphabet = ['a', 'b', 'c', 'd']

generateString2 :: Int -> String
genFunc2 :: Int -> [Int] -> String

genFunc2 0 _ = []
genFunc2 a (x:xs) = (alphabet !! x:(genFunc2 (a-1) xs))


generateString2 seed = genFunc2 (head $ randomRs (50, 100) $ mkStdGen seed) (randomRs (0, length alphabet-1) $ mkStdGen seed)

chosenGenerateString = generateString