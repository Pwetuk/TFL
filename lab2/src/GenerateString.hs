module GenerateString where
import System.Random (mkStdGen, randomRs)

minLength = 10
maxLength = 100
--generateString :: Int -> String
genFunc :: Int -> [Bool] -> Int -> String

genFunc minIt (x:xs) state = case state of
    0 -> if x && minIt <= 0 then "" else genFunc (minIt-1) xs 1
    1 -> if x then genFunc minIt xs 2 else genFunc minIt xs 3
    2 -> if x then "bbab" ++ genFunc minIt xs 0 else "ab" ++ genFunc minIt xs 0
    3 -> "aba" ++ genFunc minIt xs 4
    4 -> if x then "b" ++ genFunc minIt xs 4 else genFunc minIt xs 5
    5 -> if x then "bab" ++ genFunc minIt xs 5 else genFunc minIt xs 0


generateCorrectString :: Int -> String
generateCorrectString seed = genFunc minLength (randomRs (False, True) $ mkStdGen seed) 0

generateString :: Int -> String
generateString seed = take (head (randomRs (0, 100) $ mkStdGen seed)) (randomRs ('a', 'b') $ mkStdGen seed)



-- ababb bbab ab ab ababbbabbabbab ababbb aba ababb bbab ab ababab
-- bbab3aba4b4b3aba2bbab3aba4b2ab2ab3aba4b4b4b4b4b4b5bab3aba4b4b3aba4b4b4b4b5bab


-- abababbababbbababababbabababbababaababaabbbabababab
--ab  aba bb aba b bbab  aba babbab aba  bbab  aba  ab  aba  ab  bbab  aba bab 