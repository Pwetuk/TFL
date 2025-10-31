module OriginalSRS where

import qualified Data.Map as Map


rule1 :: Int -> String -> String
rule1 _ [] = []
rule1 0 ('c': 'a': 'a': xs) = ('a':'c':xs)
rule1 a (x:xs) = (x: rule1 (a-1) xs)

rule2 :: Int -> String -> String
rule2 _ [] = []
rule2 0 ('a':'c':'b':xs) = ('a':'d':'b':xs)
rule2 a (x:xs) = (x: rule2 (a-1) xs)

rule3 :: Int -> String -> String
rule3 _ [] = []
rule3 0 ('a':'d':xs) = ('d':'a':'a':'a':xs)
rule3 a (x:xs) = (x: rule3 (a-1) xs)

rule4 :: Int -> String -> String
rule4 _ [] = []
rule4 0 ('b':'d':xs) = ('b':'c':xs)
rule4 a (x:xs) = (x: rule4 (a-1) xs)

origSRS = Map.fromList [("caa", rule1), ("acb", rule2), ("ad", rule3), ("bd", rule4)]


reversedRule1 :: Int -> String -> String
reversedRule1 _ [] = []
reversedRule1 0 ('a':'c':xs) = ('c': 'a': 'a': xs)
reversedRule1 a (x:xs) = (x: reversedRule1 (a-1) xs)

reversedRule2 :: Int -> String -> String
reversedRule2 _ [] = []
reversedRule2 0 ('a':'d':'b':xs) = ('a':'c':'b':xs)
reversedRule2 a (x:xs) = (x: reversedRule2 (a-1) xs)

reversedRule3 :: Int -> String -> String
reversedRule3 _ [] = []
reversedRule3 0 ('d':'a':'a':'a':xs) = ('a':'d':xs)
reversedRule3 a (x:xs) = (x: reversedRule3 (a-1) xs)

reversedRule4 :: Int -> String -> String
reversedRule4 _ [] = []
reversedRule4 0 ('b':'c':xs) = ('b':'d':xs)
reversedRule4 a (x:xs) = (x: reversedRule4 (a-1) xs)

reversedOrigSRS = Map.fromList [("ac", reversedRule1), ("adb", reversedRule2), ("daaa", reversedRule3), ("bc", reversedRule4)]
