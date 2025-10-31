module NewSRS where

import qualified Data.Map as Map

newRule1 :: Int -> String -> String
newRule1 _ [] = []
newRule1 0 ('c': 'a': 'a': xs) = ('a':'c':xs)
newRule1 a (x:xs) = (x: newRule1 (a-1) xs)

newRule2 :: Int -> String -> String
newRule2 _ [] = []
newRule2 0 ('a':'d':'b':xs) = ('a':'c':'b':xs)
newRule2 a (x:xs) = (x: newRule2 (a-1) xs)

newRule3 :: Int -> String -> String
newRule3 _ [] = []
newRule3 0 ('d':'a': 'a': 'a': xs) = ('a':'d':xs)
newRule3 a (x:xs) = (x: newRule3 (a-1) xs)

newRule4 :: Int -> String -> String
newRule4 _ [] = []
newRule4 0 ('b':'d': xs) = ('b':'c':xs)
newRule4 a (x:xs) = (x: newRule4 (a-1) xs)

newRule5 :: Int -> String -> String
newRule5 _ [] = []
newRule5 0 ('a':'c':'d':'b': xs) = ('a':'c':'c':'b':xs)
newRule5 a (x:xs) = (x: newRule5 (a-1) xs)

newRule6 :: Int -> String -> String
newRule6 _ [] = []
newRule6 0 ('a':'d':'d':'b': xs) = ('a':'d':'c':'b':xs)
newRule6 a (x:xs) = (x: newRule6 (a-1) xs)

newRule7 :: Int -> String -> String
newRule7 _ [] = []
newRule7 0 ('b':'a':'d': xs) = ('b':'a':'c':'a':xs)
newRule7 a (x:xs) = (x: newRule7 (a-1) xs)

newRule8 :: Int -> String -> String
newRule8 _ [] = []
newRule8 0 ('a':'c': 'c': 'd': 'b': xs) = ('c':'a':'c':'c':'b':xs)
newRule8 a (x:xs) = (x: newRule8 (a-1) xs)

newRule9 :: Int -> String -> String
newRule9 _ [] = []
newRule9 0 ('a':'c':'d':'d':'b': xs) = ('a':'c':'d':'c':'b':xs)
newRule9 a (x:xs) = (x: newRule9 (a-1) xs)

newRule10 :: Int -> String -> String
newRule10 _ [] = []
newRule10 0 ('b':'a':'a':'d': xs) = ('b':'a':'a':'a':'c':xs)
newRule10 a (x:xs) = (x: newRule10 (a-1) xs)

newRule11 :: Int -> String -> String
newRule11 _ [] = []
newRule11 0 ('b':'a':'c':'a':'d':'b': xs) = ('b':'a':'c':'a':'c':'b':xs)
newRule11 a (x:xs) = (x: newRule11 (a-1) xs)


newSRS = Map.fromList [("caa", newRule1), ("adb", newRule2), ("daaa", newRule3), ("bd", newRule4), ("acdb", newRule5), ("addb", newRule6), ("bad", newRule7), ("accdb", newRule8), ("acddb", newRule9), ("baad", newRule10), ("bacadb", newRule11)]


reversedNewRule1 :: Int -> String -> String
reversedNewRule1 _ [] = []
reversedNewRule1 0 ('a':'c': xs) = ('c': 'a': 'a':xs)
reversedNewRule1 a (x:xs) = (x: reversedNewRule1 (a-1) xs)

reversedNewRule2 :: Int -> String -> String
reversedNewRule2 _ [] = []
reversedNewRule2 0 ('a':'c':'b':xs) = ('a':'d':'b':xs)
reversedNewRule2 a (x:xs) = (x: reversedNewRule2 (a-1) xs)

reversedNewRule3 :: Int -> String -> String
reversedNewRule3 _ [] = []
reversedNewRule3 0 ('a':'d':xs) = ('d':'a': 'a': 'a': xs)
reversedNewRule3 a (x:xs) = (x: reversedNewRule3 (a-1) xs)

reversedNewRule4 :: Int -> String -> String
reversedNewRule4 _ [] = []
reversedNewRule4 0 ('b':'c': xs) = ('b':'d':xs)
reversedNewRule4 a (x:xs) = (x: reversedNewRule4 (a-1) xs)

reversedNewRule5 :: Int -> String -> String
reversedNewRule5 _ [] = []
reversedNewRule5 0 ('a':'c':'c':'b': xs) = ('a':'c':'d':'b':xs)
reversedNewRule5 a (x:xs) = (x: reversedNewRule5 (a-1) xs)

reversedNewRule6 :: Int -> String -> String
reversedNewRule6 _ [] = []
reversedNewRule6 0 ('a':'d':'c':'b': xs) = ('a':'d':'d':'b':xs)
reversedNewRule6 a (x:xs) = (x: reversedNewRule6 (a-1) xs)

reversedNewRule7 :: Int -> String -> String
reversedNewRule7 _ [] = []
reversedNewRule7 0 ('b':'a':'c':'a': xs) = ('b':'a':'d':xs)
reversedNewRule7 a (x:xs) = (x: reversedNewRule7 (a-1) xs)

reversedNewRule8 :: Int -> String -> String
reversedNewRule8 _ [] = []
reversedNewRule8 0 ('c':'a':'c':'c':'b':xs) = ('a':'c': 'c': 'd': 'b': xs)
reversedNewRule8 a (x:xs) = (x: reversedNewRule8 (a-1) xs)

reversedNewRule9 :: Int -> String -> String
reversedNewRule9 _ [] = []
reversedNewRule9 0 ('a':'c':'d':'c':'b':xs) = ('a':'c':'d':'d':'b': xs)
reversedNewRule9 a (x:xs) = (x: reversedNewRule9 (a-1) xs)

reversedNewRule10 :: Int -> String -> String
reversedNewRule10 _ [] = []
reversedNewRule10 0 ('b':'a':'a':'a':'c':xs) = ('b':'a':'a':'d': xs)
reversedNewRule10 a (x:xs) = (x: reversedNewRule10 (a-1) xs)

reversedNewRule11 :: Int -> String -> String
reversedNewRule11 _ [] = []
reversedNewRule11 0 ('b':'a':'c':'a':'c':'b':xs) = ('b':'a':'c':'a':'d':'b': xs)
reversedNewRule11 a (x:xs) = (x: reversedNewRule11 (a-1) xs)


reversedNewSRS = Map.fromList [("ac", reversedNewRule1), ("acb", reversedNewRule2), ("ad", reversedNewRule3), ("bc", reversedNewRule4), ("accb", reversedNewRule5), ("adcb", reversedNewRule6), ("baca", reversedNewRule7), ("caccb", reversedNewRule8), ("acdcb", reversedNewRule9), ("baaac", reversedNewRule10), ("bacab", reversedNewRule11)]