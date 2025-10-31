module Invariants where

inv1 :: String -> Int
inv1 ('b':xs) = (+) 1 $ inv1 xs
inv1 (_:xs) = inv1 xs
inv1 [] = 0


inv2 :: String -> Int
inv2 ('c':xs) = (+) 1 $ inv2 xs
inv2 ('d':xs) = (+) 1 $ inv2 xs
inv2 (_:xs) = inv2 xs
inv2 [] = 0

inv3 :: String -> Int
inv3 [] = 0
inv3 ('a':_) = 1
inv3 (_:xs) = inv3 xs


invariants = [inv1, inv2, inv3]