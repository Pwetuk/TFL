module SRSfuncs where

import Control.Monad (foldM)

import OriginalSRS
import NewSRS
import StringGeneration
import Invariants

import Data.List (tails, isPrefixOf)
import System.Random (randomRs, mkStdGen)
import qualified Data.Map as Map
import qualified Data.Set as Set

findAllOccurrences :: [String] -> String -> [(Int, String)]
findAllOccurrences to_find str = [(i, substr) | (i, s) <- zip[0..] (tails str), substr <- to_find, isPrefixOf substr s]


applyRandomRule :: Int -> String -> [(Int, String)] -> Map.Map String (Int -> String -> String)-> Maybe String

applyRandomRule seed toRewrite occurrences rulesMap = do
    case occurrences of 
        [] ->   Nothing
        _ ->    let randInd = head $ randomRs (0, length occurrences - 1) $ mkStdGen seed
                    (x, substr) = occurrences !! randInd
                in case Map.lookup substr rulesMap of
                    Nothing -> Nothing
                    Just rule -> Just (rule x toRewrite)


rewriteRandom :: Int -> String -> Map.Map String (Int -> String -> String) -> String

rewriteRandom seed toRewrite rulesMap = 
    let occurrences = findAllOccurrences  (Map.keys rulesMap) toRewrite
    in case applyRandomRule seed toRewrite occurrences rulesMap of
        Nothing -> toRewrite
        Just str -> rewriteRandom (head $ randomRs(0, 10000) $ mkStdGen seed) str rulesMap

rewriteRandomt :: Int -> String -> Map.Map String (Int -> String -> String) -> IO String

rewriteRandomt seed toRewrite rulesMap = do
    let occurrences = findAllOccurrences  (Map.keys rulesMap) toRewrite
    case applyRandomRule seed toRewrite occurrences rulesMap of
        Nothing -> return toRewrite
        Just str -> case map (\x -> x str) invariants of
                        (1:1:1:[]) -> rewriteRandomt (head $ randomRs(0, 10000) $ mkStdGen seed) str rulesMap
                        _ -> rewriteRandomt (head $ randomRs(0, 10000) $ mkStdGen seed) str rulesMap


rewriteForMeta :: [Int] -> String -> Int -> Map.Map String (Int -> String -> String) -> [(String -> Int)] -> IO Bool
rewriteForMeta originalVals toRewrite seed someSRS invs = do
    let calculatedInvs = map (\x -> x toRewrite) invs
    case (==) originalVals calculatedInvs of
        False -> do 
            return False
        True -> case applyRandomRule seed toRewrite (findAllOccurrences (Map.keys someSRS) toRewrite) someSRS of
            Nothing -> return True
            Just someString -> rewriteForMeta originalVals someString (head (randomRs (0, 1000) (mkStdGen seed))) someSRS invs



metaTest :: Int -> Int -> Map.Map String (Int -> String -> String) -> [String -> Int] -> IO Bool
metaTest seed iterations someSRS invs = 
    foldM (\acc i -> do
        let generatedString = (chosenGenerateString (seed + i))
        let originalVals = (map (\x -> x generatedString) invs)
        res <- rewriteForMeta originalVals generatedString (seed+i) someSRS invs
        return $! acc && res) True [0..iterations-1]



applyAllRules :: String -> [(Int, String)] -> Map.Map String (Int -> String -> String) -> Set.Set String
applyAllRules toRewrite occurrences someSRS = 
    case occurrences of
        [] -> Set.singleton toRewrite
        _ -> foldl Set.union Set.empty ( map (\(ind, substr) -> case Map.lookup substr someSRS of
            Nothing -> Set.empty
            Just rule -> Set.singleton $ rule ind toRewrite) occurrences)


applyOnLayer :: Set.Set String -> Map.Map String (Int -> String -> String) -> Set.Set String
applyOnLayer layerBefore someSRS = 
    foldl (\acc y -> Set.union acc $ (\x -> applyAllRules x (findAllOccurrences (Map.keys someSRS) x) someSRS) y) Set.empty layerBefore 

fuzzTesting :: Int -> Int -> Map.Map String (Int -> String -> String) -> Map.Map String (Int -> String -> String) -> Map.Map String (Int -> String -> String) -> IO Bool
fuzzTesting seed iterations someOrigSRS someNewSRS someReversedSRS= do
    successful <- foldM (\acc i -> do
        let origStr = chosenGenerateString (seed+i)
        let rewritedStr = rewriteRandom (seed+i) origStr origSRS
        testRes <- testLoop 50 (Set.singleton origStr) (Set.singleton rewritedStr) newSRS reversedNewSRS
        if testRes
            then return (acc+1)
            else return acc
        ) 0 [0..iterations-1]
    putStrLn ("Percent: " ++ (show ((fromIntegral successful / fromIntegral iterations) * 100)))
    let percent = (fromIntegral successful / fromIntegral iterations) * 100
    if percent > 50
        then 
            return True
        else
            return False


testLoop :: Int -> Set.Set String -> Set.Set String -> Map.Map String (Int -> String -> String) -> Map.Map String (Int -> String -> String) -> IO Bool
testLoop 0 _ originalLayer _ _ = do
    return False
testLoop depth resultedLayer originalLayer someSRS reversedSRS = do
    let nextLayer = (Set.union (applyOnLayer originalLayer someSRS) $ applyOnLayer resultedLayer reversedSRS)
    if Set.null $ Set.intersection nextLayer resultedLayer
        then testLoop (depth - 1) resultedLayer nextLayer someSRS reversedSRS
        else return True