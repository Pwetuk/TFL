module NFAFuncs where

import qualified Data.Map as Map
import qualified Data.Set as Set

import Control.Monad (mapM_)

data NFAState = NFAState
    {a :: [Integer]
    , b :: [Integer]
    , end :: Bool
    } deriving (Show, Eq)


type NFA = Map.Map Integer (NFAState)


constructedNFA = Map.fromList [
    (1, NFAState [4, 5] [2] True),
    (2, NFAState [] [3] False),
    (3, NFAState [4] [] False),
    (4, NFAState [] [1] False),
    (5, NFAState [] [6] False),
    (6, NFAState [7] [] False),
    (7, NFAState [4, 5] [2, 7, 8] True),
    (8, NFAState [9] [] False),
    (9, NFAState [] [1, 10] False),
    (10, NFAState [] [ 8] True)]

isInLangNFA :: String -> NFA -> Set.Set Integer -> Bool
isInLangNFA [] someNFA states = foldr (\state res -> case Map.lookup state someNFA of 
    Nothing -> False
    Just rule -> res || (end rule)) False states
isInLangNFA (x:xs) someNFA states = case Set.null states of
    True -> False
    False -> isInLangNFA xs someNFA (foldr (\state some -> Set.union (case Map.lookup state someNFA of
        Nothing -> Set.empty
        Just rule -> Set.fromList $ case x of
            'a' -> a rule
            'b' -> b rule
            _ -> []) some) Set.empty states)

isInLangConstructedNFA :: String -> Bool
isInLangConstructedNFA testString = isInLangNFA testString constructedNFA $ Set.singleton 1


isInLangNFAT :: String -> NFA -> Set.Set Integer -> IO Bool
isInLangNFAT [] someNFA states = return $ foldr (\state res -> case Map.lookup state someNFA of 
    Nothing -> False
    Just rule -> res || (end rule)) False states
isInLangNFAT (x:xs) someNFA states = do
    putStrLn $ show states
    case Set.null states of
        True -> return False
        False -> isInLangNFAT xs someNFA (foldr (\state some -> Set.union (case Map.lookup state someNFA of
            Nothing -> Set.empty
            Just rule -> Set.fromList $ case x of
                'a' -> a rule
                'b' -> b rule
                _ -> []) some) Set.empty states)


stepNFA :: Char -> NFA -> Set.Set Integer -> Set.Set Integer
stepNFA symb someNFA initialStates = case Set.null initialStates of
    True -> Set.empty
    False -> foldr (\state some -> Set.union (case Map.lookup state someNFA of
        Nothing -> Set.empty
        Just rule -> Set.fromList $ case symb of
            'a' -> a rule
            'b' -> b rule
            _ -> []) some) Set.empty initialStates


determinizeNFAT :: NFA -> Set.Set (Set.Set Integer) -> Set.Set (Set.Set Integer) -> IO Bool
determinizeNFAT someNFA checked upToCheck = if Set.null upToCheck
    then return True
    else do
        mapM_ (\state -> do
            let nextStateA = stepNFA 'a' someNFA state
            let nextStateB = stepNFA 'b' someNFA state
            putStrLn $ (show state) ++ " -a-> " ++ (show nextStateA)
            putStrLn $ (show state) ++ " -b-> " ++ (show nextStateB)
            ) upToCheck
        let newStatesA = foldr (\toCheck res -> Set.union res $ Set.singleton (stepNFA 'a' someNFA toCheck)) Set.empty upToCheck
        let newStatesB = foldr (\toCheck res -> Set.union res $ Set.singleton (stepNFA 'b' someNFA toCheck)) Set.empty upToCheck
        --putStrLn $ show newStatesA
        --putStrLn $ show newStatesB
        let newChecked = Set.union checked upToCheck
        let potentialUpToCheck = Set.union newStatesA newStatesB
        putStrLn $ show (Set.difference potentialUpToCheck newChecked)
        determinizeNFAT someNFA newChecked (Set.difference potentialUpToCheck newChecked)
        return True


getAllEnds :: NFA -> Set.Set Integer
getAllEnds someNFA = Map.foldrWithKey (\k x res -> Set.union res $ if (end x) then Set.singleton k else Set.empty) Set.empty someNFA