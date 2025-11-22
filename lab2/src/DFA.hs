module DFA where

import qualified Data.Map as Map
import qualified Data.Set as Set

import NFAFuncs (stepNFA, NFA, constructedNFA, getAllEnds)

onesStr = "1":onesStr

data DFAState = DFAState
    {a :: Integer
    , b :: Integer
    , end :: Bool
    } deriving (Show, Eq)

type DFA = Map.Map Integer (DFAState)

autoDFA = Map.fromList [(1,DFAState {a = 8, b = 2, end = True}),
    (2,DFAState {a = -1, b = 3, end = False}),
    (3,DFAState {a = 4, b = -1, end = False}),
    (4,DFAState {a = -1, b = 1, end = False}),
    (5,DFAState {a = -1, b = 9, end = False}),
    (6,DFAState {a = 10, b = 2, end = True}),
    (7,DFAState {a = 5, b = 3, end = False}),
    (8,DFAState {a = -1, b = 6, end = False}),
    (9,DFAState {a = 8, b = 7, end = True}),
    (10,DFAState {a = 8, b = 15, end = True}),
    (11,DFAState {a = -1, b = 12, end = False}),
    (12,DFAState {a = 10, b = 7, end = True}),
    (13,DFAState {a = 11, b = 13, end = True}),
    (14,DFAState {a = 8, b = 16, end = True}),
    (15,DFAState {a = 14, b = 13, end = True}),
    (16,DFAState {a = 14, b = 13, end = True})]

autoMinimizedDFA = Map.fromList [(1,DFAState {a = 8, b = 2, end = True}),
    (2,DFAState {a = -1, b = 3, end = False}),
    (3,DFAState {a = 4, b = -1, end = False}),
    (4,DFAState {a = -1, b = 1, end = False}),
    (5,DFAState {a = -1, b = 9, end = False}),
    (6,DFAState {a = 10, b = 2, end = True}),
    (7,DFAState {a = 5, b = 3, end = False}),
    (8,DFAState {a = -1, b = 6, end = False}),
    (9,DFAState {a = 8, b = 7, end = True}),
    (10,DFAState {a = 8, b = 15, end = True}),
    (11,DFAState {a = -1, b = 12, end = False}),
    (12,DFAState {a = 10, b = 7, end = True}),
    (13,DFAState {a = 11, b = 13, end = True}),
    (15,DFAState {a = 10, b = 13, end = True})]



isInLangDFA :: String -> DFA -> Integer -> Bool
isInLangDFA _ _ (-1) = False
isInLangDFA [] someDFA state = case Map.lookup state someDFA of
    Nothing -> False
    Just newState -> end newState
isInLangDFA (x:xs) someDFA state = case Map.lookup state someDFA of
    Nothing -> False
    Just newState -> 
        if x == 'a' 
            then isInLangDFA xs someDFA $ a newState 
            else isInLangDFA xs someDFA $ b newState


isInLangConstructedDFA :: String -> Bool
isInLangConstructedDFA testString = isInLangDFA testString autoDFA 1


isInLangMinimizedDFA :: String -> Bool
isInLangMinimizedDFA testString = isInLangDFA testString autoMinimizedDFA 1

concatInt :: Set.Set Integer -> Integer
concatInt someSet = read (case foldl (\res some -> (++) res $ show some ) "" someSet of
    "" -> "-1"
    smth -> smth) :: Integer

transformToDFAState :: Set.Set Integer -> Set.Set Integer -> Set.Set Integer -> Set.Set Integer -> (Integer, DFAState)
transformToDFAState prevState nextStateA nextStateB endStates = (concatInt prevState, DFAState (concatInt nextStateA) (concatInt nextStateB) (not $ Set.disjoint prevState endStates))

determinizeNFAFunc :: NFA -> Set.Set (Set.Set Integer) -> Set.Set (Set.Set Integer) -> Set.Set Integer -> DFA
determinizeNFAFunc someNFA checked upToCheck endStates = if Set.null upToCheck
    then Map.empty
    else
        let newStatesA = foldr (\toCheck res -> Set.union res $ Set.singleton (stepNFA 'a' someNFA toCheck)) Set.empty upToCheck
            newStatesB = foldr (\toCheck res -> Set.union res $ Set.singleton (stepNFA 'b' someNFA toCheck)) Set.empty upToCheck
            newChecked = Set.union checked upToCheck
            potentialUpToCheck = Set.union newStatesA newStatesB
        in Map.union (Map.fromList $ foldl (\res some -> res ++ [transformToDFAState 
            some (stepNFA 'a' someNFA some) (stepNFA 'b' someNFA some) endStates]) [] upToCheck)
            $ determinizeNFAFunc someNFA newChecked (Set.difference potentialUpToCheck newChecked) endStates


getMinimalDFAStateNums :: DFA -> Map.Map Integer Integer
getMinimalDFAStateNums someDFA = Map.fromList $ ([(-1, -1)] ++ zip (Map.keys someDFA) [1..])

reduceDFAStateNums :: DFA -> DFA
reduceDFAStateNums someDFA = 
    let newStates = getMinimalDFAStateNums someDFA
    in Map.map (\val -> DFAState 
        (case Map.lookup (a val) newStates of
            Nothing -> (a val)
            Just st -> st) 
        (case Map.lookup (b val) newStates of
            Nothing -> (b val)
            Just st -> st)
        (end val))
        (Map.mapKeys (\key -> case Map.lookup key newStates of
            Nothing -> key
            Just num -> num) someDFA)

determinizeNFA :: NFA -> DFA
determinizeNFA someNFA = reduceDFAStateNums $ determinizeNFAFunc someNFA (Set.singleton Set.empty) (Set.singleton $ Set.singleton 1) (getAllEnds someNFA)


sortIntoClasses :: DFA -> Set.Set (Set.Set Integer)
sortIntoClasses someDFA = Set.union (Set.singleton $ Set.singleton (-1)) $ Set.union (Set.singleton (Set.fromList [i | i <- [1..(toInteger $ Map.size someDFA)], end $ someDFA Map.! i]))
    (Set.singleton (Set.fromList [i | i <- [1..(toInteger $ Map.size someDFA)], not (end $ someDFA Map.! i)])) 

getAllDFANonEnds :: DFA -> Set.Set Integer
getAllDFANonEnds someDFA = Map.foldrWithKey (\k x res -> Set.union res $ if not $ end x then Set.singleton k else Set.empty) Set.empty someDFA

checkClasses :: DFA -> Set.Set (Set.Set Integer) -> Set.Set (Set.Set Integer) -> Set.Set (Set.Set Integer)
checkClasses someDFA oldClasses newClasses = if oldClasses == newClasses
        then newClasses
        else
            let enumerated = Map.fromList (foldr (\(num, el) res -> [(i, s) | i <- el, s <- [num]] ++ res) [] (zip [1..] (foldr (\some res -> res ++ [Set.toList some]) [] newClasses)))
            in checkClasses someDFA newClasses (
                splitClasses enumerated someDFA)

splitClasses :: Map.Map Integer Integer -> DFA -> Set.Set (Set.Set Integer)
splitClasses enumerated someDFA = Set.fromList ([Set.singleton (-1)] ++ [Set.fromList $ [x | x <- [1..(toInteger $ Map.size someDFA)], 
    (&&) ((enumerated Map.! (a $ someDFA Map.! x)) == (enumerated Map.! (a $ someDFA Map.! s)))
    ((enumerated Map.! (b $ someDFA Map.! x)) == (enumerated Map.! (b $ someDFA Map.! s)))] | s <- [1..(toInteger $ Map.size someDFA)]])

purgeStates :: Set.Set Integer -> DFA -> DFA
purgeStates someClass someDFA = 
    let someEl = Set.findMin someClass
        toPurge = Set.difference someClass $ Set.singleton someEl
    in Map.fromList (Map.foldrWithKey (\k state res -> if Set.member k toPurge then res else ((k, state):res))
        []
        $ Map.map (\el -> DFAState 
        (if Set.member (a el) toPurge then someEl else (a el))
        (if Set.member (b el) toPurge then someEl else (b el))
        (end el)) someDFA)

minimizeDFA :: DFA -> DFA
minimizeDFA someDFA = 
    let someClasses = checkClasses someDFA Set.empty $ sortIntoClasses someDFA
    in foldr (\someSet res -> if (Set.size someSet) > 1 then purgeStates someSet res else res) someDFA someClasses