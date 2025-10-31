import SRSfuncs
import NewSRS
import OriginalSRS
import Invariants

import System.Random (randomRIO)

main :: IO () 
main = do
    seed <- randomRIO (0, 10000) :: IO Int

    putStrLn $ show seed

    rres1 <- fuzzTesting seed 100 origSRS newSRS reversedNewSRS 
    rres2 <- fuzzTesting seed 100 newSRS origSRS reversedOrigSRS 


    res1 <- metaTest seed 100 newSRS invariants
         
    if res1
        then putStrLn "Meta testing succeded"
        else putStrLn "Meta testing went wrong"
    if (&&) rres1 rres2
        then putStrLn "Fuzz testing succeded"
        else putStrLn "Fuzz testing went wrong"
