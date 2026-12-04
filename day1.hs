module Main
    where
import System.IO (hSetBuffering, BufferMode (LineBuffering), stdin, isEOF)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Text.Read (readMaybe)
import Data.Maybe (mapMaybe)

main = do
    hSetBuffering stdin LineBuffering
    num_list <- getNumList

    let incidences = Set.toList (Set.fromList (countListItems num_list))
    print (show incidences)
    let first_best = listMax incidences
    let incidences_without_first_best = filter (/= first_best) incidences
    let second_best = listMax incidences_without_first_best
    let incidences_without_second_best = filter (/= second_best) incidences_without_first_best
    let third_best = listMax incidences_without_second_best
    putStrLn $ "best: " ++ show first_best ++ ". second best: " ++ show second_best ++ ". third best: " ++ show third_best
    let computedHash = fst first_best * fst second_best * fst third_best
    putStrLn $ "p1 Hash: " ++ show computedHash
    let first_worst = listMin incidences
    let incidences_without_first_worst = filter (/= first_worst) incidences
    let second_worst = listMin incidences_without_first_worst
    let incidences_without_second_worst = filter (/= second_worst) incidences_without_first_worst
    let third_worst = listMin incidences_without_second_worst
    putStrLn $ "worst: " ++ show first_worst ++ ". second worst: " ++ show second_worst ++ ". third worst: " ++ show third_worst
    let p2Hash = fst first_worst * fst second_worst * fst third_worst
    putStrLn $ "p2 Hash: " ++ show p2Hash

listMax [] = error "No elements fed to list max function"
listMax [item] = item
listMax (item : rest) =
    let best_remaining_element = listMax rest
        best_remaining_element_count = snd best_remaining_element
        current_list_element_count = snd item
        current_max = max best_remaining_element_count current_list_element_count
    in
        if current_max == current_list_element_count
            then item
            else best_remaining_element

listMin [] = error "No elements fed to list min function"
listMin [item] = item
listMin (item : rest) =
    let best_remaining_element = listMin rest
        best_remaining_element_count = snd best_remaining_element
        current_list_element_count = snd item
        current_min = min best_remaining_element_count current_list_element_count
    in
        if current_min == current_list_element_count
            then item
            else best_remaining_element

countListItems [] = []
countListItems [item] = [(item, 1)]
countListItems (item : rest) =
    (item, countItems item (item : rest)) : countListItems (filter (/= item) rest)

countItems item list =
    case list of
        [] -> 0
        head_item : rest ->
            if head_item == item
                then 1 + countItems item rest
                else countItems item rest

getNumList = fmap (mapMaybe readMaybe . lines) getInput
getInput = do
    ended <- isEOF
    if ended
        then return ""
        else do
            input <- getLine
            if input == ""
                then return ""
                else do
                    next_input <- getInput
                    return (input ++ "\n" ++ next_input)
