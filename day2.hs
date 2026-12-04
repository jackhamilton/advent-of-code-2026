import Data.Foldable (maximumBy)
import Data.List
import Data.Ord (comparing)
import Data.Set qualified as Set

waypointList :: [Char]
waypointList = cycle "roygbv"

greedyHighestDistanceArrangement [] waypointList = 0
greedyHighestDistanceArrangement program currentWaypointList =
    let bestInstruction = highestDistanceInstruction program currentWaypointList
        remainingProgram = program \\ [bestInstruction]
        distanceGainedByBestInstruction = instructionDistance currentWaypointList bestInstruction
        waypointsAfterBestInstruction  = waypointsAfterInstruction currentWaypointList bestInstruction
     in distanceGainedByBestInstruction + greedyHighestDistanceArrangement remainingProgram waypointsAfterBestInstruction

highestDistanceInstruction program currentWaypointList =
    let programInstructionOptions = Set.fromList program
     in maximumBy (comparing (instructionDistance currentWaypointList)) programInstructionOptions

instructionDistance :: [Char] -> Char -> Int
instructionDistance currentWaypoints instruction =
    fst (distanceToNextInstanceInList currentWaypoints instruction 0)

waypointsAfterInstruction :: [Char] -> Char -> [Char]
waypointsAfterInstruction currentWaypoints instruction =
    snd (distanceToNextInstanceInList currentWaypoints instruction 0)

programDistance :: [Char] -> [Char] -> Int
programDistance program currentWaypointList =
    case program of
        [] -> 0
        (ch : rest) ->
            let (distance, remainingWaypoints) = distanceToNextInstanceInList currentWaypointList ch 0
             in distance + programDistance rest remainingWaypoints

-- This is here because of the 'next' stipulation - e.g. if this is the first character we've parsed, we need to skip it if it's equal
-- because that's the current character not the next instance of the same character at time of execution
distanceToNextInstanceInList :: [Char] -> Char -> Int -> (Int, [Char])
distanceToNextInstanceInList list ch currentDistance =
    case list of
        [] -> error "List is unexpectedly empty"
        (lead : rest) -> distanceToCharacterInList rest ch (currentDistance + 1)

distanceToCharacterInList :: [Char] -> Char -> Int -> (Int, [Char])
distanceToCharacterInList list ch currentDistance =
    case list of
        [] -> error "List is unexpectedly empty"
        (lead : rest) ->
            if lead == ch
                then (currentDistance, lead : rest)
                else distanceToCharacterInList rest ch (currentDistance + 1)
