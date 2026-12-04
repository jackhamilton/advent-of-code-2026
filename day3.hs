import Distribution.Simple.Utils
import Data.List.Split
import GHC.IO (evaluate)
import Data.Set (Set)
import qualified Data.Set as Set

data Coordinate = Coordinate {
    x :: Int,
    y :: Int
} deriving (Eq, Ord)

data Subsquare = Subsquare {
    topLeftCorner :: Coordinate,
    edge_length :: Int
} deriving (Eq, Ord)

main = do
    input <- getContents
    _ <- evaluate (length input)
    let splitInput = splitOn "\n" input
    let firstLineSize = maybe 0 length (safeHead splitInput)
    putStrLn $ "length of first line: " ++ show firstLineSize
    let reducedInput = filter (\i -> length i == firstLineSize) splitInput
    putStrLn $ "Squares: " ++ show (allSquaresInGrid reducedInput)

allSquaresInGrid :: [[Char]] -> Int
allSquaresInGrid grid =
    let uniqueSubsquares = enumerateUniqueSubsquares (length grid)
        subsquares = map (unwrapSubsquare grid) (Set.toList uniqueSubsquares)
    in sum (map squareCount subsquares)

unwrapSubsquare :: [[Char]] -> Subsquare -> [[Char]]
unwrapSubsquare source Subsquare { topLeftCorner = Coordinate { x, y }, edge_length } =
    let droppedY = drop y source
        droppedX = map (drop x) droppedY
        limitedY = take edge_length droppedX
        limitedX = map (take edge_length ) limitedY
    in limitedX

enumerateUniqueSubsquares :: Int -> Set Subsquare
enumerateUniqueSubsquares 0 = Set.empty
enumerateUniqueSubsquares 1 = Set.empty
enumerateUniqueSubsquares square_edge_length =
    let valid_subsquare_edge_lengths = [2 .. square_edge_length]
    in Set.unions (map (subsquaresForEdgeLength square_edge_length) valid_subsquare_edge_lengths)

subsquaresForEdgeLength :: Int -> Int -> Set Subsquare
subsquaresForEdgeLength square_edge_length edge_length =
    let xs = [0 .. square_edge_length - edge_length]
        ys = xs
    in Set.fromList [Subsquare { topLeftCorner = Coordinate { x = x, y = y }, edge_length = edge_length } | x <- xs, y <- ys]

squareCount :: [[Char]] -> Int
squareCount grid =
    if isSquare grid
        then 1
        else 0

isSquare :: [[Char]] -> Bool
isSquare (lead : rest@(_ : _)) =
    let end = last rest
    in (isRowSquare lead && isRowSquare end) && (length lead == length (lead : rest))
isSquare _ = False

isRowSquare :: [Char] -> Bool
isRowSquare ('#' : rest@(_ : _)) =
    last rest == '#'
isRowSquare _ = False


-- part 2
-- doing part 2 would require deriving squares from point based search based on the anchors, which I /could/ do if I had more time, but I really need to get some work done
-- initial approach was to rotate the input and perform search over all potential theta rotations of the input matrix, but that won't work because
-- the kind of matrix rotation in the problem isn't clearly defined geometrically - we'd need a way to map arbitrary float coordinates back into a
-- flattened matrix, or rotation would need to mean 'just shift each element around on its ring one', but example 2 shows that's not the case
-- and we don't have a good flattening function. might be able to derive one but it'd take forever lol
