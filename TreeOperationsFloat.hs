module Main where

-- Import necessary modules
import System.IO (hFlush, stdout)  -- For flushing output buffer to ensure prompts appear
import Text.Read (readMaybe)       -- For safely parsing strings to numbers

-- Define the Binary Search Tree (BST) data structure
-- A BST is either Empty or a Node with a value and left/right subtrees
-- The 'deriving' clause automatically implements Show and Eq for our data type
data BST a = Empty | Node a (BST a) (BST a) deriving (Show, Eq)

-- Modified to parse float values instead of integers
-- Converts a string like "1.5,2.0,3.7" to a list of floats [1.5,2.0,3.7]
-- Handles invalid inputs by skipping non-float values
parseNumbers :: String -> [Float]
parseNumbers input = 
    -- List comprehension: keep only successfully parsed floats
    -- 1. Split the input by commas
    -- 2. For each part, remove spaces and try to parse as Float
    -- 3. Keep only the successful parses (Just x)
    [x | Just x <- map (readMaybe . filter (/= ' ')) (splitBy ',' input)]
    where
        -- Helper function to split a string by a delimiter character
        -- Returns a list of substrings
        splitBy :: Char -> String -> [String]
        splitBy _ [] = []  -- Base case: empty string returns empty list
        splitBy delimiter str =
            -- Break the string at the first occurrence of the delimiter
            let (before, remainder) = break (== delimiter) str
            in before : case remainder of
                [] -> []  -- No more delimiters, return empty list
                (_:after) -> splitBy delimiter after  -- Skip delimiter and process rest

-- Insert an element into the Binary Search Tree
-- Maintains BST property: left subtree has smaller values, right subtree has larger values
insert :: Ord a => a -> BST a -> BST a
insert x Empty = Node x Empty Empty  -- Base case: insert into empty tree creates a new node
insert x (Node value left right)
    | x < value = Node value (insert x left) right    -- If x is smaller, insert into left subtree
    | x > value = Node value left (insert x right)    -- If x is larger, insert into right subtree
    | otherwise = Node value left right              -- If x equals value, keep tree unchanged (no duplicates)

-- Create a BST from a list of elements
-- Folds through the list, inserting each element into the tree
createBST :: Ord a => [a] -> BST a
createBST = foldl (flip insert) Empty  -- Start with Empty tree, insert each element
                                       -- 'flip' is used because foldl expects function arg order (acc, elem)

-- Preorder traversal: Root, Left, Right
-- Visits root node first, then left subtree, then right subtree
preorder :: BST a -> [a]
preorder Empty = []  -- Empty tree gives empty list
preorder (Node value left right) = [value] ++ preorder left ++ preorder right

-- Inorder traversal: Left, Root, Right
-- For a BST, this produces values in sorted order
inorder :: BST a -> [a]
inorder Empty = []  -- Empty tree gives empty list
inorder (Node value left right) = inorder left ++ [value] ++ inorder right

-- Postorder traversal: Left, Right, Root
-- Visits left subtree, then right subtree, then root node
postorder :: BST a -> [a]
postorder Empty = []  -- Empty tree gives empty list
postorder (Node value left right) = postorder left ++ postorder right ++ [value]

-- Breadth-First Search (Level-order) traversal
-- Visits nodes level by level, from top to bottom
bfs :: BST a -> [a]
bfs tree = bfsHelper [tree] []  -- Start with the root tree and empty result
    where
        -- Helper function that processes a queue of trees and builds the result
        -- Takes a queue of trees to process and the current result (in reverse order)
        bfsHelper :: [BST a] -> [a] -> [a]
        bfsHelper [] result = reverse result  -- When queue is empty, reverse result for correct order
        bfsHelper (Empty:rest) result = bfsHelper rest result  -- Skip empty trees
        bfsHelper ((Node value left right):rest) result =
            -- Process current node, add its value to result
            -- Add left and right subtrees to end of queue for later processing
            bfsHelper (rest ++ [left, right]) (value:result)

-- Test cases to verify parsing functionality with float values
test_parseNumbers :: Bool
test_parseNumbers = and
    [ parseNumbers "1.5,2.0,3.7" == [1.5,2.0,3.7]  -- Basic test case with decimals
    , parseNumbers "10.25,20.50,30.75" == [10.25,20.50,30.75]  -- Larger numbers with decimals
    , parseNumbers "5.0" == [5.0]  -- Single float number
    , parseNumbers "3.3,4.4,5.5,6.6,abc,8.8,9.9" == [3.3,4.4,5.5,6.6,8.8,9.9]  -- Handles non-float inputs
    , parseNumbers "1,2.5,3" == [1.0,2.5,3.0]  -- Mix of integers and decimals
    ]

-- Test cases for BST operations with float values
test_bst :: Bool
test_bst = and
    [ preorder testBST == [4.0,2.0,1.0,3.0,6.0,5.0,7.0]  -- Test preorder traversal
    , inorder testBST == [1.0,2.0,3.0,4.0,5.0,6.0,7.0]   -- Test inorder traversal (should be sorted)
    , postorder testBST == [1.0,3.0,2.0,5.0,7.0,6.0,4.0] -- Test postorder traversal
    ]
    where testBST = createBST [4.0,2.0,6.0,1.0,3.0,5.0,7.0]  -- Create a test tree with floats

-- Test cases for Breadth-First Search with float values
test_bfs :: Bool
test_bfs = and
    [ bfs testBST == [4.0,2.0,6.0,1.0,3.0,5.0,7.0]  -- Test BFS on balanced tree
    , bfs (createBST [1.1,2.2,3.3]) == [1.1,2.2,3.3]  -- Test BFS on right-skewed tree with decimals
    , bfs (createBST [3.5,1.5,2.5]) == [3.5,1.5,2.5]  -- Test BFS on another tree shape with decimals
    ]
    where testBST = createBST [4.0,2.0,6.0,1.0,3.0,5.0,7.0]  -- Create a test tree with floats

-- Utility function to prompt user for input
-- Ensures the prompt is displayed before waiting for input
prompt :: String -> IO String
prompt text = do
    putStr text  -- Display the prompt text
    hFlush stdout  -- Flush the output buffer to ensure prompt appears
    getLine  -- Wait for and return user input

-- Format a list of floats with 2 decimal places for display
formatFloatList :: [Float] -> String
formatFloatList = show . map (\x -> fromIntegral (round (x * 100)) / 100 :: Float)

-- Main function to run the program
main :: IO ()
main = do
    -- Display program header
    putStrLn "\n=== Tree Operations Program (Float Version) ==="
    putStrLn "Running all tests first..."
    
    -- Run predefined tests to ensure core functionality works
    putStrLn "\n--- Running Tests ---"
    putStrLn $ "Parse Numbers Test: " ++ show test_parseNumbers
    putStrLn $ "BST Operations Test: " ++ show test_bst
    putStrLn $ "BFS Test: " ++ show test_bfs

    -- Interactive part of the program - user input
    putStrLn "\n--- Part A: Input Processing ---"
    input <- prompt "Enter numbers separated by commas (e.g., 4.2,2.5,6.7,1.1,3.0,5.5,7.9): "
    
    -- Parse the input, handling potential non-float values
    let numbers = parseNumbers input
    putStrLn $ "Parsed numbers: " ++ formatFloatList numbers

    -- Create and process the BST from user input
    putStrLn "\n--- Part B: BST Operations ---"
    let bst = createBST numbers  -- Create BST from parsed numbers
    putStrLn $ "Preorder traversal:  " ++ formatFloatList (preorder bst)
    putStrLn $ "Inorder traversal:   " ++ formatFloatList (inorder bst)
    putStrLn $ "Postorder traversal: " ++ formatFloatList (postorder bst)

    -- Perform and display BFS traversal
    putStrLn "\n--- Part C: BFS Traversal ---"
    putStrLn $ "BFS traversal:       " ++ formatFloatList (bfs bst)


{-
Compilation and Running Instructions:

1. Save this file as TreeOperationsFloat.hs

2. Open terminal and navigate to the directory containing TreeOperationsFloat.hs

3. Compile the program:
   ghc -o treeopsfloat TreeOperationsFloat.hs

4. Run the program:
   ./treeopsfloat
   
 
Example Usage:
$ ghc -o treeopsfloat TreeOperationsFloat.hs
$ ./treeopsfloat

Sample Input:
4.2,2.5,6.7,1.1,3.3,5.5,7.9

Expected Output:
=== Tree Operations Program (Float Version) ===
[... rest of output ...]

Preorder traversal:  [4.2,2.5,1.1,3.3,6.7,5.5,7.9]
Inorder traversal:   [1.1,2.5,3.3,4.2,5.5,6.7,7.9]
Postorder traversal: [1.1,3.3,2.5,5.5,7.9,6.7,4.2]
BFS traversal:       [4.2,2.5,6.7,1.1,3.3,5.5,7.9]
-}