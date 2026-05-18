-- | ---------------------------------------------------------------------------
-- | Module      : Main
-- | 
-- | This is where everything comes together. Main initializes the application 
-- | with a starting State and acts as the bridge connecting your Model, View, 
-- | and Controller to the underlying graphics engine. 
-- | ---------------------------------------------------------------------------
module Main where

import Model
import View
import Controller
import ShapesGraphics
import System.IO
-- import Data.Char (isDigit, isPunctuation)

-- | You do not need to read/ edit/ understand this file
main :: IO ()
main = do
    hSetBuffering stdout NoBuffering
    render (modelToPicture initialModel)
    putStrLn "--- Haskell Shapes ---"
    putStrLn "Commands: 'c', 't', 'm', 'f', 'add', 'undo', 'clear', 'exit','1','2'"
    userLoop initialModel

userLoop:: Model -> IO()
userLoop m@(Model _ tool col fill) = do
    render (modelToPicture m)
    putStrLn $ "\nInstruction: " ++ toolToLabel tool
    putStrLn $ "[Tool: " ++ show tool ++ " | Colour: " ++ show col ++ " | Fill: " ++ show fill ++ "]"
    
    -- Logic: If a tool already has a point, or it's a Polygon, 
    -- we stay in 'drawing mode' and call handleAddStep directly.
    if isToolActive tool 
        then do
            updatedModel <- handleAddStep m
            userLoop updatedModel
        else do
            putStr "Command (c/t/f/m/undo/clear/exit/1/2) or 'add': "
            input <- getLine
            case input of
                "exit"  -> putStrLn "Goodbye!"
                "add"   -> do
                    updatedModel <- handleAddStep m
                    userLoop updatedModel
                _       -> userLoop (handleInput input m)

                
handleAddStep :: Model -> IO Model
handleAddStep m@(Model ss tool col fill) = case tool of
    PolygonTool pts -> do
        putStr "Enter point (x,y) or 'done': "
        inp <- getLine
        if inp == "done"
            then return (Model ((col, Polygon pts,fill) : ss) (PolygonTool []) col fill)
            else return (coordinateInput (readPointFromStr inp) m)
    _ -> do
        putStr "Enter point (x,y): "
        p <- readPoint
        return (coordinateInput p m)

-- | Reads a point and handles cleaning the string
readPoint :: IO Point
readPoint = do
    line <- getLine
    return (readPointFromStr line)

-- | Cleans input like "(1,2)" or "1,2" into "1 2" so it can be read
readPointFromStr :: String -> Point
readPointFromStr s = 
    let cleaned = map (\c -> if c `elem` "()," then ' ' else c) s
        parts = words cleaned
    in case parts of
        [x, y] -> (read x, read y)
        _      -> (0,0) -- Or handle error as needed
