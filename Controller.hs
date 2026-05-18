-- | ---------------------------------------------------------------------------
-- | Module      : Controller
-- | 
-- | This module handles all the logic for user interaction. For instance when a user 
-- | presses a key (like 'c' to change colors) or inputs coordinates, the 
-- | Controller intercepts that event, looks at the *current* State, and 
-- | calculates what the *new* State should be. 
-- | ---------------------------------------------------------------------------
module Controller where

import Model
import ShapesGraphics
import View

-- Task 1.1: Cycle Colours 
nextColourIs :: ColourName -> ColourName
nextColourIs colour = case colour of
    Black   -> Red 
    Red     -> Orange
    Orange  -> Yellow 
    Yellow  -> Green
    Green   -> Blue 
    Blue    -> Violet 
    Violet  -> White 
    White   -> Black 

-- Task 1.3: Cycle Tools 
nextToolIs :: Tool -> Tool
nextToolIs tool = case tool of
  -- Tools not in user -> cycle to nextColourIs
  LineTool Nothing            -> PolygonTool []
  PolygonTool []              -> RectangleTool Nothing
  RectangleTool Nothing       -> CircleTool Nothing 
  CircleTool Nothing          -> TriangleTool Nothing
  TriangleTool Nothing        -> RegularPentagonTool Nothing
  RegularPentagonTool Nothing -> LineTool Nothing 
  -- tool in use -> remain the same
  _ -> tool 

-- Task 1.4: Toggle Fill
nextFill :: Fill -> Fill
nextFill Hollow = Solid
nextFill Solid = Hollow

-- Task 1.5: Check if a Tool is active 
isToolActive :: Tool -> Bool
isToolActive (LineTool Nothing)             = False
isToolActive (PolygonTool [])               = False
isToolActive (RectangleTool Nothing)        = False
isToolActive (CircleTool Nothing)           = False
isToolActive (TriangleTool Nothing)         = False
isToolActive (RegularPentagonTool Nothing)  = False
isToolActive _                              = True



isValidColourShape :: ColourShape -> Bool
isValidColourShape (_, shape, _) = not (isDegenerateShape shape)

addIfValid :: ColourShape -> [ColourShape] -> [ColourShape]
addIfValid cs shapes
  | isValidColourShape cs = cs : shapes
  | otherwise = shapes

-- Task 3.2: Handle coordinate inputs to update the Model
coordinateInput :: Point -> Model -> Model
coordinateInput (x,y) (Model colourShapes tool colourName fill) = case tool of
    PolygonTool pts               ->  Model colourShapes (PolygonTool (pts ++ [(x,y)])) colourName fill
    -- polygon acts different to other tools, so duplicate points, aslong as they arent all the same have no impact on results. 
    -- didn't know how not to add the polygon if its degenerate because of recursive implementation, so applyToRecent and gTwoRecent check
    _ ->  case isToolActive tool of
      False ->  case tool of
        LineTool Nothing            ->  Model colourShapes (LineTool (Just (x,y))) colourName fill
        CircleTool Nothing          ->  Model colourShapes (CircleTool (Just (x,y))) colourName fill
        TriangleTool Nothing        ->  Model colourShapes (TriangleTool (Just(x,y))) colourName fill
        RectangleTool Nothing       ->  Model colourShapes (RectangleTool (Just(x,y))) colourName fill
        RegularPentagonTool Nothing ->  Model colourShapes (RegularPentagonTool (Just (x,y))) colourName fill
        _                           -> Model colourShapes tool colourName fill 
      
      True  -> case tool of
        -- add to valid only adds the shape if its non degenerate
        LineTool (Just a)             ->  Model (addIfValid (colourName,Line a (x,y),fill) colourShapes) (LineTool Nothing) colourName fill
        CircleTool (Just c)           ->  Model (addIfValid (colourName,Circle c (x,y),fill) colourShapes) (CircleTool Nothing) colourName fill
        TriangleTool (Just a)         ->  Model (addIfValid (colourName,Triangle a (x,y),fill) colourShapes) (TriangleTool Nothing) colourName fill
        RectangleTool (Just a)        ->  Model (addIfValid (colourName,Rectangle a (x,y),fill) colourShapes) (RectangleTool Nothing) colourName fill
        RegularPentagonTool (Just a)  ->  Model (addIfValid (colourName,RegularPentagon a (x,y),fill) colourShapes) (RegularPentagonTool Nothing) colourName fill
        _                            -> Model colourShapes tool colourName fill 

-- | generalised function for the shapes that allows the lambda functions to be easily applied to all shape cases
mapShape :: (Point -> Point) -> Shape -> Shape
mapShape f shape = case shape of
  Circle (cx,cy) (rx,ry)          -> Circle (f (cx,cy)) (f (rx,ry))
  Line (x1,y1) (x2,y2)            -> Line (f (x1,y1)) (f (x2,y2))
  Polygon pts                     -> Polygon (map f pts)
  Rectangle (ax,ay) (bx,by)       -> Rectangle (f (ax,ay)) (f (bx,by))
  Triangle (ax,ay) (bx,by)        -> Triangle (f (ax,ay)) (f (bx,by))
  RegularPentagon (cx,cy) (vx,vy) -> RegularPentagon (f (cx,cy)) (f (vx,vy))

mirrorYShape :: ColourShape -> ColourShape
mirrorYShape (cn, shape, fill) = (cn, mapShape (\(x,y)->(x,-y)) shape, fill)

mirrorXShape  :: ColourShape -> ColourShape
mirrorXShape (cn, shape, fill)  = (cn, mapShape (\(x,y)->(-x,y)) shape, fill)

applyToRecent :: (ColourShape -> ColourShape) -> [ColourShape] -> [ColourShape]
applyToRecent f shapes = case shapes of
  -- most recent shape is the head, so only applying function to the head
  [] -> []
  (x:xs) -> case f x of
    cs | isValidColourShape cs -> cs: xs
       | otherwise -> xs

-- | applies to diagonal offset to two most recent existing shapes 
gTwoRecent :: [ColourShape] -> [ColourShape]
gTwoRecent shapes = case filter isValidColourShape shapes of  
  [] -> []
  [x] -> offsetShape x : shapes
  (x:y:_) -> offsetShape x : offsetShape y : shapes 
  where 
    offsetShape :: ColourShape -> ColourShape
    offsetShape (cn, shape, fill) = (cn, mapShape (\(x,y) -> (x+0.5, y+0.5)) shape, fill)


-- Task 3.1: Handle keyboard inputs to update the Model accordingly
handleInput :: String -> Model -> Model
handleInput str (Model colourShapes tool colourname fill) = case str of
  "t"         -> Model colourShapes (nextToolIs tool) colourname fill
  "c"         -> Model colourShapes tool (nextColourIs colourname) fill
  "f"         -> Model colourShapes tool colourname (nextFill fill)
  "undo"      -> case colourShapes of
    []     -> Model [] tool colourname fill
    (_:xs) -> Model xs tool colourname fill
  "clear"     -> Model [] tool colourname fill
  "m"         -> Model (mysteryImage ++ colourShapes) tool colourname fill
  "1"         -> Model (solarSystem ++ colourShapes) tool colourname fill   -- ^ new shapes added to the front of colour shape?
  "2"         -> Model (cityscape ++ colourShapes) tool colourname fill
  "3"         -> Model (ducky ++ colourShapes) tool colourname fill
  "4"         -> Model (testImage ++ colourShapes) tool colourname fill
  "mirror_y"  -> Model (map mirrorYShape colourShapes) tool colourname fill --(x,y) -> (x,-y)
  "mirror_x"  -> Model (map mirrorXShape colourShapes) tool colourname fill  --(x,y) -> (-x,y)
  "move_up"   -> Model (applyToRecent (\(cn, shape, shapeFill) -> (cn, mapShape (\(x,y) -> (x,y+1)) shape, shapeFill)) colourShapes) tool colourname fill
  "move_down" -> Model (applyToRecent (\(cn, shape, shapeFill) -> (cn, mapShape (\(x,y) -> (x,y-1)) shape, shapeFill)) colourShapes) tool colourname fill
  "move_left" -> Model (applyToRecent (\(cn, shape, shapeFill) -> (cn, mapShape (\(x,y) -> (x-1,y)) shape, shapeFill)) colourShapes) tool colourname fill
  "move_right" -> Model (applyToRecent (\(cn, shape, shapeFill) -> (cn, mapShape (\(x,y) -> (x+1,y)) shape, shapeFill)) colourShapes) tool colourname fill
  "g"         -> Model (gTwoRecent colourShapes) tool colourname fill
  _           -> Model colourShapes tool colourname fill  -- ^ if unrecognised input then no change



-- type ColourShape = (ColourName, Shape, Fill)

-- -- | Datatype combining all the state information
-- data Model = Model [ColourShape] Tool ColourName Fill
--   deriving (Show)

-- data Shape
--   = Line Point Point -- ^ Start and end coordinates
--   | Polygon [Point] -- ^ List of vertices
--   | Rectangle Point Point -- ^ Coordinates of opposite corners
--   | Circle Point Point -- ^ Centre point, then point on the circumference
--   | Triangle Point Point -- ^ Two points defining hypotenuse of a right angle isosceles triangle
--   | RegularPentagon Point Point -- ^ Two points denoting the centre and the location of a vertex of the pentagon
--   deriving (Show,Eq)



