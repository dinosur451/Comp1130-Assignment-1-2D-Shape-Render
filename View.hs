-- | ---------------------------------------------------------------------------
-- | Module      : View
-- | 
-- | The View is responsible for taking the abstract data from your Model and 
-- | translating it into a visual format. In this assignment, it takes your 
-- | geometric Shapes and active State, and maps them into a Picture format 
-- | that the graphics engine can actually understand and render to the screen.
-- | ---------------------------------------------------------------------------
module View where

import ShapesGraphics
import Model
-- tasks are ordered for ease of reading not in order of assignment specification

-- | Render all the parts of a Model to a Picture for our custom SVG renderer.
modelToPicture :: Model -> Picture
modelToPicture (Model ss _ _ _) = SCombined [ colourShapesToPicture ss ]

-- | Task 1.2: Labels for Tools
toolToLabel :: Tool -> String
toolToLabel tool = case tool of
  LineTool _            -> "LineTool: enter start 'x y' then end 'x y'"
  PolygonTool _         -> "PolygonTool: Enter points 'x y' or 'done' when list is complete"
  RectangleTool _       -> "RectangleTool: enter corner 'x y' then opposite corner 'x y'"
  CircleTool _          -> "CircleTool: enter centre 'x y' then circumference 'x y'"
  TriangleTool _        -> "TriangleTool: enter hypotenuse 'x y' start and end points"
  RegularPentagonTool _ -> "RegularPentagonTool: enter the centre 'x y' and then vertex 'x y'"

-- | Task 2.5: Converts a list of shapes into a single Picture.
colourShapesToPicture :: [ColourShape] -> Picture
colourShapesToPicture [] = SEmpty
colourShapesToPicture colourShape = SCombined (filter (/= SEmpty) (reverse( map colourShapeToPicture colourShape)))
-- if it has an sEmpty in the s combined, need to remove?? use a filter?

-- | Task 2.4: Renders a single shape with its associated colour.
colourShapeToPicture :: ColourShape -> Picture
colourShapeToPicture (colourName, shape, fill) = shapeToPicture shape (colourNameToColour colourName) (fillToSolidStatus fill)


-- | Task 2.1: Map ColourName to Colour
colourNameToColour :: ColourName -> Colour
colourNameToColour x = case x of
  Black   -> "black"
  Red     -> "red"
  Orange  -> "orange"
  Yellow  -> "yellow"
  Green   -> "green"
  Blue    -> "blue"
  Violet  -> "violet"
  White   -> "white"

-- | Task 2.2: Map Model Fill to SolidStatus
fillToSolidStatus :: Fill -> SolidStatus 
fillToSolidStatus Solid = True 
fillToSolidStatus Hollow = False 

{-|
Doctests for shapeToPicture

>>> shapeToPicture (Line (0,0) (3,4)) "red" True
SLine (0.0,0.0) (3.0,4.0) "red" True

>>> shapeToPicture (Line (1,1) (1,1)) "red" True
SEmpty

>>> shapeToPicture (Polygon [(0,0),(1,0),(1,1)]) "blue" False
SPoly [(0.0,0.0),(1.0,0.0),(1.0,1.0)] "blue" False

>>> shapeToPicture (Polygon []) "blue" True
SEmpty

>>> shapeToPicture (Rectangle (0,0) (2,1)) "green" True
SPoly [(0.0,0.0),(2.0,0.0),(2.0,1.0),(0.0,1.0)] "green" True

>>> shapeToPicture (Rectangle (1,1) (1,1)) "green" True
SEmpty

>>> shapeToPicture (Circle (0,0) (3,4)) "black" False
SCircle 5.0 "black" False

>>> shapeToPicture (Circle (1,1) (1,1)) "black" True
SEmpty

>>> shapeToPicture (Triangle (0,0) (4,0)) "black" True
SPoly [(0.0,0.0),(4.0,0.0),(2.0,-2.0)] "black" True

>>> shapeToPicture (Triangle (4,0) (0,0)) "black" True
SPoly [(4.0,0.0),(0.0,0.0),(2.0,2.0)] "black" True

>>> shapeToPicture (Triangle (1,1) (1,1)) "black" True
SEmpty

>>> shapeToPicture (RegularPentagon (0,0) (1,0)) "purple" True
SPoly [(1.0,0.0),(0.30901699437494745,0.9510565162951535),(-0.8090169943749473,0.5877852522924732),(-0.8090169943749476,-0.587785252292473),(0.30901699437494723,-0.9510565162951536)] "purple" True
-}


--Didn't import from ShapesGraphics so code was duplicated
(~=) :: Double -> Double -> Bool
a ~= b = abs (a - b) < 0.001

ptEq :: Point -> Point -> Bool
ptEq (x1,y1) (x2,y2) = x1 ~= x2 && y1 ~= y2

-- | checks if the shape is valid (not all points the same)
isDegenerateShape :: Shape -> Bool
isDegenerateShape shape = case shape of
  Circle (cx,cy) (rx,ry)          -> ptEq (cx,cy) (rx,ry)
  Line (x1,y1) (x2,y2)            -> ptEq (x1,y1) (x2,y2)
  Polygon pts                     -> null pts || all (ptEq (head pts)) (tail pts) -- ^ empty list case to prevent error from head and tail func
  Rectangle (ax,ay) (bx,by)       -> ax ~= bx || ay ~= by -- ^ if they are in line in either axis then they arent opposite corners, hence not a valid rectangle input
  Triangle (ax,ay) (bx,by)        -> ptEq (ax,ay) (bx,by)
  RegularPentagon (cx,cy) (vx,vy) -> ptEq (cx,cy) (vx,vy)


-- | Task 2.3: Mapping the shapes to pictures
shapeToPicture :: Shape -> Colour -> SolidStatus -> Picture
shapeToPicture shape colour solid 
  | isDegenerateShape shape = SEmpty -- ^ stops creation of invisible shapes
  | otherwise = case shape of
    Circle (cx,cy) (rx,ry)          -> STransformed (Translation cx cy) (SCircle (sqrt((rx-cx)**2 + (ry-cy)**2)) colour solid)  -- need to also transform it to new position
    Line a b                        -> SLine a b colour solid
    Polygon pts                     -> SPoly pts colour solid 
    Rectangle (ax,ay) (bx,by)       -> SPoly [(ax,ay),(bx,ay),(bx,by),(ax,by)] colour solid 
    Triangle (ax,ay) (bx,by)        -> SPoly [(ax,ay),(bx,by),(vx,vy)] colour solid 
      where 
        vx = ((ax+bx)/2) + ((by-ay)/2)
        vy = ((ay+by)/2) - ((bx-ax)/2)
    RegularPentagon (cx,cy) (vx,vy) -> SPoly (map regularPentagonPoints [0..4]) colour solid 
      where
        regularPentagonPoints :: Int -> (Double,Double) 
        regularPentagonPoints n = (x,y)
          where 
            angle = fromIntegral n * (2 * pi / 5)
            dx = vx-cx
            dy = vy-cy
            x = dx*cos(angle) - dy*sin(angle) + cx
            y = dx*sin(angle) + dy*cos(angle) + cy
          


