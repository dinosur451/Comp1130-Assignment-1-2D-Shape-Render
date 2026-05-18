-- | ---------------------------------------------------------------------------
-- | Module      : Model
-- | 
-- | This module defines the fundamental data structures of your application. 
-- | ---------------------------------------------------------------------------
module Model where

import ShapesGraphics

-- | Basic shapes as defined in the assignment spec
data Shape
  = Line Point Point -- ^ Start and end coordinates
  | Polygon [Point] -- ^ List of vertices
  | Rectangle Point Point -- ^ Coordinates of opposite corners
  | Circle Point Point -- ^ Centre point, then point on the circumference
  | Triangle Point Point -- ^ Two points defining hypotenuse of a right angle isosceles triangle
  | RegularPentagon Point Point -- ^ Two points denoting the centre and the location of a vertex of the pentagon
  deriving (Show,Eq)


-- | Colour data type
data ColourName = Black
  | Red
  | Orange
  | Yellow
  | Green
  | Blue
  | Violet
  | White
  deriving (Eq, Show)

-- | Fill denotes the whether its coloured in
data Fill = Solid | Hollow 
  deriving (Eq, Show)

-- | Every finished shape is a Colour, a Shape and a Fill
type ColourShape = (ColourName, Shape, Fill)

-- | Datatype combining all the state information
data Model = Model [ColourShape] Tool ColourName Fill
  deriving (Show)

-- | Data type for storing partial information
data Tool
  = LineTool (Maybe Point)
  | PolygonTool [Point]
  | RectangleTool (Maybe Point)
  | CircleTool (Maybe Point)
  | TriangleTool (Maybe Point)
  | RegularPentagonTool (Maybe Point)
  deriving (Eq, Show)

-- | The starting state of the program
initialModel :: Model
initialModel = Model [] (LineTool Nothing) Black Solid

-- | -----------------------------------------------------------------------------
-- | Images 
-- | -----------------------------------------------------------------------------
-- | Image definitions with background elements as the final list items

testImage :: [ColourShape]
testImage = [] 

mysteryImage :: [ColourShape]
mysteryImage =
  [ (Black,  Circle (1.2, -2) (1.2, -1.8), Solid) 
  , (Black,  Circle (-1.2, -2) (-1.2, -1.8), Solid) 
  , (Black,  Polygon [(0, -5), (-0.4, -4.6), (0.4, -4.6)], Solid) 
  , (Yellow, Circle (0, -4.5) (0, -6), Solid) 
  , (Orange, Circle (0, -3) (0, 0.5), Solid) 
  , (Orange, Rectangle (5.5, -14.5) (9, -13), Solid) 
  , (Orange, Rectangle (7.5, -13) (9, -9), Solid) 
  , (Orange, Rectangle (-1, -14.5) (2, -13), Solid) 
  , (Orange, Rectangle (1, -13) (2, -9), Solid) 
  , (Orange, Rectangle (0, -9) (10, -3), Solid) 
  , (Orange, Polygon [(7, -4), (13, -1), (11, -5)], Solid) 
  , (Black,  Polygon [(1.5, -0.5), (0.5, 1.5), (2.5, 2)], Solid) 
  , (Black,  Polygon [(-1.5, -0.5), (-0.5, 1.5), (-2.5, 2)], Solid) 
  , (Green,  RegularPentagon (-14, -3) (-14, 0), Solid) 
  , (Black,  Rectangle (-15, -10) (-13, -5), Solid) 
  , (Green,  Polygon [(-20,-20), (-20,-10), (-18,-8), (-16,-10), (-14,-8), 
                      (-12,-10), (-10,-8), (-8,-10), (20,-10), (20,-20)], Solid) 
  , (Yellow, Circle (15, 15) (15, 18.5), Solid) 
  , (Blue,   Rectangle (-20, -20) (20, 20), Solid) 
  ]

solarSystem :: [ColourShape]
solarSystem =
  [ (White,   Circle (-10, -15) (-9.9, -15), Hollow) 
  , (White,   Circle (18, -12) (18.1, -12), Hollow) 
  , (White,   Circle (5, 15) (5.1, 15), Hollow) 
  , (White,   Circle (-15, 10) (-14.9, 10), Hollow) 
  , (Blue,    Circle (13, 0) (14.2, 0), Solid) 
  , (Blue,    Circle (9, 0) (10.2, 0), Solid) 
  , (White,   Circle (4, 0) (7, 0), Hollow) 
  , (Yellow,  Circle (4, 0) (6, 0), Solid) 
  , (Orange,  Circle (-2, 0) (0.5, 0), Solid) 
  , (Red,     Circle (-6, 0) (-5.7, 0), Solid) 
  , (Blue,    Circle (-8, 0) (-7.4, 0), Solid) 
  , (Yellow,  Circle (-10, 0) (-9.4, 0), Solid) 
  , (Orange,  Circle (-12, 0) (-11.7, 0), Solid) 
  , (Yellow,  Circle (-20, 0) (-14, 0), Solid) 
  , (Black,   Rectangle (-20, -20) (20, 20), Solid) 
  ]

cityscape :: [ColourShape]
cityscape =
  [ (Yellow, Rectangle (-20, -16) (20, -15.5), Solid) 
  , (Orange, RegularPentagon (-17.9, -5) (-17.9, -3), Solid) 
  , (Black,  Rectangle (-18, -10) (-17.8, -7), Solid) 
  , (Red,    RegularPentagon (-13.9, -5) (-13.9, -3), Solid)
  , (Black,  Rectangle (-14, -10) (-13.8, -7), Solid)
  , (Orange, RegularPentagon (-8.9, -5) (-8.9, -3), Solid)
  , (Black,  Rectangle (-9, -10) (-8.8, -7), Solid)
  , (Red,    RegularPentagon (5.1, -5) (5.1, -3), Solid)
  , (Black,  Rectangle (5, -10) (5.2, -7), Solid)
  , (Orange, RegularPentagon (15.1, -5) (15.1, -3), Solid)
  , (Black,  Rectangle (15, -10) (15.2, -7), Solid)
  , (Red,    RegularPentagon (18.1, -5) (18.1, -3), Solid)
  , (Black,  Rectangle (18, -10) (18.2, -7), Solid)
  , (Yellow, Rectangle (-10.5, 3) (-9.7, 4), Solid) 
  , (Yellow, Rectangle (-10.5, 1) (-9.7, 2), Solid) 
  , (Yellow, Rectangle (-10.5, -2) (-9.7, -1), Solid) 
  , (Yellow, Rectangle (-10.5, -5) (-9.7, -4), Solid) 
  , (Yellow, Rectangle (-10.5, -8) (-9.7, -7), Solid)
  , (Yellow, Rectangle (-9.2, 3) (-8.4, 4), Solid)
  , (Yellow, Rectangle (-9.2, 1) (-8.4, 2), Solid)
  , (Yellow, Rectangle (-9.2, -2) (-8.4, -1), Solid)
  , (Yellow, Rectangle (-9.2, -5) (-8.4, -4), Solid)
  , (Yellow, Rectangle (-9.2, -8) (-8.4, -7), Solid)
  , (Yellow, Rectangle (-7.9, 3) (-7.1, 4), Solid)
  , (Yellow, Rectangle (-7.9, 1) (-7.1, 2), Solid)
  , (Yellow, Rectangle (-7.9, -2) (-7.1, -1), Solid)
  , (Yellow, Rectangle (-7.9, -5) (-7.1, -4), Solid)
  , (Yellow, Rectangle (-7.9, -8) (-7.1, -7), Solid)
  , (White,  Rectangle (-5.5, 0) (-4.5, 0.5), Solid)
  , (White,  Rectangle (-5.5, -2) (-4.5, -1.5), Solid)
  , (White,  Rectangle (-5.5, -4) (-4.5, -3.5), Solid)
  , (White,  Rectangle (-5.5, -6) (-4.5, -5.5), Solid)
  , (White,  Rectangle (-5.5, -8) (-4.5, -7.5), Solid)
  , (Yellow, Rectangle (0, 8) (1, 9), Solid)
  , (Yellow, Rectangle (0, 5) (1, 6), Solid)
  , (Yellow, Rectangle (0, 2) (1, 3), Solid)
  , (Yellow, Rectangle (0, -2) (1, -1), Solid)
  , (Yellow, Rectangle (0, -5) (1, -4), Solid)
  , (Yellow, Rectangle (0, -8) (1, -7), Solid)
  , (Yellow, Rectangle (2, 8) (3, 9), Solid)
  , (Yellow, Rectangle (2, 5) (3, 6), Solid)
  , (Yellow, Rectangle (2, 2) (3, 3), Solid)
  , (Yellow, Rectangle (2, -2) (3, -1), Solid)
  , (Yellow, Rectangle (2, -5) (3, -4), Solid)
  , (Yellow, Rectangle (2, -8) (3, -7), Solid)
  , (Red,    Circle (12, 18) (12, 18.2), Solid) 
  , (Black,  Rectangle (11.9, 12) (12.1, 18), Solid) 
  , (Black,  Circle (12, 10) (13.5, 10), Solid) 
  , (Black,  Circle (12, 8) (14, 8), Solid) 
  , (Black,  Rectangle (11.5, -10) (12.5, 12), Solid) 
  , (Black,  Rectangle (6, -10) (11, -1), Solid) 
  , (Black,  Rectangle (-1, -10) (4, 12), Solid) 
  , (White,  Rectangle (-11, 5) (-7, 5.5), Solid) 
  , (Black,  Rectangle (-11, -10) (-7, 5), Solid) 
  , (Black,  Rectangle (-6, -10) (-4, 2), Solid)  
  , (Violet, Rectangle (-2.9, 12) (1, 14), Solid) 
  , (Black,  Rectangle (-3.1, 8) (-2.9, 14), Solid) 
  , (Black,  Polygon [(-5, -10), (-3, 8), (-1, -10)], Hollow) 
  , (Green,  Rectangle (-20, -20) (20, -10), Solid) 
  , (Yellow, Circle (-15, 15) (-12, 15), Solid) 
  , (Blue,   Rectangle (-20, -20) (20, 20), Solid) 
  ]

ducky :: [ColourShape]
ducky =
  [ (Orange,   Polygon [(2, -5), (0, -8), (4, -8)], Solid) 
  , (Orange,   Polygon [(-2, -5), (-4, -8), (0, -8)], Solid) 
  , (Orange,   Polygon [(-8, 6), (-12, 5), (-8, 4)], Solid) 
  , (Black,    Circle (-5.5, 7.5) (-5.5, 8), Solid) 
  , (White,    Rectangle (-6, 0) (-2, 6), Solid) 
  , (White,    Circle (-4, 6) (-4, 10), Solid) 
  , (White,    Circle (0, -1) (3, -1), Hollow) 
  , (White,    Polygon [(4, 2), (10, 6), (6, 0)], Solid) 
  , (White,    Circle (0, 0) (6, 0), Solid) 
  , (White,    Circle (5, -12) (8, -12), Hollow) 
  , (White,    Circle (-10, -8) (-8, -8), Hollow) 
  , (Blue,     Rectangle (-20, -20) (20, -5), Solid) 
  , (Violet,   Rectangle (-20, -20) (20, 20), Solid) 
  ]

