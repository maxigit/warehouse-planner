module WarehousePlanner.Rearrange.Types
where
import ClassyPrelude
import WarehousePlanner.Type
import WarehousePlanner.Slices

-- * Rearranging parameters
data ShiftStrategy = ShiftAll | StayInPlace deriving (Show, Eq)

data ForUnused = DeleteUnused | KeepUnused 
     deriving (Show, Eq)
 
data ForGrouping = Don'tGroup | GroupByContent | GroupBySelector
     deriving (Show, Eq)

-- * Filling shelve
data MakeDimension = MakeDimension 
                     { mdShelfBoxToDim :: Dimension -> Dimension -> Dimension -> Dimension -- ^ shelf box dimension to update
                     , mdDescription :: Text
                     } 
instance Show MakeDimension where show =  unpack .  mdDescription

mkDim0 :: MakeDimension
mkDim0 = MakeDimension (\_ _ _ -> mempty) "0" 

-- | Misc command to fill a shelf
data FillCommand s = FCBox (Box s) (Maybe Orientation)
                 | FCBoxWithPosition (Box s) Position
                 | FCSkip
                 | FCNewDepth
                 | FCNextColumn
                 | FCSetOrientation Orientation
                 | FCResetOrientation
                 | FCSetIgnoreDimension Bool
                 | FCSetOrientationStrategy PartitionMode OrientationStrategy MakeDimension
                 | FCClearNextPositions
                 | FCSetLastBox MakeDimension
                 | FCSetOffset MakeDimension
                 | FCUseCurrentBox -- marker to insert current box dimension
     deriving (Show)
     
-- | Internal state used to keep track of the filling state process
data FillState = FillState
               { fOffset :: Dimension
               , fLastBox_ :: Dimension -- ^ last orientated box
               , fMaxCorner :: Dimension
               , fLastOrientation :: Maybe Orientation
               -- , fNextPositions :: [Position] -- positions to use next in case of complex orientation strategy
               , fIgnoreDimension :: Bool -- ^ If true reuse the dimension of the lats box instead of the current one
               -- Usefull to force slightly bigger box or fit smaller box without altering the overall layout
               , fNextPositions :: Slices Double Position 
               , fLastOrientationStrategy :: Maybe (PartitionMode, OrientationStrategy, Dimension) -- ^ with initial offset
               }
               deriving Show

emptyFillState :: FillState
emptyFillState = FillState { fOffset = Dimension 0 0 0
                           , fLastBox_  = Dimension 0 0 0
                           , fMaxCorner = Dimension 0 0 0
                           , fLastOrientation = Nothing
                           , fIgnoreDimension = False
                           , fNextPositions = mempty
                           , fLastOrientationStrategy = Nothing
                           }
