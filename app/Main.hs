module Main where

import Brick.AttrMap
import Brick.Main
import Brick.Types
import Brick.Widgets.Core
import Graphics.Vty
import Lens.Micro

-- hoz types

-- type Name = Int -- Names

type Atom = String -- Atoms

data Feature = FeatInt Integer | FeatAtom Atom
  deriving (Eq, Ord, Show)

-- type RecVal = (Atom, [(Feature, SLoc)]) -- Record values (label, feats/vals)
--
-- type SLoc = Int -- Store locations
--
-- data SVal
--   = SUnbound -- Unbound
--   | SInt Integer -- Integer value
--   | SFloat Float -- Floating-point value
--   | SRec RecVal -- Record value
--
-- type SAS = [([SLoc], SVal)] -- Single-assignment store

-- GUI types

type VFeature = Feature

data VRecVal = VRecVal
  { _expanded :: Bool,
    _label :: Atom,
    _features :: [(VFeature, ViewSVal)]
  }
  deriving (Show, Eq)

expanded :: Lens' VRecVal Bool
expanded = lens _expanded (\recVal newExpanded -> recVal {_expanded = newExpanded})

label :: Lens' VRecVal Atom
label = lens _label (\recVal newLabel -> recVal {_label = newLabel})

features :: Lens' VRecVal [(VFeature, ViewSVal)]
features = lens _features (\recVal newFeatures -> recVal {_features = newFeatures})

data ViewSVal
  = SVUnbound
  | SVInt Integer
  | SVFloat Float
  | SVRec VRecVal
  deriving (Show, Eq)

type ResourceName = String

data TuiState = TuiState
  { _viewData :: ViewSVal
  }
  deriving (Show, Eq)

viewData :: Lens' TuiState ViewSVal
viewData = lens _viewData (\tuiState newViewData -> tuiState {_viewData = newViewData})

tuiApp :: App TuiState e ResourceName
tuiApp =
  App
    { appDraw = drawTui,
      appChooseCursor = showFirstCursor,
      appHandleEvent = handleTuiEvent,
      appStartEvent = return (),
      appAttrMap = const $ attrMap defAttr []
    }

buildInitialState :: IO TuiState
buildInitialState =
  return
    TuiState
      { _viewData =
          SVRec
            VRecVal
              { _expanded = True,
                _label = "cons",
                _features = [(FeatAtom "val", SVInt 1), (FeatAtom "next", SVRec VRecVal {_expanded = False, _label = "nil", _features = []})]
              }
      }

drawTui :: TuiState -> [Widget ResourceName]
drawTui s = [drawViewData $ s ^. viewData]

drawViewData :: ViewSVal -> Widget ResourceName
drawViewData SVUnbound = str "_"
drawViewData (SVInt n) = drawInt n
drawViewData (SVFloat f) = drawFloat f
drawViewData (SVRec r) = drawRecord r

-- this is a separate function to make attributes easier to manage
drawInt :: Integer -> Widget ResourceName
drawInt n = str $ show n

drawFloat :: Float -> Widget ResourceName
drawFloat f = str $ show f

drawRecord :: VRecVal -> Widget ResourceName
drawRecord r =
  if r ^. expanded
    then
      vBox $ drawAtom (r ^. label) : drawFeatures (r ^. features)
    else
      drawAtom $ r ^. label

drawAtom :: Atom -> Widget ResourceName
drawAtom = str

drawFeatures :: [(VFeature, ViewSVal)] -> [Widget ResourceName]
drawFeatures fs = aux fs []
  where
    aux [] acc = acc
    aux ((FeatInt n, v) : fs) acc =
      let l = drawInt n
          v' = drawViewData v
       in aux fs (hBox [l, str ": ", v'] : acc)
    aux ((FeatAtom a, v) : fs) acc =
      let l = drawAtom a
          v' = drawViewData v
       in aux fs (hBox [l, str ": ", v'] : acc)

handleTuiEvent :: BrickEvent n e -> EventM n TuiState ()
handleTuiEvent (VtyEvent (EvKey (KChar 'q') [])) = halt
handleTuiEvent (VtyEvent (EvKey KDown [])) = modify $ setExpanded True
handleTuiEvent (VtyEvent (EvKey KUp [])) = modify $ setExpanded False
handleTuiEvent _ = continueWithoutRedraw

setExpanded :: Bool -> TuiState -> TuiState
setExpanded b s@(TuiState {_viewData = SVRec r}) = s {_viewData = SVRec (set expanded b r)}
setExpanded _ s = s

main :: IO ()
main = do
  initialState <- buildInitialState
  endState <- defaultMain tuiApp initialState
  print endState
