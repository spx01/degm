-- | The acceptance slice: piece dragging with snap preview, driving an
-- animation, rendered from probes.  (IQ Puzzler Pro editor, headless.)
--
-- The sheet:
--
-- >  mouse ──▶ pieceDrag ──dragPos──▶ snap ──preview──▶ cue   (eq-cutoff wire)
-- >              │  ▲ │     └──────────▶ anim.target (latched)
-- >              │  │ └─released──────▶ snap.drop
-- >              │  └───landed────────── snap
-- >              │─lift/place─▶ board ──view──▶ snap.board  (eq-cutoff, a cycle)
-- >              └─home──▶ anim.target (latched)
-- >  tick(dt) ──▶ anim ──pos──▶ (probe)
--
-- Cycles here (pieceDrag⇄snap, snap⇄board) are ordinary connect calls; they
-- converge, and the board⇄snap loop even carries a cutoff wire.  Time enters
-- as data on the tick pin, which is what makes the animation replayable.
module Examples.DragSlice (
  -- * Domain
  V2 (..),
  Cell,
  Mouse (..),
  pieceShape,
  boardW,
  boardH,
  origin0,
  blocked0,
  cellsAt,
  worldPos,

  -- * The machine
  Editor (..),
  editor,
  editorMachine,

  -- * Rendering (a pure function of quiescent probe state)
  Frame (..),
  readFrame,
  renderFrame,
) where

import Data.Foldable (for_)
import Data.Functor.Identity (Identity)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as St

import DEGM.V2

--------------------------------------------------------------------------------
-- Domain
--------------------------------------------------------------------------------

data V2 = V2 !Double !Double
  deriving (Eq, Show)

subV, addV :: V2 -> V2 -> V2
subV (V2 a b) (V2 c d) = V2 (a - c) (b - d)
addV (V2 a b) (V2 c d) = V2 (a + c) (b + d)

scaleV :: Double -> V2 -> V2
scaleV k (V2 a b) = V2 (k * a) (k * b)

dist :: V2 -> V2 -> Double
dist (V2 a b) (V2 c d) = sqrt ((a - c) ^ (2 :: Int) + (b - d) ^ (2 :: Int))

type Cell = (Int, Int)

data Mouse = MDown V2 | MMove V2 | MUp V2
  deriving (Eq, Show)

-- | A P-pentomino-ish piece, as offsets from its origin cell.
pieceShape :: [Cell]
pieceShape = [(0, 0), (1, 0), (0, 1), (1, 1), (0, 2)]

boardW, boardH :: Int
boardW = 11
boardH = 5

-- | Where the piece starts.
origin0 :: Cell
origin0 = (1, 1)

-- | Cells occupied by other, already-placed pieces.
blocked0 :: Set Cell
blocked0 = St.fromList ([(8, y) | y <- [0 .. 3]] <> [(9, 0), (9, 1), (10, 0)])

cellsAt :: Cell -> [Cell]
cellsAt (ox, oy) = [(ox + dx, oy + dy) | (dx, dy) <- pieceShape]

worldPos :: Cell -> V2
worldPos (x, y) = V2 (fromIntegral x) (fromIntegral y)

-- | Nearest cell for a piece origin in world space.
snapCell :: V2 -> Cell
snapCell (V2 x y) = (round x, round y)

floorCell :: V2 -> Cell
floorCell (V2 x y) = (floor x, floor y)

fits :: Set Cell -> Cell -> Bool
fits occupied c =
  all
    (\(x, y) -> x >= 0 && x < boardW && y >= 0 && y < boardH && not (St.member (x, y) occupied))
    (cellsAt c)

--------------------------------------------------------------------------------
-- Node input sums (each node's private vocabulary; pins inject into these)
--------------------------------------------------------------------------------

data DragMsg = DMouse Mouse | DLanded (Maybe Cell)

data SnapMsg = SPos V2 | SDrop V2 | SBoard (Set Cell)

data BoardMsg = BLift | BPlace Cell

data AnimMsg = ATarget V2 | ATick Double

--------------------------------------------------------------------------------
-- The machine
--------------------------------------------------------------------------------

data Editor s = Editor
  { eMouse :: Injector s Mouse
  , eTick :: Injector s Double
  , ePos :: Probe s V2 -- ^ animated piece position: render this
  , ePreview :: Probe s (Maybe Cell) -- ^ snap preview ghost
  , eBoard :: Probe s (Set Cell) -- ^ occupancy
  , eCues :: Probe s Int -- ^ how many times the preview *changed*
  }

editor :: (Monad m) => BuildM s m (Editor s)
editor = do
  (mouseI, mouseSrc) <- input "mouse"
  (tickI, tickSrc) <- input "tick"

  -- pieceDrag: the gesture, phased Idle / Dragging / Settling
  (dMouse, dLanded, dragPos, released, home, liftOut, placeOut) <-
    node "pieceDrag" $ do
      dMouse <- inPin "mouse" DMouse
      dLanded <- inPin "landed" DLanded
      dragPos <- outPin "dragPos" -- piece origin in world space, live
      released <- outPin "released" -- drop position
      home <- outPin "home" -- where the piece finally belongs
      liftOut <- outPin "lift" -- piece leaves the board
      placeOut <- outPin "place" -- piece returns after a failed drop
      let idle origin = labeled "Idle" $ behave $ \case
            DMouse (MDown p)
              | floorCell p `elem` cellsAt origin -> do
                  emit liftOut ()
                  pure (dragging origin (p `subV` worldPos origin))
            _ -> pure (idle origin)
          dragging origin grab = labeled "Dragging" $ behave $ \case
            DMouse (MMove p) -> do
              emit dragPos (p `subV` grab)
              pure (dragging origin grab)
            DMouse (MUp p) -> do
              emit released (p `subV` grab)
              pure (settling origin)
            _ -> pure (dragging origin grab)
          settling origin = labeled "Settling" $ behave $ \case
            DLanded res -> do
              origin' <- case res of
                Just c -> pure c
                Nothing -> origin <$ emit placeOut origin -- go back home
              emit home (worldPos origin')
              pure (idle origin')
            _ -> pure (settling origin)
      begin (idle origin0)
      pure (dMouse, dLanded, dragPos, released, home, liftOut, placeOut)

  -- snap: preview and drop resolution against its (wired-in) view of the board
  (sPos, sDrop, sBoard, preview, landed, sPlace) <- node "snap" $ do
    sPos <- inPin "pos" SPos
    sDrop <- inPin "drop" SDrop
    sBoard <- inPin "board" SBoard
    preview <- outPin "preview"
    landed <- outPin "landed"
    sPlace <- outPin "place"
    let candidate occ wp = let c = snapCell wp in if fits occ c then Just c else Nothing
    begin $ fixed occupied0 $ \msg occ -> case msg of
      SPos wp -> occ <$ emit preview (candidate occ wp)
      SBoard v -> pure v
      SDrop wp -> do
        let res = candidate occ wp
        for_ res (emit sPlace)
        emit landed res
        emit preview Nothing
        pure occ
    pure (sPos, sDrop, sBoard, preview, landed, sPlace)

  -- board: occupancy, the piece lifting off and landing
  (bLift, bPlace, boardView) <- node "board" $ do
    bLift <- inPin "lift" (const BLift)
    bPlace <- inPin "place" BPlace
    boardView <- outPin "view"
    let occupied blocked piece = blocked <> maybe St.empty (St.fromList . cellsAt) piece
    begin $ fixed (blocked0, Just origin0) $ \msg (blocked, _piece) -> do
      let piece' = case msg of
            BLift -> Nothing
            BPlace c -> Just c
      emit boardView (occupied blocked piece')
      pure (blocked, piece')
    pure (bLift, bPlace, boardView)

  -- anim: eases the rendered position toward its target; quiesces when there
  (aTarget, aTick, animPos) <- node "anim" $ do
    aTarget <- inPin "target" ATarget
    aTick <- inPin "dt" ATick
    animPos <- outPin "pos"
    begin $ fixed (worldPos origin0, worldPos origin0) $ \msg (cur, target) ->
      case msg of
        ATarget t -> pure (cur, t)
        ATick dt
          | dist cur target < 1e-9 -> pure (cur, target) -- settled: emit nothing
          | otherwise -> do
              let k = 1 - exp (negate easeRate * dt)
                  stepped = cur `addV` scaleV k (target `subV` cur)
                  cur' = if dist stepped target < snapEps then target else stepped
              emit animPos cur'
              pure (cur', target)
    pure (aTarget, aTick, animPos)

  -- cue: fires once per preview *change* (the cutoff wire does the dedup)
  (cueIn, cueCount) <- scanC "cue" (\(_ :: Maybe Cell) n -> n + 1) (0 :: Int)

  -- the edge table: all addressing lives here, and only here
  connect mouseSrc dMouse
  connect tickSrc aTick
  connectLatched dragPos sPos
  connectLatched dragPos aTarget
  connect released sDrop
  connect landed dLanded
  connectLatched home aTarget
  connect liftOut bLift
  connect placeOut bPlace
  connect sPlace bPlace
  connectCutoff boardView sBoard -- closes a cycle; the cutoff keeps it cold
  connectCutoff preview cueIn -- pixels move, cells rarely do

  Editor mouseI tickI
    <$> probe animPos
    <*> probe preview
    <*> probe boardView
    <*> probe cueCount
  where
    occupied0 = blocked0 <> St.fromList (cellsAt origin0)
    easeRate = 12.0
    snapEps = 2.0e-2

editorMachine :: Sealed Identity Editor
editorMachine = seal editor

--------------------------------------------------------------------------------
-- Rendering: a pure function of quiescent probe state
--------------------------------------------------------------------------------

data Frame = Frame
  { fPos :: V2
  , fPreview :: Maybe Cell
  , fBoard :: Set Cell
  }
  deriving (Eq, Show)

readFrame :: (Monad m) => Editor s -> RunM s m Frame
readFrame e = do
  pos <- readProbe (ePos e)
  preview <- readProbe (ePreview e)
  board <- readProbe (eBoard e)
  pure
    Frame
      { fPos = fromMaybe (worldPos origin0) pos
      , fPreview = fromMaybe Nothing preview
      , fBoard = fromMaybe (blocked0 <> St.fromList (cellsAt origin0)) board
      }

renderFrame :: Frame -> String
renderFrame f = unlines [concat [glyph (x, y) | x <- [0 .. boardW - 1]] | y <- [0 .. boardH - 1]]
  where
    pieceCells = St.fromList (cellsAt (snapCell (fPos f)))
    previewCells = maybe St.empty (St.fromList . cellsAt) (fPreview f)
    glyph c
      | St.member c pieceCells = "@"
      | St.member c previewCells = "+"
      | St.member c (fBoard f) = "#"
      | otherwise = "."
