{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

module Client where

import qualified Miso as M
import qualified Miso.Html as H
import qualified Miso.Html.Property as P

import Miso.CSS (Color (..))
import qualified Miso.Canvas as Canvas

import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet

import qualified Language.Javascript.JSaddle as JSaddle
import qualified Miso.CSS as CSS
import Miso.Canvas (TextAlignType (TextAlignCenter))

import Control.Concurrent (MVar, forkIO, newEmptyMVar, putMVar, readMVar, threadDelay)
import Control.Monad (forever)
import Control.Monad.IO.Class (liftIO)
import Network.Socket (withSocketsDo)
import qualified Network.WebSockets as WS

import qualified Common
import Data.Foldable (forM_)
import Data.Functor (void)
import qualified Data.Text as T
import GHC.IO (unsafePerformIO)

connMVar :: MVar WS.Connection
connMVar = unsafePerformIO newEmptyMVar

screenWidth :: Double
screenWidth = 300

screenHeight :: Double
screenHeight = 300

squareSize :: Double
squareSize = 40

mainClient :: String -> Int -> IO ()
mainClient ip port = do
  liftIO $ void $ forkIO $ do
    withSocketsDo $ WS.runClient ip port "/" $ \conn -> do
      putStrLn "Connected!"
      putMVar connMVar conn
      let waitForever = threadDelay maxBound
      waitForever

  putStrLn "Starting game..."
  M.run $ M.startApp app
 where
  app =
    (M.component initModel update view)
      { M.initialAction = Just MsgGetTime
      , M.subs =
          [ M.keyboardSub handleKey
          , testSub
          ]
      }

testSub :: M.Sub Msg
testSub dispatch = do
  dispatch MsgNoOp

  JSaddle.liftJSM $ forever $ do
    conn <- M.liftIO $ readMVar connMVar
    raw <- M.liftIO $ WS.receiveData conn
    M.liftIO $ putStrLn $ "Got raw: " <> T.unpack raw

    case Common.textToViewData raw of
      Just viewData ->
        dispatch (MsgUpdateViewData viewData)
      Nothing -> do
        M.liftIO $ putStrLn $ "ERROR: Cannot parse " <> T.unpack raw
        dispatch MsgNoOp

data CanvasState = CanvasState
  { poring1 :: M.Image
  , poring2 :: M.Image
  , poring3 :: M.Image
  , poring4 :: M.Image
  }

instance JSaddle.FromJSVal CanvasState where
  fromJSVal v = do
    (p1, p2, p3, p4) <- JSaddle.fromJSValUnchecked v
    pure $ Just $ CanvasState p1 p2 p3 p4

instance JSaddle.ToJSVal CanvasState where
  toJSVal st =
    JSaddle.toJSVal
      ( st.poring1
      , st.poring2
      , st.poring3
      , st.poring4
      )

initCanvas :: M.DOMRef -> Canvas.Canvas CanvasState
initCanvas _ = JSaddle.liftJSM $ do
  poring1 <- M.newImage "resources/poring1.gif"
  poring2 <- M.newImage "resources/poring2.gif"
  poring3 <- M.newImage "resources/poring3.gif"
  poring4 <- M.newImage "resources/poring4.gif"
  pure $
    CanvasState
      { poring1
      , poring2
      , poring3
      , poring4
      }

handleKey :: IntSet -> Msg
handleKey intSet =
  MsgUpdateKeyState $
    Common.KeyState
      { Common.left = IntSet.member 37 intSet
      , Common.up = IntSet.member 38 intSet
      , Common.right = IntSet.member 39 intSet
      , Common.down = IntSet.member 40 intSet
      , Common.fire = IntSet.member 32 intSet
      }

data Model = Model
  { viewData :: Maybe Common.ViewData
  , keyState :: Common.KeyState
  }
  deriving (Show, Eq)

initModel :: Model
initModel =
  Model
    { viewData = Nothing
    , keyState = Common.defaultKeyState
    }

data Msg
  = MsgGetTime
  | MsgSetTime Double
  | MsgUpdateKeyState Common.KeyState
  | MsgUpdateViewData Common.ViewData
  | MsgNoOp
  deriving (Show, Eq)

sendClientInput :: Model -> M.Transition Model Msg
sendClientInput model =
  M.io_ $ M.liftIO $ do
    conn <- readMVar connMVar

    WS.sendTextData
      conn
      ( Common.clientInputToText
          (Common.ClientInput{Common.keyState = model.keyState})
      )

update :: Msg -> M.Transition Model Msg
---
update MsgGetTime = do
  M.io $ do
    date <- M.newDate
    milli <- M.getMilliseconds date
    pure $ MsgSetTime milli
---
update (MsgSetTime _) = do
  model <- M.get

  case model.viewData of
    Nothing ->
      M.io $ pure MsgNoOp
    Just viewData -> do
      if any (\p -> p.changedDirection) viewData.players
        then M.io $ do
          cons <- JSaddle.jsg ("Audio" :: String)
          audio <- JSaddle.new cons ["resources/jump.wav" :: String]
          _ <- audio JSaddle.# ("play" :: String) $ ()
          pure MsgNoOp
        else do
          M.io $ pure MsgNoOp

  M.issue MsgGetTime
---
update (MsgUpdateKeyState keyState) = do
  M.modify $ \model -> model{keyState = keyState}

  model <- M.get
  sendClientInput model
---
update (MsgUpdateViewData viewData) = do
  M.modify $ \model -> model{viewData = Just viewData}
---
update MsgNoOp = do
  pure ()

view :: Model -> M.View Model Msg
view model =
  H.div_
    []
    [ H.textarea_ [P.rows_ "20", P.cols_ "40"] [M.text $ M.ms $ show model]
    , H.br_ []
    , Canvas.canvas
        [ P.width_ (M.ms screenWidth)
        , P.height_ (M.ms screenHeight)
        ]
        initCanvas
        (viewCanvas model)
    , H.img_
        [ CSS.style_ [CSS.display "none"]
        , P.src_ "resources/poring1.gif"
        ]
    , H.img_
        [ CSS.style_ [CSS.display "none"]
        , P.src_ "resources/poring2.gif"
        ]
    , H.img_
        [ CSS.style_ [CSS.display "none"]
        , P.src_ "resources/poring3.gif"
        ]
    , H.img_
        [ CSS.style_ [CSS.display "none"]
        , P.src_ "resources/poring4.gif"
        ]
    ]

viewCanvas :: Model -> CanvasState -> Canvas.Canvas ()
viewCanvas model canvasState = do
  -- Black background; clears graphics of previous frame
  Canvas.fillStyle (Canvas.ColorArg (RGB 0 0 0))
  Canvas.fillRect (0, 0, screenWidth, screenHeight)

  case model.viewData of
    Nothing -> do
      Canvas.fillStyle (Canvas.ColorArg (RGB 255 255 255))
      Canvas.font "24px arial"
      Canvas.textAlign TextAlignCenter
      Canvas.fillText ("Waiting for other player...", screenWidth / 2, screenHeight / 2)
    Just viewData -> do
      forM_ viewData.players $ \player -> do
        -- Sprite, roughly 40x40
        Canvas.drawImage' (poringSprite viewData, player.x, player.y, squareSize, squareSize)
 where
  -- Simple animation: Sprite has four frames
  poringSprite :: Common.ViewData -> M.Image
  poringSprite viewData
    | (viewData.serverTicks `div` 8) `mod` 4 == 0 = canvasState.poring1
    | (viewData.serverTicks `div` 8) `mod` 4 == 1 = canvasState.poring2
    | (viewData.serverTicks `div` 8) `mod` 4 == 2 = canvasState.poring3
    | otherwise = canvasState.poring4
