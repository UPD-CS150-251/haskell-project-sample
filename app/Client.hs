{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

module Client where

import qualified Miso as M
import qualified Miso.Html as H
import qualified Miso.Html.Property as P
import qualified Miso.WebSocket as WS

import Miso.CSS (Color (..))
import qualified Miso.Canvas as Canvas

import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet

import qualified Language.Javascript.JSaddle as JSaddle
import qualified Miso.CSS as CSS
import Miso.Canvas (TextAlignType (TextAlignCenter))

import qualified Common
import Data.Foldable (forM_)

screenWidth :: Double
screenWidth = 300

screenHeight :: Double
screenHeight = 300

squareSize :: Double
squareSize = 40

mainClient :: String -> Int -> IO ()
mainClient ip port = do
  putStrLn "Starting game..."
  M.run $ M.startApp app
 where
  url = "ws://" <> M.ms ip <> ":" <> M.ms port

  app =
    (M.component initModel update view)
      { M.initialAction = Just (MsgStartConnection url)
      , M.subs =
          [ M.keyboardSub handleKey
          ]
      }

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
  , websocket :: WS.WebSocket
  }
  deriving (Eq)

initModel :: Model
initModel =
  Model
    { viewData = Nothing
    , keyState = Common.defaultKeyState
    , websocket = WS.emptyWebSocket
    }

data Msg
  = MsgStartConnection M.MisoString
  | MsgOnOpen WS.WebSocket
  | MsgOnClosed WS.Closed
  | MsgOnMessage Common.ViewData
  | MsgOnError M.MisoString
  | MsgGetTime
  | MsgSetTime Double
  | MsgUpdateKeyState Common.KeyState
  | MsgNoOp
  deriving (Eq)

sendClientInput :: Model -> M.Transition Model Msg
sendClientInput model =
  WS.sendJSON
    model.websocket
    Common.ClientInput{Common.keyState = model.keyState}

update :: Msg -> M.Transition Model Msg
---
update (MsgStartConnection url) = do
  WS.connectJSON url MsgOnOpen MsgOnClosed MsgOnMessage MsgOnError
  M.issue MsgGetTime
---
update (MsgOnOpen websocket) = do
  M.modify $ \model -> model{websocket}
---
update (MsgOnClosed _) = pure ()
---
update (MsgOnMessage viewData) = do
  M.modify $ \model -> model{viewData = Just viewData}
---
update (MsgOnError _) = pure ()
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
  M.io_ $ M.liftIO $ print keyState
  M.modify $ \model -> model{keyState = keyState}

  model <- M.get
  sendClientInput model
---
update MsgNoOp = do
  pure ()

view :: Model -> M.View Model Msg
view model =
  H.div_
    []
    [ H.textarea_ [P.rows_ "20", P.cols_ "40"] [M.text "Model cannot implement Show due to containing WS.WebSocket"]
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
