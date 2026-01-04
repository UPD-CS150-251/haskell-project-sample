{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

module Server where

import qualified Common
import Control.Concurrent (MVar, forkIO, modifyMVar, modifyMVar_, newMVar, readMVar, threadDelay)
import Control.Monad (forM_, forever, when)
import Data.Function ((&))
import Data.Functor (void)
import Data.Map (Map)
import qualified Data.Map as Map
import qualified Data.Text as T
import qualified Network.WebSockets as WS

requiredPlayerCount :: Int
requiredPlayerCount = 2

data ServerState = ServerState
  { clients :: Map.Map Common.PlayerId Client
  , gameState :: GameState
  }

data Client = Client
  { id :: Common.PlayerId
  , conn :: WS.Connection
  }

data GameState = GameState
  { ticks :: Int
  , players :: Map Common.PlayerId Common.Player
  , eventQueue :: [GameEvent]
  }
  deriving (Show, Eq)

data GameEvent
  = NewPlayerEvent Common.PlayerId
  | PlayerInputEvent Common.PlayerId Common.KeyState
  deriving (Show, Eq)

mainServer :: IO ()
mainServer = do
  putStrLn "Server is starting..."
  stateMVar <- newMVar initServerState

  putStrLn "Main game loop is starting..."
  void $ forkIO $ forever $ mainGameLoop stateMVar

  putStrLn "Listening process is starting..."
  WS.runServer "127.0.0.1" 15000 $ app stateMVar

initServerState :: ServerState
initServerState =
  ServerState
    { clients = Map.empty
    , gameState =
        GameState
          { ticks = 0
          , players = Map.empty
          , eventQueue = []
          }
    }

app :: MVar ServerState -> WS.PendingConnection -> IO ()
app stateMVar pendingConn = do
  conn <- WS.acceptRequest pendingConn
  WS.withPingThread conn 30 (pure ()) $ do
    maybeClient <- modifyMVar stateMVar $ \serverState -> do
      let newPlayerNum = Map.size serverState.clients + 1

      if newPlayerNum > requiredPlayerCount
        then
          pure (serverState, Nothing)
        else do
          putStrLn $ "Player " <> show newPlayerNum <> " has connected"

          let newClient = Client newPlayerNum conn
          let newServerState =
                serverState
                  { clients = Map.insert newPlayerNum newClient serverState.clients
                  , gameState =
                      serverState.gameState
                        { eventQueue = serverState.gameState.eventQueue <> [NewPlayerEvent newPlayerNum]
                        }
                  }

          pure (newServerState, Just newClient)

    case maybeClient of
      Just client -> getDataFromClient client stateMVar
      Nothing -> putStrLn "Rejected new client; server is full"

getDataFromClient :: Client -> MVar ServerState -> IO ()
getDataFromClient client stateMVar = forever $ do
  raw <- WS.receiveData client.conn :: IO T.Text
  putStrLn $ "Got data: " <> T.unpack raw

  case Common.textToClientInput raw of
    Nothing -> do
      putStrLn $ "Failed to parse client input: " <> T.unpack raw
    Just clientInput -> do
      modifyMVar_ stateMVar $ \serverState -> do
        if isGameActive serverState.gameState
          then
            pure $
              serverState
                { gameState =
                    serverState.gameState
                      { eventQueue =
                          serverState.gameState.eventQueue
                            <> [PlayerInputEvent client.id clientInput.keyState]
                      }
                }
          else pure serverState

isGameActive :: GameState -> Bool
isGameActive state = Map.size state.players == requiredPlayerCount

mainGameLoop :: MVar ServerState -> IO ()
mainGameLoop stateMVar = do
  modifyMVar_ stateMVar $ \serverState -> do
    let newGameState = updateGameState serverState.gameState
    pure $ serverState{gameState = newGameState}

  broadcastToClients stateMVar

  threadDelay 16666

updateGameState :: GameState -> GameState
updateGameState gameState =
  gameState
    & clearDirectionChange
    & processEvents
    & updateMovement
    & updateTicks

clearDirectionChange :: GameState -> GameState
clearDirectionChange state =
  state
    { players =
        Map.map
          ( \p -> do
              p
                { Common.changedDirection = False
                }
          )
          state.players
    }

updateTicks :: GameState -> GameState
updateTicks state =
  if Map.size state.players == requiredPlayerCount
    then
      state{ticks = state.ticks + 1}
    else state

updateMovement :: GameState -> GameState
updateMovement state =
  state
    { players =
        Map.map
          ( \p -> do
              let vx
                    | p.playerKeyState.left = -2
                    | p.playerKeyState.right = 2
                    | otherwise = 0
              let vy
                    | p.playerKeyState.up = -2
                    | p.playerKeyState.down = 2
                    | otherwise = 0
              p
                { Common.x = p.x + vx
                , Common.y = p.y + vy
                }
          )
          state.players
    }

processEvents :: GameState -> GameState
processEvents gameState =
  case gameState.eventQueue of
    [] -> gameState
    _ ->
      gameState
        & processNextEvent
        & processEvents

processNextEvent :: GameState -> GameState
processNextEvent state =
  case state.eventQueue of
    [] -> state
    NewPlayerEvent newPlayerId : evs -> do
      let newPlayer =
            Common.Player
              { Common.id = newPlayerId
              , Common.x = 0
              , Common.y = 20 * fromIntegral newPlayerId
              , Common.playerKeyState = Common.KeyState False False False False False
              , Common.changedDirection = False
              }
      state
        { players = Map.insert newPlayerId newPlayer state.players
        , eventQueue = evs
        }
    PlayerInputEvent playerId keyState : evs -> do
      state
        { players =
            Map.adjust
              ( \p ->
                  p
                    { Common.playerKeyState = keyState
                    , Common.changedDirection = p.playerKeyState /= keyState
                    }
              )
              playerId
              state.players
        , eventQueue = evs
        }

broadcastToClients :: MVar ServerState -> IO ()
broadcastToClients stateMVar = do
  serverState <- readMVar stateMVar
  print serverState.gameState

  when (isGameActive serverState.gameState) $ do
    let clients = serverState.clients
    let viewData = gameStateToViewData serverState.gameState
    let payload = Common.viewDataToText viewData
    putStrLn $ T.unpack payload
    putStrLn ""

    forM_ clients $ \client -> do
      void $ forkIO $ WS.sendTextData client.conn payload

gameStateToViewData :: GameState -> Common.ViewData
gameStateToViewData gameState =
  Common.ViewData
    { Common.players = gameState.players
    , Common.serverTicks = gameState.ticks
    }
