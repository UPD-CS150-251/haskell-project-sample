{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

module Common where

import Data.Aeson (FromJSON, decode, encode)
import Data.Map (Map)
import GHC.Generics (Generic)

import Data.Aeson.Types (ToJSON)
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text.Encoding as TE

type PlayerId = Int

data Player = Player
  { id :: PlayerId
  , x :: Double
  , y :: Double
  , playerKeyState :: KeyState
  , changedDirection :: Bool
  }
  deriving (Show, Eq, FromJSON, ToJSON, Generic)

data ViewData = ViewData
  { players :: Map PlayerId Player
  , serverTicks :: Int
  }
  deriving (Show, Eq, FromJSON, ToJSON, Generic)

viewDataToText :: ViewData -> Text
viewDataToText viewData = TE.decodeUtf8 . BL.toStrict . encode $ viewData

textToViewData :: Text -> Maybe ViewData
textToViewData raw = decode . BL.fromStrict . TE.encodeUtf8 $ raw

data KeyState = KeyState
  { up :: Bool
  , down :: Bool
  , left :: Bool
  , right :: Bool
  , fire :: Bool
  }
  deriving (Show, Eq, FromJSON, ToJSON, Generic)

data ClientInput = ClientInput
  { keyState :: KeyState
  }
  deriving (Show, Eq, FromJSON, ToJSON, Generic)

clientInputToText :: ClientInput -> Text
clientInputToText clientInput = TE.decodeUtf8 . BL.toStrict . encode $ clientInput

textToClientInput :: Text -> Maybe ClientInput
textToClientInput raw = decode . BL.fromStrict . TE.encodeUtf8 $ raw

defaultKeyState :: KeyState
defaultKeyState = KeyState False False False False False
