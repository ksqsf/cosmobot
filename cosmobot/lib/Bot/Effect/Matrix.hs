{-# LANGUAGE TypeFamilies #-}

module Bot.Effect.Matrix
  ( Matrix (..)
  , MatrixClientMethod (..)
  , MatrixClientRequest (..)
  , matrixUploadFile
  , matrixClientCall
  )
where

import Bot.Prelude
import qualified Data.Aeson as Aeson

data Matrix :: Effect where
  MatrixUploadFile :: FilePath -> Text -> Text -> Matrix m Text
  MatrixClientCall :: MatrixClientRequest -> Matrix m Aeson.Value

type instance DispatchOf Matrix = Dynamic

data MatrixClientMethod = MatrixGet | MatrixPost | MatrixPut | MatrixDelete
  deriving (Eq, Show)

data MatrixClientRequest = MatrixClientRequest
  { method :: !MatrixClientMethod
  , path :: ![Text]
  , query :: ![(Text, Text)]
  , body :: !(Maybe Aeson.Value)
  }
  deriving (Eq, Show)

matrixClientCall :: Matrix :> es => MatrixClientRequest -> Eff es Aeson.Value
matrixClientCall = send . MatrixClientCall

matrixUploadFile :: Matrix :> es => FilePath -> Text -> Text -> Eff es Text
matrixUploadFile path name mime = send (MatrixUploadFile path name mime)
