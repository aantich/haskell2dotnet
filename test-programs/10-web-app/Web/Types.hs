module Web.Types
  ( Method(..)
  , Headers
  , QueryParams
  , Request(..)
  , Response(..)
  , Handler
  , Middleware
  ) where

import Data.Map.Strict (Map)

data Method = GET | POST | PUT | DELETE
  deriving (Show, Eq, Read, Ord)

type Headers = Map String String

type QueryParams = Map String String

data Request = Request
  { reqMethod  :: Method
  , reqPath    :: String
  , reqHeaders :: Headers
  , reqQuery   :: QueryParams
  , reqBody    :: String
  } deriving (Show)

data Response = Response
  { resStatus  :: Int
  , resHeaders :: Headers
  , resBody    :: String
  } deriving (Show)

type Handler = Request -> IO Response

type Middleware = Handler -> Handler
