module Web.App
  ( App(..)
  , newApp
  , addRoute
  , use
  , handleRequest
  ) where

import Web.Types
import Web.Router (Route(..), Router(..), dispatch)
import Web.Middleware (applyMiddleware)

data App = App
  { appRouter     :: Router
  , appMiddleware :: [Middleware]
  }

-- | Create a new empty application.
newApp :: App
newApp = App
  { appRouter     = Router []
  , appMiddleware = []
  }

-- | Add a route to the application.
addRoute :: Route -> App -> App
addRoute r app =
  let Router routes = appRouter app
  in app { appRouter = Router (routes ++ [r]) }

-- | Add a middleware to the application (applied in order added, outermost first).
use :: Middleware -> App -> App
use mw app = app { appMiddleware = appMiddleware app ++ [mw] }

-- | Handle a request: apply all middleware, then dispatch to the router.
handleRequest :: App -> Request -> IO Response
handleRequest app =
  let baseHandler = dispatch (appRouter app)
      withMiddleware = applyMiddleware (appMiddleware app) baseHandler
  in withMiddleware
