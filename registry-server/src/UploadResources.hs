module UploadResources
  ( isUploadRequest
  , limitUploadParsing
  ) where

import Control.Concurrent (QSem, signalQSem, waitQSem)
import Control.Exception (bracket_)
import Network.HTTP.Types (methodPost)
import Network.Wai (Middleware, Request, pathInfo, requestMethod)

isUploadRequest :: Request -> Bool
isUploadRequest request = requestMethod request == methodPost && pathInfo request == ["v1", "packages"]

limitUploadParsing :: QSem -> Middleware
limitUploadParsing semaphore application request respond
  | isUploadRequest request =
      bracket_ (waitQSem semaphore) (signalQSem semaphore) (application request respond)
  | otherwise = application request respond
