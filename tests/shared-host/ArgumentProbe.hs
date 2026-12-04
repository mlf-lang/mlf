module Main where
import qualified MLF.Primitive as F
import qualified MLF.Host.Base as B
import Control.Exception
main = do
  result <- try $ do
    arg <- F.getArg 0
    size <- evaluate (F.stringLength arg)
    scalar <- evaluate (F.stringCodeAt arg 0)
    pure (size, scalar)
  print (result :: Either SomeException (B.Int, B.Int))
