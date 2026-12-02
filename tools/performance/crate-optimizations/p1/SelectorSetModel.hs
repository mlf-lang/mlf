module SelectorSetModel where

import qualified Prelude as P
import qualified Bootstrap.Types as T
import qualified SelectorMapModel as M

empty = T.Set M.empty
singleton key = T.Set (M.singleton key ())
toList (T.Set tree) = M.keys tree
null values = P.null (toList values)
fromList cmp keys = T.Set (M.fromList cmp [(k,()) | k <- keys])
filter keep set = T.Set (M.fromAscList [(k,()) | k <- toList set, keep k])
union cmp (T.Set left) (T.Set right) = T.Set (M.union cmp left right)
unions cmp = P.foldr (union cmp) empty
