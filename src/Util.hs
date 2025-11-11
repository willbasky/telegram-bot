module Util where 

import Data.Char 
import Data.String

lower1 :: String -> String
lower1 (c : cs) = toLower c : cs
lower1 [] = []

infixr 6 <~>
(<~>) :: (Semigroup a, IsString a) => a -> a -> a
a <~> b = a <> " " <> b