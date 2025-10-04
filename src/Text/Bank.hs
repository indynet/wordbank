module Text.Bank (WordBank, entry, find, empty) where

import qualified Data.Sequence as Sq
import qualified Data.Set as S

import Data.Set (Set)
import Text.Edit

newtype WordBank = WordBank (Set String)

near :: String -> WordBank -> String
near word (WordBank wb) = go (Nothing, word) (S.toList wb)
    where
        ed = edit (Sq.fromList word) . Sq.fromList

        go s@(m, _) (x:xs) =
            let m' = ed x
            in if m' >= 1
               then go (next m') xs
               else x
            where
                next m' = case m of
                    Just a | a < m' -> s
                    _               -> (Just m', x)

        go (_, w) []       = w

entry :: String -> WordBank -> WordBank
entry word (WordBank wb) = WordBank (S.insert word wb)

find :: String -> WordBank -> String
find word w@(WordBank wb) =
    if S.notMember word wb
    then near word w
    else word

empty :: WordBank
empty = WordBank mempty
