module Text.Edit (edit) where

import qualified Data.Map.Strict as M

import Control.Monad.State.Lazy

import Data.Map.Strict (Map)
import Data.Sequence (Seq (..))

import Data.Functor

type Dist a = State (Map (Seq a, Seq a) Int)

levs :: Ord a => Seq a -> Seq a -> Dist a (Maybe Int)
levs a b = M.lookup (a, b) <$> get

dist :: Ord a => Seq a -> Seq a -> Dist a Int
dist a Empty = pure (length a)
dist Empty b = pure (length b)

dist a@(x:<|xs) b@(x':<|xs')
    | x == x'   = dist xs xs'
    | otherwise = levs a b >>= \case
        Nothing -> sequence f >>= g
        Just m  -> pure m
    where
        g r = modify' i $> m
            where
                i = M.insert (a, b) m
                m = minimum r + 1

        f   = [ dist xs b
              , dist a xs'
              , dist xs xs'
              ] ++ trans
              where
                    trans = case (xs, xs') of
                        ((l:<|r), (l':<|r')) 
                            | l' == x && l == x' 
                            -> [ dist r r' ]
                        _   -> []

edit :: Ord a => Seq a -> Seq a -> Int
edit a b = evalState (dist a b) mempty
