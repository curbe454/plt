{-
---
fulltitle: "In class exercise: General Monadic Functions"
date: October 23, 2024
---
-}

module GenericMonads where

import Data.Char qualified as Char
import Test.HUnit
import Prelude hiding (mapM, sequence)

{-
Generic Monad Operations
========================

This problem asks you to recreate some of the operations in the
[Control.Monad](https://hackage.haskell.org/package/base-4.14.2.0/docs/Control-Monad.html)
library. You should *not* use any of the functions defined in that library to
solve this problem.  (These functions also appear in more general forms
elsewhere, so other libraries that are off limits for this problem include
`Control.Applicative`, `Data.Traversable` and `Data.Foldable`.)

NOTE: because these operations are so generic, the types will really help you
figure out the implementation, even if you don't quite know what the function should do.

For that reason you should also test *each* of these functions with at least two unit test
cases, one using the `Maybe` monad, and one using the `List` monad.  After you
you have tried the function out, try to describe in words what each operation does
for that specific monad.

Here is the first one as an example.
-}

-- (a)

{-
Given the type signature:
-}

mapM :: (Monad m) => (a -> m b) -> [a] -> m [b]
{-
We implement it by recursion on the list argument.
-}

mapM _ [] = return []
mapM f (x : xs) = do
  b <- f x
  bs <- mapM f xs
  return (b : bs)

{-
Then define the following test cases, which make use of the following
helper functions.
-}

maybeUpper :: Char -> Maybe Char
maybeUpper x = if Char.isAlpha x then Just (Char.toUpper x) else Nothing

onlyUpper :: [Char] -> [Char]
onlyUpper = filter Char.isUpper

-- >>> mapM maybeUpper "sjkdhf"
-- Just "SJKDHF"
-- >>> mapM maybeUpper "sa2ljsd"
-- Nothing

-- >>> mapM onlyUpper ["QuickCheck", "Haskell"]
-- ["QH","CH"]
-- >>> mapM onlyUpper ["QuickCheck", ""]
-- []

{-
Finally, we observe that this function is a generalization of List.map, where
the mapped function can return its value in some monad m.
-}

-- (b)

-- >>> foldM (flip replicate) 'm' [1..3]
-- "mmmmmm"
foldM :: (Monad m) => (a -> b -> m a) -> a -> [b] -> m a
foldM _ z []     = return z
foldM f z (x:xs) = do
  z' <- z `f` x
  foldM f z' xs

-- (c)

-- >>> sequence [Just 1, Just 2]
-- Just [1,2]
sequence :: (Monad m) => [m a] -> m [a]
sequence = foldr (\ma z -> ma >>= (\a -> z >>= \l -> return (a:l))) (return [])
-- ANSWER:
-- foldr k (return [])
--   where k ma z = do { a <- ma; l <- z; return (a:l) }

-- >>> sequence' [Just 1, Just 2]
-- Just [1,2]
sequence' :: (Monad m) => [m a] -> m [a]
sequence' mas = reverse <$> foldM (\as ma -> ma >>= \a -> return (a:as)) [] mas

-- (d) This one is the Kleisli "fish operator"
--

-- >>> (>=>) reverse (\x -> return (x,x)) [1..3]
(>=>) :: (Monad m) => (a -> m b) -> (b -> m c) -> a -> m c
(>=>) f g x = return x >>= f >>= g

-- (e)

join :: (Monad m) => m (m a) -> m a
join mma = do
  ma <- mma
  a  <- ma
  return a

-- (f) Define the 'liftM' function

liftM :: (Monad m) => (a -> b) -> m a -> m b
-- liftM = fmap
liftM f = (=<<) (\a -> return $ f a)

-- Thought question: Is the type of `liftM` similar to that of another
-- function we've discussed recently?

-- (g) And its two-argument version ...

liftM2 :: (Monad m) => (a -> b -> r) -> m a -> m b -> m r
-- liftM2 = liftA2
-- liftM2 f ma mb = f <$> ma <*> mb
liftM2 f ma mb = do
  a <- ma
  b <- mb
  return $ f a b

{-
-------------------------------------------------------------------------

General Applicative Functions
=============================

Which of these functions above can you equivalently rewrite using `Applicative`?
i.e. for which of the definitions below, can you replace `undefined` with
a definition that *only* uses members of the `Applicative` (and `Functor`)
type class. (Again, do not use functions from `Control.Applicative`,
`Data.Foldable` or `Data.Traversable` in your solution.)

If you provide a definition, you should write test cases that demonstrate that it
has the same behavior on `List` and `Maybe` as the monadic versions above.
-}

-- NOTE: you will not be able to define all of these, but be sure to test the
-- ones that you do

-- >>> mapA (\x -> [x]) [1..3]
-- [[1,2,3]]
mapA :: (Applicative f) => (a -> f b) -> [a] -> f [b]
mapA f = foldr (\x z -> pure (:) <*> f x <*> z) (pure [])

foldA :: forall f a b. (Applicative f) => (a -> b -> f a) -> a -> [b] -> f a
foldA f a xs = undefined
-- -- I think this is impossible
-- foldA f z []     = pure z
-- foldA f z (x:xs) = z `f` x ...
-- -- Getting data of type `::a`, `::b`, `::f a`, using the first argument `f`,
-- -- there are `::f (f a)`, `::f (f (f a))`...

-- >>> GenericMonads.sequenceA $ map Just [1..3]
-- Just [1,2,3]
sequenceA :: (Applicative f) => [f a] -> f [a]
sequenceA = foldr (\x z -> pure (:) <*> x <*> z) (pure [])
-- ANSWER: sequenceA = foldr (liftA2 (:)) (pure [])

kleisliA :: (Applicative f) => (a -> f b) -> (b -> f c) -> a -> f c
kleisliA = error "Impossible: this rely on `bind`"

joinA :: (Applicative f) => f (f a) -> f a
joinA = error "Impossible: this is rely on `bind`"

liftA :: (Applicative f) => (a -> b) -> f a -> f b
liftA = fmap

liftA2 :: (Applicative f) => (a -> b -> r) -> f a -> f b -> f r
liftA2 f x y = liftA f x <*> y
