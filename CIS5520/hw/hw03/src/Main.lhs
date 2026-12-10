Quickcheck
==========

This homework assignment is composed of three problems. All team members should
work on all parts.

Make all of your edits in the files
[Sat.hs](https://www.engineering.upenn.edu/~cis5520/current/hw/hw03/Sat.hs),
[Queue.hs](https://www.engineering.upenn.edu/~cis5520/current/hw/hw03/Queue.hs)
and [AVL.hs](https://www.engineering.upenn.edu/~cis5520/current/hw/hw03/AVL.hs).

Problem - A SAT solver
----------------------

See [Sat](https://www.engineering.upenn.edu/~cis5520/current/hw/hw03/Sat.html)

This problem gives you more experience with quickcheck. You might want to review
the
[QuickCheck](https://www.engineering.upenn.edu/~cis5520/current/lectures/soln/05-quickcheck/QuickCheck.html)
lecture notes before you begin.

Problem - Queues
----------------

See
[Queue](https://www.engineering.upenn.edu/~cis5520/current/hw/hw03/Queue.html)

This problem also concerns QuickCheck. It is similar in format to the next
problem, but you do not need to read the `RedBlack` module before beginning the
problem.

Problem - AVL trees
-------------------

See [AVL](https://www.engineering.upenn.edu/~cis5520/current/hw/hw03/AVL.html)

This problem is based on balanced binary search trees. You might want to review
the
[RedBlack](https://www.engineering.upenn.edu/~cis5520/current/lectures/stub/06-persistent/RedBlack.html)
lecture notes before you begin.

> module Main where

> import qualified Sat as Sat
> import qualified Queue as Queue
> import qualified AVL as AVL

> main :: IO ()
> main = do
>   Sat.main
>   Queue.main
>   AVL.main
