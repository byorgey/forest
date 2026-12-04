{-# LANGUAGE FlexibleContexts #-}

module SAT where

import Diagrams.Backend.Rasterific
import Diagrams.Prelude hiding (Empty)
import Diagrams.TwoD.Layout.Tree

vtri labels =
  zipWith moveTo (triangle 4 # rotateBy (1 / 3)) (zipWith (\l i -> node l # named i) labels is)
    # mconcat
    # applyAll
      [ connectOutside' opts i j
      | (i, j) <- zip is (tail is ++ [head is])
      ]
 where
  is = [1 :: Int .. 3]
  opts = with & arrowHead .~ noHead

node l = text l # fontSizeL 0.5 <> circle 1

vtri3 i = vtri ["v" ++ i ++ show j | j <- [1 .. 3]]

ellipsis :: Diagram B
ellipsis = hsep 0.5 (replicate 3 (circle 0.15 # fc black))
