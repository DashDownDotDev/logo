> {-# LANGUAGE NoMonomorphismRestriction #-}
> {-# LANGUAGE FlexibleContexts          #-}
> {-# LANGUAGE TypeFamilies              #-}
> import Diagrams.Prelude
> import Diagrams.Backend.SVG.CmdLine
> stickFigure :: Diagram B
> stickFigure = (headCircle === lowerBody) # centerX # lwG 0.05
>   where
>     headCircle = circle 0.5
>     torso = vrule 1.6 # alignB
>     arm = hrule 0.9 # rotateBy (-(1 / 12)) # alignL
>     arms = (arm # reflectX <> arm) # alignT
>     upperBody = ((arms # alignT) <> (torso # alignT)) # alignB
>     leg = vrule 1.4 # rotateBy (-(1 / 16)) # alignTR
>     legs = (leg # reflectX <> leg) # alignT
>     lowerBody = upperBody <> (legs # alignT)
> main :: IO ()
> main = mainWith stickFigure
