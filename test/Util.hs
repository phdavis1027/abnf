module Util where

import Text.ABNF.ABNF.Types

simpleSum :: Element stage -> SumSpec stage
simpleSum = SumSpec . (:[]) . simpleProd

simpleProd :: Element stage -> ProductSpec stage
simpleProd = ProductSpec . (:[]) . single

single :: Element stage -> Repetition stage
single = Repetition (Repeat 1 (Just 1))

wsElement :: Element stage
wsElement = LiteralElement (NumLit (IntLit [0x20]))
