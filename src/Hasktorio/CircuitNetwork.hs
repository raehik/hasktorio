module Hasktorio.CircuitNetwork where

-- TODO many different ways to do this. vector seems sensible, if high memory
type Wire i = Map Signal i
data Map a b -- TODO

data Signal = Sig1 | Sig2 | Sig3 | SigA | SigB | SigC | SigI | SigT

data InSignal i = InSignal Signal | InConst i | InMetaSignal MetaSignal
data MetaSignal = MetaSigEvery | MetaSigAny | MetaSigEach

class Tickable comb where tick :: Integral i => Wire i -> comb i -> Wire i

data CombConst i = CombConst
  { power   :: Bool
  , wireOut :: Wire i
  }
instance Tickable CombConst where tick _ = wireOut

-- Note that RShift is arithmetic right shift, not logical.
data ArithBOp = Mul | Div | Add | Sub | Mod | Exp | LShift | RShift | And | Or | Xor

-- TODO only permits EACH meta signal; only allowed in output if used in input
-- (could disallow at type level)
-- probably sensible to have different "type" of arith comb for EACH version
data CombArith i = CombArith
  { op     :: ArithBOp
  , sigInL :: InSignal i
  , sigInR :: InSignal i
  , sigOut :: Signal
  }
instance Tickable CombArith where
    tick wire (CombArith op sigInL sigInR sigOut) =
        wireSingleton sigOut $ combArithBOp l r op
      where
        l = wireInSigValue wire sigInL
        r = wireInSigValue wire sigInR

wireSingleton :: Signal -> i -> Wire i
wireSingleton = undefined

combArithBOp :: Integral i => i -> i -> ArithBOp -> i
combArithBOp l r = \case
    Mul -> l * r
    Div -> l `div` r
    Add -> l + r
    Sub -> l - r
    Mod -> l `mod` r
    Exp -> l ^ r
    LShift -> undefined
    RShift -> undefined
    And -> undefined
    Or -> undefined
    Xor -> undefined

-- TODO if InSignal is a meta signal, runtime error
wireInSigValue :: Wire i -> InSignal i -> i
wireInSigValue wire = \case
  InSignal sig -> wireSigValue wire sig
  InConst  i   -> i
  InMetaSignal _ -> error "wireInSigValue: meta signals not allowed"

wireSigValue :: Wire i -> Signal -> i
wireSigValue = undefined

{- TODO: How do I wire up components?

    tickWire :: Wire i -> [_] -> Wire i
    tickWire = _ -- tick each component, sum wires

But what does the list look like?
-}
