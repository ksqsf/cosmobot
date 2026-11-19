module Bot.Effect.Clock (Clock (..), monotonicNanoseconds) where

import Bot.Prelude

data Clock :: Effect where
  MonotonicNanoseconds :: Clock m Word64

type instance DispatchOf Clock = Dynamic

monotonicNanoseconds :: Clock :> es => Eff es Word64
monotonicNanoseconds = send MonotonicNanoseconds
