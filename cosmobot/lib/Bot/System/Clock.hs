module Bot.System.Clock (runClock) where

import Bot.Effect.Clock
import Bot.Prelude
import qualified GHC.Clock as Clock

runClock :: IOE :> es => Eff (Clock : es) a -> Eff es a
runClock = interpret \_ -> \case
  MonotonicNanoseconds -> liftIO Clock.getMonotonicTimeNSec
