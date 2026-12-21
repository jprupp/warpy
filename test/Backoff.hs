-- | The one place of the tests that waits on time: a wait that only a
-- cancellation or the end of the test ends, where no event can be waited for.
module Backoff (idle) where

import Control.Concurrent (threadDelay)
import Control.Monad (forever)

-- | Wait for ever, in the pauses of a second, until cancelled.
idle :: IO a
idle = forever (threadDelay 1000000)
