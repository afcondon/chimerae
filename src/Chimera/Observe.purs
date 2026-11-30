-- | Knowing when a thumbnail is near enough the viewport to be worth drawing.
module Chimera.Observe (observe) where

import Prelude

import Effect (Effect)

foreign import observeImpl :: String -> (String -> Effect Unit) -> (String -> Effect Unit) -> Effect (Effect Unit)

-- | Watch every element matching the selector; returns how to stop.
observe :: String -> { enter :: String -> Effect Unit, leave :: String -> Effect Unit } -> Effect (Effect Unit)
observe selector handlers = observeImpl selector handlers.enter handlers.leave
