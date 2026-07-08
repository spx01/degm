-- | DEGM v2: glue as a first-class, inspectable object.
--
-- A machine is a schematic — components with typed pins, explicit wires,
-- synchronous sheets settled to quiescence once per tick.  This module is the
-- whole surface; if code importing it needs an @NS@, @NP@, @Proxy@, or a
-- singleton, the surface has failed (file a bug against the library, not
-- against your app).
module DEGM.V2 (
  module DEGM.V2.Kernel,
  module DEGM.V2.Prelude,
  module DEGM.V2.Trace,
) where

import DEGM.V2.Kernel
import DEGM.V2.Prelude
import DEGM.V2.Trace
