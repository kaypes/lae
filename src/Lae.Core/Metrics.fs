namespace Lae.Core

module Metrics =

    type CostMetrics =
        { Steps: int64
          Operations: int64
          Comparisons: int64
          Allocations: int64
          Writes: int64
          Calls: int64 }

    [<RequireQualifiedAccess>]
    module CostMetrics =
        let empty: CostMetrics =
            { Steps = 0L
              Operations = 0L
              Comparisons = 0L
              Allocations = 0L
              Writes = 0L
              Calls = 0L }

    type ExecutionLimits =
        { MaxSteps: int option
          MaxCallDepth: int option }

    [<RequireQualifiedAccess>]
    module ExecutionLimits =
        let defaultLimits: ExecutionLimits =
            { MaxSteps = Some 100_000
              MaxCallDepth = Some 256 }

        let unlimited: ExecutionLimits =
            { MaxSteps = None
              MaxCallDepth = None }
