namespace Lae.Core

module Metrics =
    type DsaMetricDelta =
        {
            Comparisons: int64
            Allocations: int64
            Writes: int64
            Calls: int64
            PointerDereferences: int64
            VectorIndexOps: int64
            VectorLengthOps: int64
            VectorAppendOps: int64
            VectorInsertOps: int64
            VectorRemoveOps: int64
            VectorShifts: int64
            MembershipScans: int64
            MembershipProbes: int64
            TotalOperations: int64
        }

    module DsaMetricDelta =
        let zero: DsaMetricDelta =
            {
                Comparisons = 0L
                Allocations = 0L
                Writes = 0L
                Calls = 0L
                PointerDereferences = 0L
                VectorIndexOps = 0L
                VectorLengthOps = 0L
                VectorAppendOps = 0L
                VectorInsertOps = 0L
                VectorRemoveOps = 0L
                VectorShifts = 0L
                MembershipScans = 0L
                MembershipProbes = 0L
                TotalOperations = 0L
            }

    type DsaMetrics =
        {
            Comparisons: int64
            Allocations: int64
            Writes: int64
            Calls: int64
            PointerDereferences: int64
            VectorIndexOps: int64
            VectorLengthOps: int64
            VectorAppendOps: int64
            VectorInsertOps: int64
            VectorRemoveOps: int64
            VectorShifts: int64
            MembershipScans: int64
            MembershipProbes: int64
            TotalOperations: int64
        }

    module DsaMetrics =
        let empty: DsaMetrics =
            {
                Comparisons = 0L
                Allocations = 0L
                Writes = 0L
                Calls = 0L
                PointerDereferences = 0L
                VectorIndexOps = 0L
                VectorLengthOps = 0L
                VectorAppendOps = 0L
                VectorInsertOps = 0L
                VectorRemoveOps = 0L
                VectorShifts = 0L
                MembershipScans = 0L
                MembershipProbes = 0L
                TotalOperations = 0L
            }

        let applyDelta (metrics: DsaMetrics) (delta: DsaMetricDelta) : DsaMetrics =
            {
                Comparisons = metrics.Comparisons + delta.Comparisons
                Allocations = metrics.Allocations + delta.Allocations
                Writes = metrics.Writes + delta.Writes
                Calls = metrics.Calls + delta.Calls
                PointerDereferences = metrics.PointerDereferences + delta.PointerDereferences
                VectorIndexOps = metrics.VectorIndexOps + delta.VectorIndexOps
                VectorLengthOps = metrics.VectorLengthOps + delta.VectorLengthOps
                VectorAppendOps = metrics.VectorAppendOps + delta.VectorAppendOps
                VectorInsertOps = metrics.VectorInsertOps + delta.VectorInsertOps
                VectorRemoveOps = metrics.VectorRemoveOps + delta.VectorRemoveOps
                VectorShifts = metrics.VectorShifts + delta.VectorShifts
                MembershipScans = metrics.MembershipScans + delta.MembershipScans
                MembershipProbes = metrics.MembershipProbes + delta.MembershipProbes
                TotalOperations = metrics.TotalOperations + delta.TotalOperations
            }

    type InterpreterMetrics =
        {
            TotalSteps: int64
            CekTransitions: int64
            GcCollections: int64
            GcSweptObjects: int64
            SnapshotsCaptured: int64
            SnapshotsDropped: int64
        }

    module InterpreterMetrics =
        let empty: InterpreterMetrics =
            {
                TotalSteps = 0L
                CekTransitions = 0L
                GcCollections = 0L
                GcSweptObjects = 0L
                SnapshotsCaptured = 0L
                SnapshotsDropped = 0L
            }

    type MetricsReport =
        {
            Dsa: DsaMetrics
            Interpreter: InterpreterMetrics
        }

    module MetricsReport =
        let empty: MetricsReport =
            {
                Dsa = DsaMetrics.empty
                Interpreter = InterpreterMetrics.empty
            }

    type ExecutionLimits =
        {
            MaxSteps: int option
            MaxCallDepth: int option
            MaxMemoryCells: int option
        }

    module ExecutionLimits =
        let defaultLimits: ExecutionLimits =
            {
                MaxSteps = Some 100_000
                MaxCallDepth = Some 256
                MaxMemoryCells = Some 100_000
            }

        let unlimited: ExecutionLimits =
            {
                MaxSteps = None
                MaxCallDepth = None
                MaxMemoryCells = None
            }
