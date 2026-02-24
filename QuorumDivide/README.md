Quorum Divide is an on-chain resource allocation contract that allows a manager to register finite resource pools and distribute capacity units to principals based on requests and quotas. Each resource pool has a fixed total supply, a per-principal cap, and an optional reservation window enforced by block height. Principals request allocations, release unused capacity back to the pool, and the manager can reclaim expired or over-held allocations — all tracked transparently on-chain with no off-chain coordination required.

Key Features:
Register named resource pools with fixed supply and per-principal caps
Block-window reservation enforcement per allocation
Principal-initiated requests and releases of capacity units
Manager-controlled forced reclamation of expired allocations
Pool utilization tracking with read-only introspection
Allocation history per principal per pool
Emergency pause halting all new allocation requests
Over-allocation protection enforced at both pool and principal level