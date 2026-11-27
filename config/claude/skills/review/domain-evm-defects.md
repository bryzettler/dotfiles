# EVM: Defects

## Pinned additions

Every `require` or custom error the diff adds has a test that reaches it and asserts that specific error. Every external call that moves value has a test with a reentrant receiver contract. Every `initialize` has a second-call test. Every signed action has a replay test (same signature twice, and on a second contract instance). Every arithmetic path with a user-controlled input has a fuzz test with the bound stated.
