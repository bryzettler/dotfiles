# Solana client: Defects

## Defects lenses

Each client grep match is a candidate for these lenses.

- **Transaction version** — every `getTransaction`, `getBlock`, `blockSubscribe`, and every decoder of a fetched or streamed transaction. → `maxSupportedTransactionVersion` is set, as an integer, to the highest version the decoder handles. Without it, a block with a newer transaction fails the whole `getBlock` and stalls `blockSubscribe`; a string value fails every call. The decoder handles each version it opts into: code that finds the fee or CU limit by scanning ComputeBudget instructions reads 0 on a v1 transaction, with no error. Geyser code checks `Message.config` before `versioned`. yellowstone-grpc-proto below 12.6.0, or its TS client below 6.0.0, does not decode v1.
- **Fee and limits** — every compute-unit limit, priority fee, heap size, and lookup table the client sets. → On v1, `priorityFeeLamports` is a total; on v0 the price is micro-lamports per CU. A value carried from one form to the other is off by a factor of the CU limit. A v1 limit left unset is 0, so the transaction fails with `MaxLoadedAccountsDataSizeExceeded`. v1 has no address lookup tables and rejects a duplicate address. `heapSize` is a multiple of 1024 from 32 to 256 KiB.
- **Blockhash** — every pipeline that builds a transaction by hand. → The blockhash is fetched after CU estimation, so the estimate does not age it. A resend with a fresh blockhash and a new signature waits until the first send is final-dropped (its `lastValidBlockHeight` passed with the signature absent); before that, both can land and the user pays twice.
- **Token program** — every associated token address and every token-account size or rent figure. → The token program comes from the mint's owner. A hardcoded `TOKEN_PROGRAM_ID` derives the wrong address for a Token-2022 mint. Size and rent come from the mint's extension set, never 165 bytes.
- **Log parsing** — every read of `logMessages`. → An amount or identity parsed from logs is a hit: logs truncate, and any program the transaction calls can print the same line. The value comes from an event (`emit_cpi!`) or from account state.

## Pinned additions

A transaction decoder: a fixture of each version it opts into, asserting the fee and CU limit it reads. A fee builder: the v0 and v1 output for the same intent. A token address derivation: a Token-2022 mint. A resend path: a first send that lands late.
