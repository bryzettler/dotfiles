# Domain: Solana client

Off-chain code that builds, sends, fetches, or decodes Solana transactions. The program itself is `domain-solana.md`.

## Tooling

Run the **client grep** over the changed files:

```
rg -n 'maxSupportedTransactionVersion|max_supported_transaction_version|getTransaction|getBlock|blockSubscribe|ComputeBudget|[Pp]riorityFee|microLamports|setTransactionMessageCompute|[Ll]ookup[Tt]able|getLatestBlockhash|lastValidBlockHeight|heapSize|TOKEN_PROGRAM_ID|getAssociatedTokenAddress|findAssociatedTokenPda|get_associated_token_address|logMessages|log_messages|yellowstone'
```

In an Anchor repo, a change to the client or its tests still runs `anchor test`, as `domain-solana.md` names it.
