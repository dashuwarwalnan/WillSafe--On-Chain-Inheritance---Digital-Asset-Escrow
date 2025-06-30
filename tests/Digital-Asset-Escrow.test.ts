import { assertEquals, assertStringIncludes } from 'https://deno.land/std/testing/asserts.ts';
import { Clarinet, Tx, Chain, Account, types } from './deps.ts';

Clarinet.test({
  name: "Ensures user registration works correctly",
  async fn(chain: Chain, accounts: Map<string, Account>) {
    const deployer = accounts.get("deployer")!;
    const heir1 = accounts.get("wallet_1")!;
    const heir2 = accounts.get("wallet_2")!;

    let block = chain.mineBlock([
      Tx.contractCall("Digital-Asset-Escrow", "register-user",
        [types.list([heir1.address, heir2.address]), types.list([types.uint(60), types.uint(40)])],
        deployer.address
      )
    ]);
    block.receipts[0].result.expectOk();
  },
});

Clarinet.test({
  name: "Ensures deposit and inheritance claim work",
  async fn(chain: Chain, accounts: Map<string, Account>) {
    const deployer = accounts.get("deployer")!;
    const heir = accounts.get("wallet_1")!;

    const block = chain.mineBlock([
      Tx.contractCall("Digital-Asset-Escrow", "register-user",
        [types.list([heir.address]), types.list([types.uint(100)])],
        deployer.address
      ),
      Tx.contractCall("Digital-Asset-Escrow", "deposit",
        [types.uint(1000000)],
        deployer.address
      )
    ]);

    chain.mineEmptyBlockUntil(5256001);

    let claimBlock = chain.mineBlock([
      Tx.contractCall("Digital-Asset-Escrow", "claim-inheritance",
        [deployer.address],
        heir.address
      )
    ]);
    claimBlock.receipts[0].result.expectOk();
  },
});
