import { Clarinet, Tx, Chain, Account, types } from 'https://deno.land/x/clarinet@v1.0.0/index.ts';
import { assertEquals } from 'https://deno.land/std@0.90.0/testing/asserts.ts';

Clarinet.test({
  name: "Can register vendor successfully",
  async fn(chain: Chain, accounts: Map<string, Account>) {
    const deployer = accounts.get('deployer')!;
    const vendor = accounts.get('wallet_1')!;

    let block = chain.mineBlock([
      Tx.contractCall('Store-Credit-Token-System', 'register-vendor', [
        types.ascii("Test Store"),
        types.uint(5000)
      ], vendor.address)
    ]);

    assertEquals(block.receipts.length, 1);
    assertEquals(block.receipts[0].result, '(ok true)');

    let vendorInfo = chain.callReadOnlyFn('Store-Credit-Token-System', 'get-vendor-info', [
      types.principal(vendor.address)
    ], deployer.address);

    assertEquals(vendorInfo.result.includes('Test Store'), true);
  }
});

Clarinet.test({
  name: "Cannot register vendor with invalid parameters",
  async fn(chain: Chain, accounts: Map<string, Account>) {
    const vendor = accounts.get('wallet_1')!;

    let block = chain.mineBlock([
      Tx.contractCall('Store-Credit-Token-System', 'register-vendor', [
        types.ascii(""),
        types.uint(5000)
      ], vendor.address)
    ]);

    assertEquals(block.receipts[0].result, '(err u102)');

    block = chain.mineBlock([
      Tx.contractCall('Store-Credit-Token-System', 'register-vendor', [
        types.ascii("Test Store"),
        types.uint(50)
      ], vendor.address)
    ]);

    assertEquals(block.receipts[0].result, '(err u102)');
  }
});

Clarinet.test({
  name: "Can issue and redeem credits",
  async fn(chain: Chain, accounts: Map<string, Account>) {
    const vendor = accounts.get('wallet_1')!;
    const customer = accounts.get('wallet_2')!;

    chain.mineBlock([
      Tx.contractCall('Store-Credit-Token-System', 'register-vendor', [
        types.ascii("Test Store"),
        types.uint(5000)
      ], vendor.address)
    ]);

    let block = chain.mineBlock([
      Tx.contractCall('Store-Credit-Token-System', 'issue-credit', [
        types.principal(customer.address),
        types.uint(1000),
        types.uint(144)
      ], vendor.address)
    ]);

    assertEquals(block.receipts[0].result.includes('ok'), true);

    let balance = chain.callReadOnlyFn('Store-Credit-Token-System', 'get-balance', [
      types.principal(customer.address)
    ], vendor.address);

    assertEquals(balance.result, 'u975');

    block = chain.mineBlock([
      Tx.contractCall('Store-Credit-Token-System', 'redeem-credit', [
        types.principal(vendor.address),
        types.uint(500)
      ], customer.address)
    ]);

    assertEquals(block.receipts[0].result, '(ok u500)');
  }
});

Clarinet.test({
  name: "Can transfer credits between users",
  async fn(chain: Chain, accounts: Map<string, Account>) {
    const vendor = accounts.get('wallet_1')!;
    const customer1 = accounts.get('wallet_2')!;
    const customer2 = accounts.get('wallet_3')!;

    chain.mineBlock([
      Tx.contractCall('Store-Credit-Token-System', 'register-vendor', [
        types.ascii("Test Store"),
        types.uint(5000)
      ], vendor.address)
    ]);

    chain.mineBlock([
      Tx.contractCall('Store-Credit-Token-System', 'issue-credit', [
        types.principal(customer1.address),
        types.uint(1000),
        types.uint(144)
      ], vendor.address)
    ]);

    let block = chain.mineBlock([
      Tx.contractCall('Store-Credit-Token-System', 'transfer-credit', [
        types.principal(customer2.address),
        types.principal(vendor.address),
        types.uint(300)
      ], customer1.address)
    ]);

    assertEquals(block.receipts[0].result, '(ok u300)');

    let balance1 = chain.callReadOnlyFn('Store-Credit-Token-System', 'get-balance', [
      types.principal(customer1.address)
    ], vendor.address);

    let balance2 = chain.callReadOnlyFn('Store-Credit-Token-System', 'get-balance', [
      types.principal(customer2.address)
    ], vendor.address);

    assertEquals(balance1.result, 'u675');
    assertEquals(balance2.result, 'u300');
  }
});

Clarinet.test({
  name: "Prevents unauthorized operations",
  async fn(chain: Chain, accounts: Map<string, Account>) {
    const deployer = accounts.get('deployer')!;
    const
