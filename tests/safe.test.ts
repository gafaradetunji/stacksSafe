import { describe, expect, it } from "vitest";
import { Cl } from "@stacks/transactions";

const accounts = simnet.getAccounts();
const deployer = accounts.get("deployer")!;
const wallet1 = accounts.get("wallet_1")!;
const wallet2 = accounts.get("wallet_2")!;

describe("Savings Safe Contract Tests", () => {

  it("allows creating a savings plan with target and strict mode", () => {
    const lockDuration = 100;
    const targetAmount = 5000000;
    const allowEmergency = true;

    const { result } = simnet.callPublicFn(
      "safe",
      "create-savings-plan",
      [
        Cl.uint(lockDuration),
        Cl.uint(targetAmount),
        Cl.bool(allowEmergency)
      ],
      wallet1
    );

    // Plan ID 1
    expect(result).toBeOk(Cl.uint(1));
  });

  it("allows deposit into a plan", () => {
    // Create plan first
    const countBefore = Number((simnet.getDataVar("safe", "plan-counter") as any).value);
    simnet.callPublicFn("safe", "create-savings-plan", [Cl.uint(100), Cl.uint(100), Cl.bool(true)], wallet1);
    const planId = countBefore + 1;

    const amount = 1000000;

    const { result } = simnet.callPublicFn(
      "safe",
      "deposit",
      [Cl.uint(planId), Cl.uint(amount)],
      wallet1
    );

    expect(result).toBeOk(Cl.bool(true));

    const plan = simnet.callReadOnlyFn("safe", "get-plan", [Cl.uint(planId)], wallet1).result;
    expect(plan).toBeSome(expect.anything()); // Just check it exists first
    const planValue = (plan as any).value;
    const planTuple = planValue.value || planValue.data;
    expect(planTuple["balance"]).toEqual(Cl.uint(amount));
  });

  it("calculates penalty on early withdrawal when allowed", () => {
    // Create plan
    const countBefore = Number((simnet.getDataVar("safe", "plan-counter") as any).value);
    simnet.callPublicFn("safe", "create-savings-plan", [Cl.uint(100), Cl.uint(100), Cl.bool(true)], wallet1);
    const planId = countBefore + 1;

    const amount = 1000000;
    simnet.callPublicFn("safe", "deposit", [Cl.uint(planId), Cl.uint(amount)], wallet1);

    // 5% penalty = 50000. Expected return 950000.
    const expectedAmount = 950000;

    const { result } = simnet.callPublicFn(
      "safe",
      "withdraw",
      [Cl.uint(planId)],
      wallet1
    );

    // Should succeed with penalty
    expect(result).toBeOk(Cl.uint(expectedAmount));
  });

  it("prevents early withdrawal when strict mode is on", () => {
    // Create strict plan
    const countBefore = Number((simnet.getDataVar("safe", "plan-counter") as any).value);
    simnet.callPublicFn(
      "safe",
      "create-savings-plan",
      [
        Cl.uint(100),
        Cl.uint(100),
        Cl.bool(false) // Strict mode
      ],
      wallet1
    );
    const planId = countBefore + 1;

    // Deposit
    simnet.callPublicFn("safe", "deposit", [Cl.uint(planId), Cl.uint(100)], wallet1);

    // Attempt withdraw
    const { result: withdrawResult } = simnet.callPublicFn(
      "safe",
      "withdraw",
      [Cl.uint(planId)],
      wallet1
    );

    // Should fail with ERR-LOCKED-STRICT (u107)
    expect(withdrawResult).toBeErr(Cl.uint(107));
  });

  it("allows extending lock duration", () => {
    // Create plan
    const countBefore = Number((simnet.getDataVar("safe", "plan-counter") as any).value);
    simnet.callPublicFn("safe", "create-savings-plan", [Cl.uint(100), Cl.uint(100), Cl.bool(true)], wallet1);
    const planId = countBefore + 1;

    const extendBy = 50;
    const { result } = simnet.callPublicFn(
      "safe",
      "extend-lock",
      [Cl.uint(planId), Cl.uint(extendBy)],
      wallet1
    );

    expect(result).toBeOk(Cl.bool(true));

    const plan = simnet.callReadOnlyFn("safe", "get-plan", [Cl.uint(planId)], wallet1).result;
    expect(plan).toBeSome(expect.anything());
    const planTuple = (plan as any).value.value || (plan as any).value.data;
    // initial 100 + 50 = 150
    expect(planTuple["lock-duration"]).toEqual(Cl.uint(150));
  });

  it("returns APY estimate", () => {
    const { result } = simnet.callReadOnlyFn("safe", "get-apy-estimate", [], wallet1);
    expect(result).toBeOk(Cl.uint(600));
  });

  it("supports group creation and deposits", () => {
    const groupName = "Test Group";
    const { result: createResult } = simnet.callPublicFn(
      "safe",
      "create-group",
      [Cl.stringAscii(groupName)],
      wallet1
    );
    expect(createResult).toBeOk(Cl.uint(1));

    const groupId = 1;
    const amount = 1000;
    const { result: depositResult } = simnet.callPublicFn(
      "safe",
      "deposit-group",
      [Cl.uint(groupId), Cl.uint(amount)],
      wallet1
    );
    expect(depositResult).toBeOk(Cl.bool(true));
  });

});
