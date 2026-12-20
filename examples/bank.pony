"""
Accounts are actors, so each one handles its messages one at a time and
a transfer can never see an account half-updated.

Messages from different senders can arrive in any order: bob may report
his balance before alice's payment reaches him.
"""
use "collections"

actor Account
  let _name: String
  var _balance: U64

  new create(name: String, balance: U64) =>
    _name = name
    _balance = balance

  be withdraw(amount: U64, to: Account, ledger: Ledger) =>
    if amount <= _balance then
      _balance = _balance - amount
      to.deposit(amount, _name, ledger)
    else
      ledger.record(_name + " could not pay " + amount.string())
    end

  be deposit(amount: U64, from: String, ledger: Ledger) =>
    _balance = _balance + amount
    ledger.record(from + " paid " + _name + " " + amount.string())

  be report(ledger: Ledger) =>
    ledger.record(_name + " has " + _balance.string())

actor Ledger
  let _out: OutStream
  new create(out: OutStream) => _out = out
  be record(line: String) => _out.print(line)

actor Main
  new create(env: Env) =>
    let ledger = Ledger(env.out)
    let alice = Account("alice", 100)
    let bob = Account("bob", 20)
    alice.withdraw(30, bob, ledger)
    bob.withdraw(500, alice, ledger)
    alice.report(ledger)
    bob.report(ledger)
