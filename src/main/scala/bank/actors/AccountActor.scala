package bank.actors

import akka.actor.typed.Behavior
import akka.actor.typed.scaladsl.Behaviors
import bank.messages.Messages.*

object AccountActor:

  case class AccountState(
                           id:      String,
                           balance: Int,
                           locked:  Boolean = false
                         )

  def apply(id: String, initialBalance: Int): Behavior[AccountCommand] =
    active(AccountState(id, initialBalance))

  private def active(state: AccountState): Behavior[AccountCommand] =
    Behaviors.receive { (ctx, msg) =>
      msg match

        case LockAccount(replyTo) =>
          if state.locked then
            ctx.log.warn(s"[${state.id}] déjà verrouillé !")
            Behaviors.same
          else
            ctx.log.info(s"[${state.id}] verrouillé")
            replyTo ! AccountLocked()
            active(state.copy(locked = true))

        case UnlockAccount(replyTo) =>
          ctx.log.info(s"[${state.id}] déverrouillé")
          replyTo ! AccountUnlocked()
          active(state.copy(locked = false))

        case Withdraw(amount, replyTo) =>
          if state.balance >= amount then
            val newBalance = state.balance - amount
            ctx.log.info(s"[${state.id}] retrait $amount€ → solde=$newBalance€")
            replyTo ! WithdrawSuccess(newBalance)
            active(state.copy(balance = newBalance))
          else
            ctx.log.warn(s"[${state.id}] fonds insuffisants (solde=${state.balance}€, demande=$amount€)")
            replyTo ! InsufficientFunds(state.balance)
            Behaviors.same

        case Deposit(amount, replyTo) =>
          val newBalance = state.balance + amount
          ctx.log.info(s"[${state.id}] dépôt $amount€ → solde=$newBalance€")
          replyTo ! DepositSuccess(newBalance)
          active(state.copy(balance = newBalance))

        case GetBalance(replyTo) =>
          replyTo ! BalanceResponse(state.balance)
          Behaviors.same
    }