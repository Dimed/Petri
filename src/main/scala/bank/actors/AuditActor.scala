package bank.actors

import akka.actor.typed.Behavior
import akka.actor.typed.scaladsl.Behaviors
import bank.messages.Messages.*

object AuditActor:

  def apply(): Behavior[AuditCommand] =
    Behaviors.receive { (ctx, msg) =>
      msg match

        case LogTransfer(fromId, toId, amount, success) =>
          val status = if success then "✓ SUCCÈS" else "✗ ÉCHEC"
          ctx.log.info(s"[AUDIT] $fromId → $toId : $amount€ — $status")
          Behaviors.same

        case LogBalance(accountId, balance) =>
          ctx.log.info(s"[AUDIT] Compte $accountId : solde=$balance€")
          Behaviors.same
    }