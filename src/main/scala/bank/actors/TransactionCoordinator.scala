package bank.actors

import akka.actor.typed.scaladsl.Behaviors
import akka.actor.typed.{ActorRef, Behavior}
import bank.messages.Messages.*

object TransactionCoordinator:

  type AccountRegistry = Map[String, ActorRef[AccountCommand]]

  case class TransferContext(
                              fromId:   String,
                              toId:     String,
                              amount:   Int,
                              fromRef:  ActorRef[AccountCommand],
                              toRef:    ActorRef[AccountCommand],
                              replyTo:  ActorRef[TransferResponse],
                              auditRef: ActorRef[AuditCommand],
                              accounts: AccountRegistry
                            )

  def apply(
             auditRef: ActorRef[AuditCommand],
             accounts: AccountRegistry
           ): Behavior[CoordinatorCommand] =
    idle(auditRef, accounts)

  private def idle(
                    auditRef: ActorRef[AuditCommand],
                    accounts: AccountRegistry
                  ): Behavior[CoordinatorCommand] =
    Behaviors.receive { (ctx, msg) =>
      msg match

        case Transfer(fromId, toId, amount, replyTo) =>
          (accounts.get(fromId), accounts.get(toId)) match

            case (Some(fromRef), Some(toRef)) =>
              ctx.log.info(s"Transfert initié : $fromId → $toId, montant=$amount€")

              val tc = TransferContext(fromId, toId, amount, fromRef, toRef, replyTo, auditRef, accounts)

              val (firstId, firstRef, secondId, secondRef) =
                if fromId < toId then (fromId, fromRef, toId, toRef)
                else (toId, toRef, fromId, fromRef)

              ctx.log.info(s"Verrouillage dans l'ordre : $firstId puis $secondId")

              val withdrawAdapter = ctx.messageAdapter[AccountResponse](WithdrawResult.apply)
              firstRef ! LockAccount(withdrawAdapter)
              waitingFirstLock(tc, firstId, firstRef, secondId, secondRef)

            case _ =>
              ctx.log.error(s"Compte introuvable : $fromId ou $toId")
              replyTo ! TransferFailed(s"Compte introuvable")
              Behaviors.same

        case _ => Behaviors.same
    }

  private def waitingFirstLock(
                                tc:        TransferContext,
                                firstId:   String,
                                firstRef:  ActorRef[AccountCommand],
                                secondId:  String,
                                secondRef: ActorRef[AccountCommand]
                              ): Behavior[CoordinatorCommand] =
    Behaviors.receive { (ctx, msg) =>
      msg match

        case WithdrawResult(AccountLocked()) =>
          ctx.log.info(s"$firstId verrouillé, verrouillage de $secondId...")
          val adapter = ctx.messageAdapter[AccountResponse](WithdrawResult.apply)
          secondRef ! LockAccount(adapter)
          waitingSecondLock(tc, firstRef, secondRef)

        case _ => Behaviors.same
    }

  private def waitingSecondLock(
                                 tc:        TransferContext,
                                 firstRef:  ActorRef[AccountCommand],
                                 secondRef: ActorRef[AccountCommand]
                               ): Behavior[CoordinatorCommand] =
    Behaviors.receive { (ctx, msg) =>
      msg match

        case WithdrawResult(AccountLocked()) =>
          ctx.log.info(s"Les deux comptes verrouillés → débit ${tc.fromId}")
          val adapter = ctx.messageAdapter[AccountResponse](WithdrawResult.apply)
          tc.fromRef ! Withdraw(tc.amount, adapter)
          waitingWithdraw(tc)

        case _ => Behaviors.same
    }

  private def waitingWithdraw(
                               tc: TransferContext
                             ): Behavior[CoordinatorCommand] =
    Behaviors.receive { (ctx, msg) =>
      msg match

        case WithdrawResult(WithdrawSuccess(_)) =>
          ctx.log.info(s"Débit ${tc.fromId} OK → crédit ${tc.toId}")
          val adapter = ctx.messageAdapter[AccountResponse](DepositResult.apply)
          tc.toRef ! Deposit(tc.amount, adapter)
          waitingDeposit(tc)

        case WithdrawResult(InsufficientFunds(balance)) =>
          ctx.log.warn(s"Fonds insuffisants sur ${tc.fromId} (solde=$balance€)")
          unlockBoth(ctx, tc)
          tc.replyTo ! TransferFailed(s"Fonds insuffisants : $balance€")
          tc.auditRef ! LogTransfer(tc.fromId, tc.toId, tc.amount, success = false)
          idle(tc.auditRef, tc.accounts)

        case _ => Behaviors.same
    }

  private def waitingDeposit(
                              tc: TransferContext
                            ): Behavior[CoordinatorCommand] =
    Behaviors.receive { (ctx, msg) =>
      msg match

        case DepositResult(DepositSuccess(_)) =>
          ctx.log.info(s"Transfert ${tc.fromId} → ${tc.toId} terminé ✓")
          unlockBoth(ctx, tc)
          tc.replyTo ! TransferSuccess(tc.fromId, tc.toId, tc.amount)
          tc.auditRef ! LogTransfer(tc.fromId, tc.toId, tc.amount, success = true)
          idle(tc.auditRef, Map(tc.fromId -> tc.fromRef, tc.toId -> tc.toRef))

        case _ => Behaviors.same
    }

  private def unlockBoth(
                          ctx: akka.actor.typed.scaladsl.ActorContext[CoordinatorCommand],
                          tc:  TransferContext
                        ): Unit =
    val adapter = ctx.messageAdapter[AccountResponse](WithdrawResult.apply)
    tc.fromRef ! UnlockAccount(adapter)
    tc.toRef   ! UnlockAccount(adapter)