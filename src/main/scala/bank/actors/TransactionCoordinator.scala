package bank.actors

import akka.actor.typed.scaladsl.Behaviors
import akka.actor.typed.{ActorRef, Behavior}
import bank.messages.Messages.*

object TransactionCoordinator:

  type AccountRegistry = Map[String, ActorRef[AccountCommand]]

  sealed trait Phase
  case object Idle                extends Phase
  case object WaitingFirstLock    extends Phase
  case object WaitingSecondLock   extends Phase
  case object WaitingWithdraw     extends Phase
  case object WaitingDeposit      extends Phase

  case class State(
                    phase:      Phase                          = Idle,
                    fromId:     String                         = "",
                    toId:       String                         = "",
                    amount:     Int                            = 0,
                    fromRef:    Option[ActorRef[AccountCommand]] = None,
                    toRef:      Option[ActorRef[AccountCommand]] = None,
                    firstId:    String                         = "",
                    firstRef:   Option[ActorRef[AccountCommand]] = None,
                    secondId:   String                         = "",
                    secondRef:  Option[ActorRef[AccountCommand]] = None,
                    replyTo:    Option[ActorRef[TransferResponse]] = None,
                    auditRef:   ActorRef[AuditCommand],
                    accounts:   AccountRegistry
                  )

  def apply(
             auditRef: ActorRef[AuditCommand],
             accounts: AccountRegistry
           ): Behavior[CoordinatorCommand] =
    handle(State(auditRef = auditRef, accounts = accounts))

  private def handle(state: State): Behavior[CoordinatorCommand] =
    Behaviors.receive { (ctx, msg) =>

      state.phase match

        // ── IDLE : attend un transfert ──────────────────
        case Idle =>
          msg match
            case Transfer(fromId, toId, amount, replyTo) =>
              (state.accounts.get(fromId), state.accounts.get(toId)) match
                case (Some(fromRef), Some(toRef)) =>
                  ctx.log.info(s"Transfert initie : $fromId -> $toId, montant=$amount")

                  val (firstId, firstRef, secondId, secondRef) =
                    if fromId < toId then (fromId, fromRef, toId, toRef)
                    else (toId, toRef, fromId, fromRef)

                  ctx.log.info(s"Verrouillage dans l'ordre : $firstId puis $secondId")

                  val adapter = ctx.messageAdapter[AccountResponse](WithdrawResult.apply)
                  firstRef ! LockAccount(adapter)

                  handle(state.copy(
                    phase     = WaitingFirstLock,
                    fromId    = fromId,
                    toId      = toId,
                    amount    = amount,
                    fromRef   = Some(fromRef),
                    toRef     = Some(toRef),
                    firstId   = firstId,
                    firstRef  = Some(firstRef),
                    secondId  = secondId,
                    secondRef = Some(secondRef),
                    replyTo   = Some(replyTo)
                  ))

                case _ =>
                  ctx.log.error(s"Compte introuvable : $fromId ou $toId")
                  replyTo ! TransferFailed("Compte introuvable")
                  Behaviors.same

            case _ => Behaviors.same

        // ── WAITING FIRST LOCK ──────────────────────────
        case WaitingFirstLock =>
          msg match
            case WithdrawResult(AccountLocked()) =>
              ctx.log.info(s"${state.firstId} verrouille, verrouillage de ${state.secondId}...")
              val adapter = ctx.messageAdapter[AccountResponse](WithdrawResult.apply)
              state.secondRef.get ! LockAccount(adapter)
              handle(state.copy(phase = WaitingSecondLock))

            case _ => Behaviors.same

        // ── WAITING SECOND LOCK ─────────────────────────
        case WaitingSecondLock =>
          msg match
            case WithdrawResult(AccountLocked()) =>
              ctx.log.info(s"Les deux comptes verrouilles -> debit ${state.fromId}")
              val adapter = ctx.messageAdapter[AccountResponse](WithdrawResult.apply)
              state.fromRef.get ! Withdraw(state.amount, adapter)
              handle(state.copy(phase = WaitingWithdraw))

            case _ => Behaviors.same

        // ── WAITING WITHDRAW ────────────────────────────
        case WaitingWithdraw =>
          msg match
            case WithdrawResult(WithdrawSuccess(_)) =>
              ctx.log.info(s"Debit ${state.fromId} OK -> credit ${state.toId}")
              val adapter = ctx.messageAdapter[AccountResponse](DepositResult.apply)
              state.toRef.get ! Deposit(state.amount, adapter)
              handle(state.copy(phase = WaitingDeposit))

            case WithdrawResult(InsufficientFunds(balance)) =>
              ctx.log.warn(s"Fonds insuffisants sur ${state.fromId} (solde=$balance)")
              unlock(ctx, state)
              state.replyTo.get ! TransferFailed(s"Fonds insuffisants : $balance")
              state.auditRef ! LogTransfer(state.fromId, state.toId, state.amount, success = false)
              handle(state.copy(phase = Idle))

            case _ => Behaviors.same

        // ── WAITING DEPOSIT ─────────────────────────────
        case WaitingDeposit =>
          msg match
            case DepositResult(DepositSuccess(_)) =>
              ctx.log.info(s"Transfert ${state.fromId} -> ${state.toId} termine OK")
              unlock(ctx, state)
              state.replyTo.get ! TransferSuccess(state.fromId, state.toId, state.amount)
              state.auditRef ! LogTransfer(state.fromId, state.toId, state.amount, success = true)
              handle(state.copy(phase = Idle))

            case _ => Behaviors.same
    }

  private def unlock(
                      ctx:   akka.actor.typed.scaladsl.ActorContext[CoordinatorCommand],
                      state: State
                    ): Unit =
    val adapter = ctx.messageAdapter[AccountResponse](WithdrawResult.apply)
    state.fromRef.foreach(_ ! UnlockAccount(adapter))
    state.toRef.foreach(_   ! UnlockAccount(adapter))