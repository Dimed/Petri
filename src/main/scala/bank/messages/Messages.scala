package bank.messages

import akka.actor.typed.ActorRef

object Messages:

  sealed trait AccountCommand
  case class Deposit(
                      amount:  Int,
                      replyTo: ActorRef[AccountResponse]
                    ) extends AccountCommand

  case class Withdraw(
                       amount:  Int,
                       replyTo: ActorRef[AccountResponse]
                     ) extends AccountCommand

  case class GetBalance(
                         replyTo: ActorRef[AccountResponse]
                       ) extends AccountCommand

  case class LockAccount(
                          replyTo: ActorRef[AccountResponse]
                        ) extends AccountCommand

  case class UnlockAccount(
                            replyTo: ActorRef[AccountResponse]
                          ) extends AccountCommand

  sealed trait AccountResponse
  case class AccountLocked()                  extends AccountResponse
  case class AccountUnlocked()                extends AccountResponse
  case class WithdrawSuccess(newBalance: Int) extends AccountResponse
  case class DepositSuccess(newBalance: Int)  extends AccountResponse
  case class InsufficientFunds(balance: Int)  extends AccountResponse
  case class BalanceResponse(balance: Int)    extends AccountResponse

  sealed trait CoordinatorCommand
  case class Transfer(
                       fromId:  String,
                       toId:    String,
                       amount:  Int,
                       replyTo: ActorRef[TransferResponse]
                     ) extends CoordinatorCommand

  case class WithdrawResult(result: AccountResponse) extends CoordinatorCommand
  case class DepositResult(result: AccountResponse)  extends CoordinatorCommand

  sealed trait TransferResponse
  case class TransferSuccess(
                              fromId: String,
                              toId:   String,
                              amount: Int
                            ) extends TransferResponse

  case class TransferFailed(reason: String) extends TransferResponse

  sealed trait AuditCommand
  case class LogTransfer(
                          fromId:  String,
                          toId:    String,
                          amount:  Int,
                          success: Boolean
                        ) extends AuditCommand

  case class LogBalance(
                         accountId: String,
                         balance:   Int
                       ) extends AuditCommand