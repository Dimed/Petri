package bank

import akka.actor.typed.ActorSystem
import akka.actor.typed.scaladsl.Behaviors
import bank.actors.{AccountActor, AuditActor, TransactionCoordinator}
import bank.messages.Messages.*

import scala.concurrent.duration.*
import scala.concurrent.Await

object Main extends App:

  val system = ActorSystem(
    Behaviors.setup[TransferResponse] { ctx =>

      val audit    = ctx.spawn(AuditActor(),            "audit")
      val accountA = ctx.spawn(AccountActor("A", 1000), "accountA")
      val accountB = ctx.spawn(AccountActor("B", 500),  "accountB")

      val accounts = Map(
        "A" -> accountA,
        "B" -> accountB
      )

      val coordinator = ctx.spawn(
        TransactionCoordinator(audit, accounts),
        "coordinator"
      )

      Thread.sleep(100)
      coordinator ! Transfer("A", "B", 200,  ctx.self)
      Thread.sleep(500)
      coordinator ! Transfer("A", "B", 9999, ctx.self)
      Thread.sleep(500)
      coordinator ! Transfer("A", "B", 100,  ctx.self)
      Thread.sleep(500)
      coordinator ! Transfer("B", "A", 100,  ctx.self)

      var received = 0
      val total    = 4

      Behaviors.receiveMessage {
        case TransferSuccess(from, to, amount) =>
          println(s"✓ Transfert $from→$to : $amount€ réussi")
          received += 1
          if received >= total then Behaviors.stopped else Behaviors.same

        case TransferFailed(reason) =>
          println(s"✗ Transfert échoué : $reason")
          received += 1
          if received >= total then Behaviors.stopped else Behaviors.same
      }
    },
    "BankSystem"
  )

  Await.result(system.whenTerminated, 30.seconds)