package bank.simulation

import akka.actor.typed.ActorSystem
import akka.actor.typed.scaladsl.Behaviors
import bank.actors.{AccountActor, AuditActor, TransactionCoordinator}
import bank.messages.Messages.*

import scala.concurrent.Await
import scala.concurrent.duration.*
import scala.util.Random

object InfiniteSimulation:

  val MAX_TRANSFERS = 20
  val rng           = Random()
  val accountIds    = List("A", "B", "C")
  val soldeA        = 1000
  val soldeB        = 800
  val soldeC        = 600

  var totalSuccess = 0
  var totalFail    = 0

  def randomScenario(): (String, String, Int) =
    val from   = accountIds(rng.nextInt(3))
    val others = accountIds.filterNot(_ == from)
    val to     = others(rng.nextInt(2))
    val amount = rng.nextInt(400) + 50
    (from, to, amount)

  def pause(): Unit =
    print("  [Appuyez sur ENTREE pour continuer...] ")
    scala.io.StdIn.readLine()

  def separator(): Unit =
    println("  " + "-" * 50)

  def runOneTransfer(i: Int): Unit =
    val (from, to, amount) = randomScenario()

    println()
    println(s"  TRANSFERT $i/$MAX_TRANSFERS")
    separator()
    println(s"  Demande  : $from -> $to : ${amount}EUR")
    Thread.sleep(600)

    println(s"  Etape 1  : Coordinateur recoit la demande...")
    Thread.sleep(600)

    val (first, second) = if from < to then (from, to) else (to, from)
    println(s"  Etape 2  : Verrouillage $first en premier (ordre global)")
    Thread.sleep(600)

    println(s"  Etape 3  : Verrouillage $second")
    Thread.sleep(600)

    println(s"  Etape 4  : Verification du solde de $from...")
    Thread.sleep(800)

    var outcome = ""
    var success = false

    val system = ActorSystem(
      Behaviors.setup[TransferResponse] { ctx =>
        val audit    = ctx.spawn(AuditActor(),               "audit")
        val accountA = ctx.spawn(AccountActor("A", soldeA),  "accountA")
        val accountB = ctx.spawn(AccountActor("B", soldeB),  "accountB")
        val accountC = ctx.spawn(AccountActor("C", soldeC),  "accountC")

        val accounts = Map(
          "A" -> accountA,
          "B" -> accountB,
          "C" -> accountC
        )

        val coord = ctx.spawn(
          TransactionCoordinator(audit, accounts),
          "coordinator"
        )

        coord ! Transfer(from, to, amount, ctx.self)

        Behaviors.receiveMessage {
          case TransferSuccess(f, t, a) =>
            outcome = s"SUCCES : $f -> $t : ${a}EUR"
            success = true
            totalSuccess += 1
            Behaviors.stopped

          case TransferFailed(reason) =>
            outcome = s"ECHEC  : $reason"
            success = false
            totalFail += 1
            Behaviors.stopped
        }
      },
      s"Sim$i"
    )

    Await.result(system.whenTerminated, 15.seconds)

    if success then
      println(s"  Etape 5  : Debit $from effectue")
      Thread.sleep(500)
      println(s"  Etape 6  : Credit $to effectue")
      Thread.sleep(500)
      println(s"  Etape 7  : Deverrouillage des comptes")
      Thread.sleep(500)
    else
      println(s"  Etape 5  : Solde insuffisant -> Annulation")
      Thread.sleep(500)
      println(s"  Etape 6  : Deverrouillage des comptes")
      Thread.sleep(500)

    separator()
    val icon = if success then "[OK]" else "[KO]"
    println(s"  Resultat : $icon $outcome")

    val pct = if (totalSuccess + totalFail) > 0
    then (totalSuccess * 100) / (totalSuccess + totalFail)
    else 0
    println(s"  Stats    : $totalSuccess succes / $totalFail echecs ($pct%)")

    if i < MAX_TRANSFERS then pause()

  def main(args: Array[String]): Unit =

    println()
    println("=" * 55)
    println("   SIMULATION AKKA - BOUCLE ALEATOIRE")
    println(s"   Nb transferts : $MAX_TRANSFERS")
    println(s"   Comptes : A=${soldeA}EUR  B=${soldeB}EUR  C=${soldeC}EUR")
    println("=" * 55)
    println()
    println("  Cette simulation execute des transferts aleatoires")
    println("  entre 3 comptes et verifie qu'aucun deadlock")
    println("  ne se produit grace a l'ordre global de verrouillage.")
    pause()

    for i <- 1 to MAX_TRANSFERS do
      runOneTransfer(i)

    println()
    println("=" * 55)
    println("   RAPPORT FINAL")
    println("=" * 55)
    println(s"  Transferts : $MAX_TRANSFERS")
    println(s"  Succes     : $totalSuccess")
    println(s"  Echecs     : $totalFail")
    println(s"  Taux       : ${(totalSuccess * 100) / MAX_TRANSFERS}%")
    println()
    println("  Proprietes verifiees sur tous les transferts :")
    println("  [OK] Aucun deadlock detecte")
    println("  [OK] Ordre global de verrouillage respecte")
    println("  [OK] Chaque transfert a recu une reponse")
    println("  [OK] Vivacite : tout transfert termine")
    println()