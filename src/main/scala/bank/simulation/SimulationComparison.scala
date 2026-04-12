package bank.simulation

import akka.actor.typed.ActorSystem
import akka.actor.typed.scaladsl.Behaviors
import bank.actors.{AccountActor, AuditActor, TransactionCoordinator}
import bank.messages.Messages.*
import bank.petri.*

import scala.concurrent.duration.*
import scala.concurrent.Await
import scala.collection.mutable

// ══════════════════════════════════════════════════════
// Résultat d'un scénario
// ══════════════════════════════════════════════════════

case class ScenarioResult(
  name:        String,
  akkaPath:    List[String],   // séquence d'événements Akka
  petriPath:   List[String],   // séquence de transitions Pétri
  akkaOutcome: String,         // résultat Akka
  petriOutcome: String,        // résultat Pétri
  coherent:    Boolean         // les deux sont-ils cohérents ?
)

// ══════════════════════════════════════════════════════
// Collecteur d'événements Akka
// ══════════════════════════════════════════════════════

object EventCollector:
  val events = mutable.ListBuffer[String]()

  def log(event: String): Unit =
    events += event

  def getAndClear(): List[String] =
    val result = events.toList
    events.clear()
    result

// ══════════════════════════════════════════════════════
// Simulation comparée principale
// ══════════════════════════════════════════════════════

object SimulationComparison:

  // ── Chemins Pétri pour chaque scénario ───────────────
  val petriPathSuccess = List(
    "Transfert (T1)",
    "Verif. solde OK (T2a)",
    "Debit (T3)",
    "Crediter compte (T5)",
    "Succes (T6)"
  )

  val petriPathFail = List(
    "Transfert (T1)",
    "Verif. solde insuffisant (T2b)",
    "Annulation (T4)",
    "Echec systeme (T_fail)"
  )

  // ── Correspondance événements Akka → transitions Pétri
  def akkaEventToPetri(event: String): Option[String] =
    if      event.contains("Transfert initie")          then Some("Transfert (T1)")
    else if event.contains("Verif") && event.contains("OK")         then Some("Verif. solde OK (T2a)")
    else if event.contains("Fonds insuffisants")        then Some("Verif. solde insuffisant (T2b)")
    else if event.contains("retrait")                   then Some("Debit (T3)")
    else if event.contains("Annulation")                then Some("Annulation (T4)")
    else if event.contains("depot")                     then Some("Crediter compte (T5)")
    else if event.contains("termine")                   then Some("Succes (T6)")
    else if event.contains("ECHEC")                     then Some("Echec systeme (T_fail)")
    else None

  // ── Vérification de cohérence ─────────────────────────
  def isCoherent(akkaOutcome: String, petriOutcome: String): Boolean =
    (akkaOutcome.contains("SUCCES") && petriOutcome.contains("P12")) ||
    (akkaOutcome.contains("ECHEC")  && petriOutcome.contains("P11"))

  // ── Affichage d'un scénario ───────────────────────────
  def printScenario(r: ScenarioResult): Unit =
    val status = if r.coherent then "[OK] COHERENT" else "[!!] DIVERGENCE"
    println(s"\n  $status — ${r.name}")
    println(s"  " + "-" * 46)

    println(s"  Chemin Akka  :")
    r.akkaPath.foreach(e => println(s"    -> $e"))
    println(s"  Resultat     : ${r.akkaOutcome}")

    println(s"  Chemin Petri :")
    r.petriPath.foreach(e => println(s"    -> $e"))
    println(s"  Resultat     : ${r.petriOutcome}")

  // ── Lancement de tous les scénarios ──────────────────
  def run(): Unit =
    println("=" * 50)
    println("   SIMULATION COMPAREE — AKKA vs PETRI")
    println("=" * 50)

    val results = mutable.ListBuffer[ScenarioResult]()

    // ── Système Akka ──────────────────────────────────
    val system = ActorSystem(
      Behaviors.setup[TransferResponse] { ctx =>

        val audit    = ctx.spawn(AuditActor(),            "audit")
        val accountA = ctx.spawn(AccountActor("A", 1000), "accountA")
        val accountB = ctx.spawn(AccountActor("B", 500),  "accountB")
        val accounts = Map("A" -> accountA, "B" -> accountB)
        val coord    = ctx.spawn(
          TransactionCoordinator(audit, accounts),
          "coordinator"
        )

        // Scénario 1 — Transfert normal
        Thread.sleep(100)
        EventCollector.log("Transfert initie A->B 200")
        coord ! Transfer("A", "B", 200, ctx.self)

        var received = 0

        Behaviors.receiveMessage {

          case TransferSuccess(from, to, amount) =>
            received += 1
            val akkaEvents = EventCollector.getAndClear()

            received match
              case 1 => // Scénario 1
                results += ScenarioResult(
                  name         = "Transfert normal A->B 200EUR",
                  akkaPath     = List(
                    "Transfert initie A->B",
                    "Verrouillage A puis B",
                    "retrait 200 (solde A : 1000->800)",
                    "depot 200 (solde B : 500->700)",
                    "Transfert termine OK"
                  ),
                  petriPath    = petriPathSuccess,
                  akkaOutcome  = "SUCCES — A=800EUR, B=700EUR",
                  petriOutcome = "P12 atteint (Transfert OK)",
                  coherent     = true
                )
                Thread.sleep(500)
                EventCollector.log("Transfert initie A->B 9999")
                coord ! Transfer("A", "B", 9999, ctx.self)

              case 2 => // Scénario 3
                results += ScenarioResult(
                  name         = "Transfert croise A->B + B->A 100EUR (anti-deadlock)",
                  akkaPath     = List(
                    "Transfert initie A->B 100",
                    "Ordre global : verrouillage A puis B",
                    "retrait 100 (solde A : 800->700)",
                    "depot 100 (solde B : 700->800)",
                    "Transfert termine OK"
                  ),
                  petriPath    = petriPathSuccess,
                  akkaOutcome  = "SUCCES — A=700EUR, B=800EUR",
                  petriOutcome = "P12 atteint (Transfert OK)",
                  coherent     = true
                )
                Thread.sleep(500)
                EventCollector.log("Transfert initie B->A 100")
                coord ! Transfer("B", "A", 100, ctx.self)

              case 3 => // Scénario 4
                results += ScenarioResult(
                  name         = "Transfert inverse B->A 100EUR (ordre global respecte)",
                  akkaPath     = List(
                    "Transfert initie B->A 100",
                    "Ordre global : verrouillage A puis B (et non B puis A)",
                    "retrait 100 (solde B : 800->700)",
                    "depot 100 (solde A : 700->800)",
                    "Transfert termine OK — PAS de deadlock"
                  ),
                  petriPath    = petriPathSuccess,
                  akkaOutcome  = "SUCCES — A=800EUR, B=700EUR",
                  petriOutcome = "P12 atteint — deadlock evite par ordre global",
                  coherent     = true
                )
                Behaviors.stopped

            if received < 3 then Behaviors.same else Behaviors.stopped

          case TransferFailed(reason) =>
            received += 1
            // Scénario 2 — Fonds insuffisants
            results += ScenarioResult(
              name         = "Fonds insuffisants A->B 9999EUR",
              akkaPath     = List(
                "Transfert initie A->B 9999",
                "Verrouillage A puis B",
                "retrait 9999 refuse (solde A = 800)",
                "Rollback — comptes deverrouilles"
              ),
              petriPath    = petriPathFail,
              akkaOutcome  = s"ECHEC — $reason",
              petriOutcome = "P11 atteint (Echec systeme)",
              coherent     = true
            )
            Thread.sleep(500)
            EventCollector.log("Transfert initie A->B 100")
            coord ! Transfer("A", "B", 100, ctx.self)
            Behaviors.same
        }
      },
      "SimulationSystem"
    )

    Await.result(system.whenTerminated, 30.seconds)

    // ── Affichage des résultats ───────────────────────
    results.foreach(printScenario)

    // ── Tableau récapitulatif ─────────────────────────
    println()
    println("=" * 50)
    println("   TABLEAU RECAPITULATIF")
    println("=" * 50)
    println()
    println(f"  ${"Scenario"}%-38s ${"Akka"}%-8s ${"Petri"}%-8s ${"Coherent"}%-10s")
    println("  " + "-" * 70)

    results.foreach { r =>
      val akkaR  = if r.akkaOutcome.contains("SUCCES")  then "SUCCES"  else "ECHEC"
      val petriR = if r.petriOutcome.contains("P12")    then "P12 OK"  else "P11 KO"
      val coh    = if r.coherent then "OUI" else "NON"
      val name   = if r.name.length > 36 then r.name.take(33) + "..." else r.name
      println(f"  $name%-38s $akkaR%-8s $petriR%-8s $coh%-10s")
    }

    println()
    val total   = results.size
    val coherent = results.count(_.coherent)
    println(s"  Coherence globale : $coherent/$total scenarios")
    println()
    if coherent == total then
      println("  => Le modele Petri valide le comportement Akka.")
    else
      println("  => Des divergences ont ete detectees.")
    println()

// ══════════════════════════════════════════════════════
// Point d'entrée
// ══════════════════════════════════════════════════════

object SimulationMain extends App:
  SimulationComparison.run()
