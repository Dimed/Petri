package bank.petri


object PropertyChecker:

  def isDeadlockFree(space: StateSpaceExplorer.StateSpace): Boolean =
    space.deadlocks.isEmpty

  def isBounded(space: StateSpaceExplorer.StateSpace, k: Int): Boolean =
    space.allStates.forall { marking =>
      marking.tokens.values.forall(_ <= k)
    }

  def checkPInvariant(
    space:    StateSpaceExplorer.StateSpace,
    weights:  Map[String, Int],
    expected: Int
  ): Boolean =
    space.allStates.forall(_.checkInvariant(weights, expected))

  def isLive(
    space: StateSpaceExplorer.StateSpace,
    net:   PetriNet
  ): Boolean =
    net.transitions.forall { t =>
      space.allStates.exists(_.enables(t))
    }


  def isReachable(
    space:  StateSpaceExplorer.StateSpace,
    target: Marking
  ): Boolean =
    space.allStates.contains(target)

  def report(space: StateSpaceExplorer.StateSpace, net: PetriNet): Unit =
    println("=" * 50)
    println("   RAPPORT DE VÉRIFICATION — RÉSEAU DE PÉTRI")
    println("=" * 50)
    println()
    println(s"  États atteignables : ${space.allStates.size}")
    println(s"  Deadlocks détectés : ${space.deadlocks.size}")
    println()

    val dl = isDeadlockFree(space)
    println(s"  [${if dl then "✓" else "✗"}] Absence de deadlock")
    if !dl then
      println("      États bloquants :")
      space.deadlocks.foreach(m => println(s"      → $m"))

    val b = isBounded(space, k = 1)
    println(s"  [${if b then "✓" else "✗"}] Bornitude (k=1)")

    val inv = checkPInvariant(
      space,
      weights  = Map("p6" -> 1, "p7" -> 1),
      expected = 1
    )
    println(s"  [${if inv then "✓" else "✗"}] Exclusivité solde OK / insuffisant")

    val live = isLive(space, net)
    println(s"  [${if live then "✓" else "✗"}] Vivacité du réseau")

    println()


sealed trait LTLFormula
case class Atom(pred: Marking => Boolean)      extends LTLFormula
case class Not(f: LTLFormula)                  extends LTLFormula
case class And(f1: LTLFormula, f2: LTLFormula) extends LTLFormula
case class Or(f1: LTLFormula, f2: LTLFormula)  extends LTLFormula
case class G(f: LTLFormula)                    extends LTLFormula  // Globally
case class F(f: LTLFormula)                    extends LTLFormula  // Finally
case class U(f1: LTLFormula, f2: LTLFormula)   extends LTLFormula  // Until

object LTLChecker:

  def check(formula: LTLFormula, path: List[Marking]): Boolean =
    formula match
      case Atom(pred) =>
        path.headOption.exists(pred)

      case Not(f) =>
        !check(f, path)

      case And(f1, f2) =>
        check(f1, path) && check(f2, path)

      case Or(f1, f2) =>
        check(f1, path) || check(f2, path)

      case G(f) =>
        path.nonEmpty && path.forall(m => check(f, List(m)))

      case F(f) =>
        path.exists(m => check(f, List(m)))

      case U(f1, f2) =>
        path.indices.exists { i =>
          check(f2, List(path(i))) &&
          path.take(i).forall(m => check(f1, List(m)))
        }

  def verify(
    formula: LTLFormula,
    space:   StateSpaceExplorer.StateSpace,
    initial: Marking,
    maxDepth: Int = 30
  ): Boolean =
    generatePaths(space, initial, maxDepth)
      .forall(path => check(formula, path))

  private def generatePaths(
    space:    StateSpaceExplorer.StateSpace,
    initial:  Marking,
    maxDepth: Int
  ): List[List[Marking]] =
    def rec(
      current: Marking,
      depth:   Int,
      visited: Set[Marking]
    ): List[List[Marking]] =
      if depth == 0 || visited.contains(current) then List(List(current))
      else
        val succs = space.graph
          .getOrElse(current, Nil)
          .map(_._2)
          .filterNot(visited.contains)
        if succs.isEmpty then List(List(current))
        else succs.flatMap { next =>
          rec(next, depth - 1, visited + current).map(current :: _)
        }
    rec(initial, maxDepth, Set.empty)

  object BankProperties:

    val noDeadlock =
      G(Atom(m => m.get("p11") == 0))

    val vivacite =
      G(Atom(m =>
        (m.get("p6") == 0 && m.get("p7") == 0) ||
        (m.get("p12") == 1 || m.get("p11") == 1)
      ))

    val exclusionMutuelleC1 =
      G(Atom(m => m.get("p1") + m.get("p4") == 1))

    val exclusionMutuelleC2 =
      G(Atom(m => m.get("p2") + m.get("p5") == 1))

    val progressionVerif =
      G(Atom(m =>
        !(m.get("p4") == 1 && m.get("p5") == 1) ||
        m.get("p6") == 1 || m.get("p7") == 1
      ))
