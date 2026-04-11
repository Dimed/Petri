package bank.petri


object PetriMain extends App:

  val net   = BankPetriNet.build()
  val space = StateSpaceExplorer.explore(net)


  PropertyChecker.report(space, net)


  println("=" * 50)
  println("   VÉRIFICATION LTL")
  println("=" * 50)
  println()

  val props = LTLChecker.BankProperties
  val ltlResults = List(
    ("Absence d'échec (¬P11 toujours)",     LTLChecker.verify(props.noDeadlock,          space, net.initial)),
    ("Vivacité (tout transfert termine)",    LTLChecker.verify(props.vivacite,            space, net.initial)),
    ("Exclusion mutuelle compte 1",          LTLChecker.verify(props.exclusionMutuelleC1, space, net.initial)),
    ("Exclusion mutuelle compte 2",          LTLChecker.verify(props.exclusionMutuelleC2, space, net.initial)),
    ("Progression vérification solde",       LTLChecker.verify(props.progressionVerif,    space, net.initial))
  )

  ltlResults.foreach { case (name, result) =>
    println(s"  [${if result then "✓" else "✗"}] $name")
  }
  println()


  println("=" * 50)
  println("   CHEMINS ATTEIGNABLES")
  println("=" * 50)
  println()


  val successState = space.allStates.find(_.get("p12") == 1)
  successState match
    case Some(s) =>
      StateSpaceExplorer.pathTo(space, net.initial, s) match
        case Some(path) =>
          println("  Chemin SUCCÈS :")
          path.foreach(t => println(s"    → ${t.name}"))
          println(s"    ✓ P12 atteint (Transfert OK)")
        case None =>
          println("  Chemin succès introuvable")
    case None =>
      println("  ✗ P12 jamais atteint — problème dans le réseau")

  println()


  val failState = space.allStates.find(_.get("p11") == 1)
  failState match
    case Some(s) =>
      StateSpaceExplorer.pathTo(space, net.initial, s) match
        case Some(path) =>
          println("  Chemin ÉCHEC :")
          path.foreach(t => println(s"    → ${t.name}"))
          println(s"    ✗ P11 atteint (Échec système)")
        case None =>
          println("  Chemin échec introuvable")
    case None =>
      println("  ✗ P11 jamais atteint — le réseau ne modélise pas l'échec")

  println()


  println("=" * 50)
  println("   RÉSUMÉ DE L'ESPACE D'ÉTATS")
  println("=" * 50)
  println()
  println(s"  Total états explorés : ${space.allStates.size}")
  println(s"  États deadlock       : ${space.deadlocks.size}")
  println(s"  Transitions totales  : ${net.transitions.size}")
  println(s"  Places totales       : ${net.places.size}")
  println()

  if space.deadlocks.nonEmpty then
    println("  ⚠ États de deadlock :")
    space.deadlocks.zipWithIndex.foreach { case (m, i) =>
      val active = m.tokens.filter(_._2 > 0).map { case (p, n) => s"$p=$n" }.mkString(", ")
      println(s"    [$i] $active")
    }
