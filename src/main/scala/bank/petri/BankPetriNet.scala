package bank.petri

// ══════════════════════════════════════════════════════
// Réseau de Pétri — Système bancaire

//  P0  Requête de virement
//  P1  Compte 1 libre
//  P2  Compte 2 libre
//  P3  Transfert en attente
//  P4  Compte 1 verrouillé
//  P5  Compte 2 verrouillé
//  P6  Solde OK
//  P7  Solde insuffisant
//  P8  Compte débité
//  P9  Compte crédité
//  P10 Annulation transaction
//  P11 Échec système
//  P12 Transfert OK
//
//  T1  Transfert (init)
//  T2  Vérification solde
//  T3  Débit
//  T4  Annulation
//  T5  Créditer compte
//  T6  Succès
// ══════════════════════════════════════════════════════

object BankPetriNet:

  val places: List[Place] = List(
    Place("p0",  "Requête de virement"),
    Place("p1",  "Compte 1 libre"),
    Place("p2",  "Compte 2 libre"),
    Place("p3",  "Transfert en attente"),
    Place("p4",  "Compte 1 verrouillé"),
    Place("p5",  "Compte 2 verrouillé"),
    Place("p6",  "Solde OK"),
    Place("p7",  "Solde insuffisant"),
    Place("p8",  "Compte débité"),
    Place("p9",  "Compte crédité"),
    Place("p10", "Annulation transaction"),
    Place("p11", "Échec système"),
    Place("p12", "Transfert OK")
  )

  val transitions: List[Transition] = List(

    // T1 : Transfert initié
    // Consomme : P0 (requête), P1 (compte1 libre), P2 (compte2 libre)
    // Produit  : P3 (transfert en attente), P4 (compte1 verrouillé), P5 (compte2 verrouillé)
    Transition(
      id      = "t1",
      name    = "Transfert",
      inputs  = Map("p0" -> 1, "p1" -> 1, "p2" -> 1),
      outputs = Map("p3" -> 1, "p4" -> 1, "p5" -> 1)
    ),

    // T2a : Vérification solde — succès
    // Consomme : P3 (transfert en attente)
    // Produit  : P6 (solde OK)
    Transition(
      id      = "t2a",
      name    = "Vérif. solde OK",
      inputs  = Map("p3" -> 1),
      outputs = Map("p6" -> 1)
    ),

    // T2b : Vérification solde — échec
    // Consomme : P3 (transfert en attente)
    // Produit  : P7 (solde insuffisant)
    Transition(
      id      = "t2b",
      name    = "Vérif. solde insuffisant",
      inputs  = Map("p3" -> 1),
      outputs = Map("p7" -> 1)
    ),

    // T3 : Débit du compte source
    // Consomme : P6 (solde OK), P4 (compte1 verrouillé)
    // Produit  : P8 (compte débité)
    Transition(
      id      = "t3",
      name    = "Débit",
      inputs  = Map("p6" -> 1, "p4" -> 1),
      outputs = Map("p8" -> 1)
    ),

    // T4 : Annulation (solde insuffisant)
    // Consomme : P7 (solde insuffisant), P4 (compte1 verrouillé), P5 (compte2 verrouillé)
    // Produit  : P10 (annulation), P1 (libère compte1), P2 (libère compte2)
    Transition(
      id      = "t4",
      name    = "Annulation",
      inputs  = Map("p7" -> 1, "p4" -> 1, "p5" -> 1),
      outputs = Map("p10" -> 1, "p1" -> 1, "p2" -> 1)
    ),

    // T5 : Créditer le compte cible
    // Consomme : P8 (compte débité), P5 (compte2 verrouillé)
    // Produit  : P9 (compte crédité)
    Transition(
      id      = "t5",
      name    = "Créditer compte",
      inputs  = Map("p8" -> 1, "p5" -> 1),
      outputs = Map("p9" -> 1)
    ),

    // T6 : Succès — finalisation du transfert
    // Consomme : P9 (compte crédité)
    // Produit  : P12 (transfert OK), P1 (libère compte1), P2 (libère compte2)
    Transition(
      id      = "t6",
      name    = "Succès",
      inputs  = Map("p9" -> 1),
      outputs = Map("p12" -> 1, "p1" -> 1, "p2" -> 1)
    ),

    // T_fail : Échec système depuis annulation
    // Consomme : P10 (annulation)
    // Produit  : P11 (échec système)
    Transition(
      id      = "t_fail",
      name    = "Échec système",
      inputs  = Map("p10" -> 1),
      outputs = Map("p11" -> 1)
    )
  )

  // Marquage initial : 1 jeton dans P0, P1, P2
  // (coordinateur prêt, les deux comptes disponibles)
  val initialMarking: Marking = Marking(Map(
    "p0"  -> 1,   // une requête en attente
    "p1"  -> 1,   // compte 1 libre
    "p2"  -> 1,   // compte 2 libre
    "p3"  -> 0,
    "p4"  -> 0,
    "p5"  -> 0,
    "p6"  -> 0,
    "p7"  -> 0,
    "p8"  -> 0,
    "p9"  -> 0,
    "p10" -> 0,
    "p11" -> 0,
    "p12" -> 0
  ))

  def build(): PetriNet =
    PetriNet(places, transitions, initialMarking)
