package bank.petri

case class Place(id: String, name: String)

case class Transition(
  id:      String,
  name:    String,
  inputs:  Map[String, Int],  
  outputs: Map[String, Int]  
)

case class Marking(tokens: Map[String, Int]):

  def get(placeId: String): Int =
    tokens.getOrElse(placeId, 0)

  def enables(t: Transition): Boolean =
    t.inputs.forall { case (p, needed) => get(p) >= needed }

  def fire(t: Transition): Marking =
    val newTokens = tokens.map { case (p, n) =>
      p -> (n - t.inputs.getOrElse(p, 0) + t.outputs.getOrElse(p, 0))
    }
    Marking(newTokens)

  def checkInvariant(weights: Map[String, Int], expected: Int): Boolean =
    weights.foldLeft(0) { case (acc, (p, w)) => acc + w * get(p) } == expected

case class PetriNet(
  places:      List[Place],
  transitions: List[Transition],
  initial:     Marking
)
