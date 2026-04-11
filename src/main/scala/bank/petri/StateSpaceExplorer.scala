package bank.petri

import scala.collection.mutable


object StateSpaceExplorer:

  case class StateSpace(
    allStates:   Set[Marking],
    deadlocks:   Set[Marking],
    graph:       Map[Marking, List[(Transition, Marking)]]
  )

  def explore(net: PetriNet): StateSpace =
    val visited   = mutable.Set[Marking]()
    val queue     = mutable.Queue[Marking]()
    val deadlocks = mutable.Set[Marking]()
    val graph     = mutable.Map[Marking, List[(Transition, Marking)]]()

    queue.enqueue(net.initial)
    visited.add(net.initial)

    while queue.nonEmpty do
      val current  = queue.dequeue()
      val fireable = net.transitions.filter(current.enables)

      if fireable.isEmpty then
        deadlocks.add(current)
      else
        val successors = fireable.map { t =>
          val next = current.fire(t)
          if !visited.contains(next) then
            visited.add(next)
            queue.enqueue(next)
          (t, next)
        }
        graph(current) = successors

    StateSpace(
      allStates = visited.toSet,
      deadlocks = deadlocks.toSet,
      graph     = graph.toMap
    )

  def pathTo(
    space:   StateSpace,
    initial: Marking,
    target:  Marking
  ): Option[List[Transition]] =
    val prev  = mutable.Map[Marking, (Marking, Transition)]()
    val queue = mutable.Queue[Marking]()
    queue.enqueue(initial)

    while queue.nonEmpty && !prev.contains(target) do
      val current = queue.dequeue()
      space.graph.getOrElse(current, Nil).foreach { case (t, next) =>
        if !prev.contains(next) && next != initial then
          prev(next) = (current, t)
          queue.enqueue(next)
      }

    if !prev.contains(target) then None
    else
      var path = List.empty[Transition]
      var node = target
      while node != initial do
        val (parent, t) = prev(node)
        path = t :: path
        node = parent
      Some(path)
