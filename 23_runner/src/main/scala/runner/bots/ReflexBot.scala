package runner.bots

import runner.*

class ReflexBot(seed: Long = 202L) extends CyberBot:

  override def name: String = "ReflexBot"

  override def decide(observation: Observation): Action =
    val lane = observation.hero.lane

    observation.upcoming match
      case Nil => Action.KeepRunning

      case slice :: rest =>
        val low  = slice.hasObstacleAt(lane, Height.Low)
        val mid  = slice.hasObstacleAt(lane, Height.Mid)
        val high = slice.hasObstacleAt(lane, Height.High)

        if !low && !mid then Action.KeepRunning // шлях вільний
        else if !low then Action.Duck           // перешкода посередині
        else if !high then Action.Jump          // бар'єр на землі
        else changeLane(slice, rest, lane)      // Low + High або стіна

  private def canEnter(slice: TunnelSlice, lane: Lane): Boolean =
    !slice.hasObstacleAt(lane, Height.Low) && !slice.hasObstacleAt(lane, Height.Mid)

  private def isWall(slice: TunnelSlice, lane: Lane): Boolean =
    Height.values.forall(h => slice.hasObstacleAt(lane, h))

  private def changeLane(slice: TunnelSlice, rest: List[TunnelSlice], lane: Lane): Action =
    val moves: List[(Action, Lane)] =
      List(Action.MoveLeft -> lane.left, Action.MoveRight -> lane.right)
        .collect { case (action, Some(target)) => (action, target) }

    val safeMoves = moves.filter { case (_, target) => canEnter(slice, target) }

    val nextSlice = rest.headOption
    val sorted = safeMoves.sortBy { case (_, target) =>
      nextSlice.exists(s => isWall(s, target))
    }

    sorted.headOption.map(_._1).getOrElse(Action.KeepRunning)
