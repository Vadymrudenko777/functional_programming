package runner.bots

import runner.*

class StrategicBot(seed: Long = 303L) extends CyberBot:

  override def name: String = "StrategicBot"

  import StrategicBot.{Dead, SurviveBonus, FallbackBonus}

  // скільки зрізів наперед дивимось: менше часу - менша глибина
  def depthFor(budgetNanos: Long, available: Int): Int =
    val d =
      if budgetNanos >= 10_000_000L then 8
      else if budgetNanos >= 1_000_000L then 5
      else if budgetNanos >= 100_000L then 4
      else 3 // навіть так видно пастку t+1 -> t+2
    math.min(d, available)

  // оцінка кожної дії; Dead = попереду глухий кут
  def scores(observation: Observation): List[(Action, Long)] =
    val depth = depthFor(observation.timeBudgetNanos, observation.upcoming.size)
    val horizon = observation.upcoming.take(depth)

    // рахуємо з кінця до початку: цінність смуги = вижив + монети + що буде далі
    val valueAfterHorizon: Map[Lane, Long] = Lane.values.toList.map(l => l -> 0L).toMap
    val laneValues: List[Map[Lane, Long]] =
      horizon.scanRight(valueAfterHorizon) { (slice, next) =>
        Lane.values.toList.map(l => l -> bestValue(slice, l, next)).toMap
      }
    val afterFirst = laneValues.drop(1).headOption.getOrElse(valueAfterHorizon)

    horizon.headOption match
      case None        => Physics.priority.map(a => a -> 0L)
      case Some(first) => Physics.priority.map(a => a -> actionValue(first, observation.hero.lane, a, afterFirst))

  override def decide(observation: Observation): Action = choose(scores(observation))

  // беремо дію з найбільшою оцінкою
  def choose(scored: List[(Action, Long)]): Action =
    val (bestAction, bestScore) = scored.maxBy(_._2)
    if bestScore <= Dead then Action.KeepRunning else bestAction

  // якщо врізались або далі тупик - Dead
  private def actionValue(slice: TunnelSlice, lane: Lane, action: Action, next: Map[Lane, Long]): Long =
    val (newLane, stance) = Physics.nextState(lane, action)
    if !Physics.survives(slice, newLane, stance) || next(newLane) <= Dead then Dead
    else SurviveBonus + Physics.coins(slice, newLane, stance) + next(newLane)

  // бонус смузі, де можна просто бігти - бо при таймауті Engine сам ставить KeepRunning
  private def bestValue(slice: TunnelSlice, lane: Lane, next: Map[Lane, Long]): Long =
    val best = Physics.priority.map(a => actionValue(slice, lane, a, next)).max
    if best > Dead && Physics.survives(slice, lane, Stance.Running) then best + FallbackBonus else best

object StrategicBot:
  val Dead: Long = Long.MinValue / 4
  val SurviveBonus: Long = 1000L // вижити важливіше за монети
  val FallbackBonus: Long = 300L
