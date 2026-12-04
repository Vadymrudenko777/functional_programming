package runner.bots

import runner.*

class GreedyBot(seed: Long = 101L) extends CyberBot:

  override def name: String = "GreedyBot"

  override def decide(observation: Observation): Action =
    // спочатку прибираємо всі небезпечні дії
    val safe = Physics.safeActions(observation)
    safe match
      case Nil => Action.KeepRunning
      case _   => safe.maxBy(a => value(observation, a)) // серед безпечних - де більше монет

  // монети зараз важать більше, плюс трохи за монети на наступному кроці в тій же смузі
  private def value(obs: Observation, action: Action): Int =
    val (lane, stance) = Physics.nextState(obs.hero.lane, action)
    val now  = obs.upcoming.headOption.map(s => Physics.coins(s, lane, stance)).getOrElse(0)
    val next = obs.upcoming.drop(1).headOption
      .map(s => Height.values.toList.flatMap(h => s.coinAt(lane, h)).sum)
      .getOrElse(0)
    now * 10 + next
