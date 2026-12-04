package runner.bots

import runner.*

class ReflexBot(seed: Long = 202L) extends CyberBot:

  override def name: String = "ReflexBot"

  // дивимось тільки на наступний зріз і беремо першу безпечну дію
  override def decide(observation: Observation): Action =
    Physics.priority.find(a => Physics.isSafe(observation, a)).getOrElse(Action.KeepRunning)
