package runner.bots

import runner.*

class MajorityBot(val bots: List[CyberBot]) extends CyberBot:

  def this(seed: Long = 2026L) = this(List(
    new GreedyBot(seed + 101L),
    new ReflexBot(seed + 202L),
    new StrategicBot(seed + 303L)
  ))

  override def name: String = "MajorityEnsembleBot"

  private val FastPathNanos = 5_000_000L // менше 5 мс - питаємо тільки стратега

  // кому вірити при нічиї: стратег, потім рефлекс, жадібний останній
  private def trustRank(bot: CyberBot): Int = bot match
    case _: StrategicBot => 0
    case _: ReflexBot    => 1
    case _               => 2

  override def decide(observation: Observation): Action =
    if observation.timeBudgetNanos < FastPathNanos then
      // мало часу - один розрахунок замість трьох
      bots.collectFirst { case s: StrategicBot => s.decide(observation) }
        .orElse(bots.collectFirst { case r: ReflexBot => r.decide(observation) })
        .getOrElse(Action.KeepRunning)
    else
      // оцінки стратега рахуємо один раз і для голосу, і для перевірки
      val strategist = bots.collectFirst { case s: StrategicBot => s }
      val stratScores: Option[List[(Action, Long)]] = strategist.map(_.scores(observation))

      // голоси всіх ботів
      val votes: List[(CyberBot, Action)] = bots.map {
        case s: StrategicBot => s -> s.choose(stratScores.getOrElse(Nil))
        case b               => b -> b.decide(observation)
      }

      // Safety Veto: до підрахунку викидаємо дії, де врізаємось або далі тупик
      val deadEnds: Set[Action] = stratScores
        .map(_.collect { case (a, v) if v <= StrategicBot.Dead => a }.toSet)
        .getOrElse(Set.empty)
      def allowed(a: Action): Boolean = Physics.isSafe(observation, a) && !deadEnds.contains(a)
      val safeVotes = votes.filter { case (_, a) => allowed(a) }

      safeVotes match
        case Nil =>
          // всі голоси погані - робимо як каже стратег
          strategist.zip(stratScores).map((s, sc) => s.choose(sc))
            .getOrElse(Physics.safeActions(observation).headOption.getOrElse(Action.KeepRunning))
        case _ =>
          // рахуємо голоси тільки серед безпечних
          val counts: Map[Action, Int] = safeVotes.groupBy(_._2).view.mapValues(_.size).toMap
          val maxVotes = counts.values.max
          val leaders = counts.filter(_._2 == maxVotes).keySet

          if maxVotes >= 2 && leaders.size == 1 then leaders.head // є більшість
          else
            // нічия - беремо голос того, кому більше віримо
            safeVotes
              .filter { case (_, a) => leaders.contains(a) }
              .minBy { case (b, _) => trustRank(b) }
              ._2
