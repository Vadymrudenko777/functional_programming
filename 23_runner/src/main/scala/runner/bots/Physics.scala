package runner.bots

import runner.*

// Правила руху з Engine, щоб усі боти рахували однаково
object Physics:

  // порядок, в якому пробуємо дії
  val priority: List[Action] =
    List(Action.KeepRunning, Action.Duck, Action.Jump, Action.MoveLeft, Action.MoveRight)

  // де опиниться герой після дії (вбік максимум на 1 смугу і завжди Running)
  def nextState(lane: Lane, action: Action): (Lane, Stance) = action match
    case Action.MoveLeft    => (lane.left.getOrElse(lane), Stance.Running)
    case Action.MoveRight   => (lane.right.getOrElse(lane), Stance.Running)
    case Action.Jump        => (lane, Stance.Jumping)
    case Action.Duck        => (lane, Stance.Ducking)
    case Action.KeepRunning => (lane, Stance.Running)

  // чи не вріжеться герой: біг - низ і середина, присід - низ, стрибок - верх
  def survives(slice: TunnelSlice, lane: Lane, stance: Stance): Boolean = stance match
    case Stance.Running => !slice.hasObstacleAt(lane, Height.Low) && !slice.hasObstacleAt(lane, Height.Mid)
    case Stance.Ducking => !slice.hasObstacleAt(lane, Height.Low)
    case Stance.Jumping => !slice.hasObstacleAt(lane, Height.High)

  // скільки монет збере в цій позиції
  def coins(slice: TunnelSlice, lane: Lane, stance: Stance): Int = stance match
    case Stance.Running =>
      slice.coinAt(lane, Height.Low).getOrElse(0) + slice.coinAt(lane, Height.Mid).getOrElse(0)
    case Stance.Jumping => slice.coinAt(lane, Height.High).getOrElse(0)
    case Stance.Ducking => slice.coinAt(lane, Height.Low).getOrElse(0)

  // дія безпечна, якщо переживемо найближчий зріз
  def isSafe(obs: Observation, action: Action): Boolean =
    obs.upcoming.headOption match
      case None => true
      case Some(slice) =>
        val (lane, stance) = nextState(obs.hero.lane, action)
        survives(slice, lane, stance)

  def safeActions(obs: Observation): List[Action] = priority.filter(a => isSafe(obs, a))
