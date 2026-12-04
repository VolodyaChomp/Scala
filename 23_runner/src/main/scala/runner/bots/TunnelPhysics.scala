package runner.bots

import runner.*

private[bots] object TunnelPhysics:

  val allActions: List[Action] = List(
    Action.KeepRunning,
    Action.Duck,
    Action.Jump,
    Action.MoveLeft,
    Action.MoveRight
  )

  def step(lane: Lane, action: Action): (Lane, Stance) =
    action match
      case Action.MoveLeft    => (lane.left.getOrElse(lane), Stance.Running)
      case Action.MoveRight   => (lane.right.getOrElse(lane), Stance.Running)
      case Action.Jump        => (lane, Stance.Jumping)
      case Action.Duck        => (lane, Stance.Ducking)
      case Action.KeepRunning => (lane, Stance.Running)

  def isValidMove(lane: Lane, action: Action): Boolean =
    action match
      case Action.MoveLeft  => lane.left.isDefined
      case Action.MoveRight => lane.right.isDefined
      case _                => true

  def isSafe(slice: TunnelSlice, lane: Lane, stance: Stance): Boolean =
    stance match
      case Stance.Running =>
        !slice.hasObstacleAt(lane, Height.Low) && !slice.hasObstacleAt(lane, Height.Mid)
      case Stance.Ducking =>
        !slice.hasObstacleAt(lane, Height.Low)
      case Stance.Jumping =>
        !slice.hasObstacleAt(lane, Height.High)

  def isActionSafe(slice: TunnelSlice, currentLane: Lane, action: Action): Boolean =
    val (nextLane, nextStance) = step(currentLane, action)
    isSafe(slice, nextLane, nextStance)

  def coinsCollected(slice: TunnelSlice, lane: Lane, stance: Stance): Int =
    stance match
      case Stance.Running =>
        slice.coinAt(lane, Height.Low).getOrElse(0) + slice.coinAt(lane, Height.Mid).getOrElse(0)
      case Stance.Ducking =>
        slice.coinAt(lane, Height.Low).getOrElse(0)
      case Stance.Jumping =>
        slice.coinAt(lane, Height.High).getOrElse(0)

  def safeReflexAction(observation: Observation): Action =
    observation.upcoming.headOption match
      case None => Action.KeepRunning
      case Some(nextSlice) =>
        val lane = observation.hero.lane
        val centerFirstActions = lane match
          case Lane.Left   => List(Action.KeepRunning, Action.Duck, Action.Jump, Action.MoveRight)
          case Lane.Right  => List(Action.KeepRunning, Action.Duck, Action.Jump, Action.MoveLeft)
          case Lane.Center => allActions

        centerFirstActions
          .find(act => isActionSafe(nextSlice, lane, act))
          .getOrElse(Action.KeepRunning)