package runner.bots

import runner.*

private[bots] final case class LaneScores(left: Int, center: Int, right: Int):
  def forLane(lane: Lane): Int = lane match
    case Lane.Left   => left
    case Lane.Center => center
    case Lane.Right  => right

object StrategicBot:
  private val Dead: Int = -1_000_000_000

  def evaluateRootActions(observation: Observation): List[(Action, Int)] =
    val horizon = horizonForBudget(observation.timeBudgetNanos)
    val slices = observation.upcoming.take(horizon).toList

    slices match
      case Nil => List(Action.KeepRunning -> 0)
      case headSlice :: tailSlices =>
        val terminal = tailSlices.lastOption match
          case Some(lastSlice) =>
            LaneScores(
              left   = 5 + openStancesBonus(lastSlice, Lane.Left),
              center = 18 + openStancesBonus(lastSlice, Lane.Center),
              right  = 5 + openStancesBonus(lastSlice, Lane.Right)
            )
          case None =>
            LaneScores(left = 5, center = 18, right = 5)

        val futureScores: LaneScores =
          tailSlices.foldRight(terminal) { (slice, next) =>
            LaneScores(
              left   = bestLaneScore(slice, Lane.Left, next),
              center = bestLaneScore(slice, Lane.Center, next),
              right  = bestLaneScore(slice, Lane.Right, next)
            )
          }

        val heroLane = observation.hero.lane
        TunnelPhysics.allActions
          .filter(act => TunnelPhysics.isValidMove(heroLane, act))
          .flatMap { act =>
            val (nextLane, nextStance) = TunnelPhysics.step(heroLane, act)
            if TunnelPhysics.isActionSafe(headSlice, heroLane, act) then
              val tailVal = futureScores.forLane(nextLane)
              if tailVal <= Dead / 2 then None
              else
                val coins = TunnelPhysics.coinsCollected(headSlice, nextLane, nextStance) * 120
                val stability = if act == Action.KeepRunning then 1 else 0
                Some(act -> (coins + tailVal + stability))
            else None
          }

  private def bestLaneScore(slice: TunnelSlice, lane: Lane, next: LaneScores): Int =
    val stayNext = next.forLane(lane)
    val stayBest =
      if stayNext <= Dead / 2 then Dead
      else
        val runScore =
          if TunnelPhysics.isSafe(slice, lane, Stance.Running) then
            TunnelPhysics.coinsCollected(slice, lane, Stance.Running) * 120 + stayNext + 1
          else Dead
        val jumpScore =
          if TunnelPhysics.isSafe(slice, lane, Stance.Jumping) then
            TunnelPhysics.coinsCollected(slice, lane, Stance.Jumping) * 120 + stayNext
          else Dead
        val duckScore =
          if TunnelPhysics.isSafe(slice, lane, Stance.Ducking) then
            TunnelPhysics.coinsCollected(slice, lane, Stance.Ducking) * 120 + stayNext
          else Dead
        math.max(runScore, math.max(jumpScore, duckScore))

    val leftBest = lane.left match
      case Some(lLane) if next.forLane(lLane) > Dead / 2 && TunnelPhysics.isSafe(slice, lLane, Stance.Running) =>
        TunnelPhysics.coinsCollected(slice, lLane, Stance.Running) * 120 + next.forLane(lLane)
      case _ => Dead

    val rightBest = lane.right match
      case Some(rLane) if next.forLane(rLane) > Dead / 2 && TunnelPhysics.isSafe(slice, rLane, Stance.Running) =>
        TunnelPhysics.coinsCollected(slice, rLane, Stance.Running) * 120 + next.forLane(rLane)
      case _ => Dead

    math.max(stayBest, math.max(leftBest, rightBest))

  private def openStancesBonus(slice: TunnelSlice, lane: Lane): Int =
    val r = if TunnelPhysics.isSafe(slice, lane, Stance.Running) then 4 else 0
    val j = if TunnelPhysics.isSafe(slice, lane, Stance.Jumping) then 3 else 0
    val d = if TunnelPhysics.isSafe(slice, lane, Stance.Ducking) then 3 else 0
    r + j + d

  private def horizonForBudget(timeBudgetNanos: Long): Int =
    if timeBudgetNanos < 2_500L then 1
    else if timeBudgetNanos < 8_000L then 2
    else if timeBudgetNanos < 25_000L then 3
    else if timeBudgetNanos < 100_000L then 4
    else 6

class StrategicBot(seed: Long = 2026L) extends CyberBot:

  override def decide(observation: Observation): Action =
    StrategicBot.evaluateRootActions(observation)
      .maxByOption(_._2)
      .map(_._1)
      .getOrElse(TunnelPhysics.safeReflexAction(observation))