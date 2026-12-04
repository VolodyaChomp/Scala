package runner.bots

import runner.*

class GreedyBot(seed: Long = 2026L) extends CyberBot:

  override def decide(observation: Observation): Action =
    observation.upcoming.headOption match
      case None => Action.KeepRunning
      case Some(headSlice) =>
        val lane = observation.hero.lane
        val futureSlices = observation.upcoming.drop(1).take(4).toList

        val safeActions = TunnelPhysics.allActions
          .filter(act => TunnelPhysics.isValidMove(lane, act))
          .filter(act => TunnelPhysics.isActionSafe(headSlice, lane, act))

        safeActions
          .maxByOption { act =>
            val (nextLane, nextStance) = TunnelPhysics.step(lane, act)
            val immediateCoins = TunnelPhysics.coinsCollected(headSlice, nextLane, nextStance) * 120
            val futureCoins = scoreFutureCoins(nextLane, futureSlices)
            // Якщо монет поруч немає, тримаємося центру для швидкого доступу до всіх 3 смуг
            val centerPositioning = if nextLane == Lane.Center then 6 else 0
            val stayBonus = if act == Action.KeepRunning then 2 else 0
            immediateCoins + futureCoins + centerPositioning + stayBonus
          }
          .getOrElse(Action.KeepRunning)

  private def scoreFutureCoins(startLane: Lane, slices: List[TunnelSlice]): Int =
    slices.zipWithIndex.foldLeft((0, true)) { case ((acc, open), (slice, idx)) =>
      if !open then (acc, false)
      else
        val canPass =
          TunnelPhysics.isSafe(slice, startLane, Stance.Running) ||
          TunnelPhysics.isSafe(slice, startLane, Stance.Jumping) ||
          TunnelPhysics.isSafe(slice, startLane, Stance.Ducking)
        if !canPass then (acc, false)
        else
          val coins =
            slice.coinAt(startLane, Height.Low).getOrElse(0) +
            slice.coinAt(startLane, Height.Mid).getOrElse(0) +
            slice.coinAt(startLane, Height.High).getOrElse(0)
          (acc + (coins * 60) / (idx + 2), true)
    }._1