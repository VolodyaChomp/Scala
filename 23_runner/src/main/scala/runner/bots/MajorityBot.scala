package runner.bots

import runner.*

class MajorityBot(val bots: List[CyberBot]) extends CyberBot:

  def this(seed: Long = 2026L) = this(List(
    new GreedyBot(seed + 101L),
    new ReflexBot(seed + 202L),
    new StrategicBot(seed + 303L)
  ))

  override def decide(observation: Observation): Action =
    if observation.timeBudgetNanos < 2_000L then
      TunnelPhysics.safeReflexAction(observation)
    else
      val heroLane = observation.hero.lane
      val rawVotes: List[(CyberBot, Action)] = bots.map(bot => bot -> bot.decide(observation))

      val immediateSafeVotes: List[(CyberBot, Action)] = observation.upcoming.headOption match
        case None => rawVotes
        case Some(nextSlice) =>
          rawVotes.filter { (_, action) =>
            TunnelPhysics.isValidMove(heroLane, action) &&
            TunnelPhysics.isActionSafe(nextSlice, heroLane, action)
          }

      val survivingRootActions: List[(Action, Int)] = StrategicBot.evaluateRootActions(observation)
      val nonDeadEndVotes: List[(CyberBot, Action)] =
        if survivingRootActions.isEmpty then immediateSafeVotes
        else
          val survivingSet = survivingRootActions.map(_._1).toSet
          val filtered = immediateSafeVotes.filter((_, act) => survivingSet.contains(act))
          if filtered.nonEmpty then filtered else immediateSafeVotes

      if nonDeadEndVotes.isEmpty then
        TunnelPhysics.safeReflexAction(observation)
      else
        val counts: Map[Action, Int] =
          nonDeadEndVotes.map(_._2).groupBy(identity).view.mapValues(_.size).toMap
        val (winnerAction, maxVotes) = counts.maxBy(_._2)

        if maxVotes >= 2 then winnerAction
        else
          nonDeadEndVotes.collectFirst { case (_: StrategicBot, act) => act }
            .orElse(nonDeadEndVotes.collectFirst { case (_: ReflexBot, act) => act })
            .getOrElse(nonDeadEndVotes.head._2)