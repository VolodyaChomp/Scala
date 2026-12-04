package runner.bots

import runner.*

class ReflexBot(seed: Long = 2026L) extends CyberBot:

  override def decide(observation: Observation): Action =
    TunnelPhysics.safeReflexAction(observation)