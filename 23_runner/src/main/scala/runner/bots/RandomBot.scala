package runner.bots

import runner.*

class RandomBot(_seed: Long = 42L) extends CyberBot:

  private val reflex = new ReflexBot()

  override def name: String = "DeterministicReflexFallback"

  override def decide(observation: Observation): Action =
    reflex.decide(observation)