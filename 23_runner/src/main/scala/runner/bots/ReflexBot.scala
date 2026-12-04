package runner.bots

import runner.*

class ReflexBot(seed: Long = 202L) extends CyberBot:
  override def name: String = "ReflexBot"

  override def decide(observation: Observation): Action =
    observation.upcoming.headOption match
      case None => Action.KeepRunning
      case Some(slice) => PhysicsBot.safeActions(slice, observation.hero.lane).headOption.getOrElse(Action.KeepRunning)