package runner.bots

import runner.*

class GreedyBot(seed: Long = 101L) extends CyberBot:
  override def name: String = "GreedyBot"

  override def decide(observation: Observation): Action =
    observation.upcoming match
      case Nil => Action.KeepRunning
      case head :: tail => val nextSliceOpt = tail.headOption
        val scoredActions: List[(Action, (Int, Int))] = PhysicsBot.safeActions(head, observation.hero.lane).flatMap { action =>
          PhysicsBot.nextState(observation.hero.lane, action).map { (nextLane, nextStance) =>
            val immediateCoins = PhysicsBot.coinReward(head, nextLane, nextStance)
            val nextLanePotential = nextSliceOpt.map(s => laneCoins(s, nextLane)).getOrElse(0)
            action -> (immediateCoins, nextLanePotential)
          }
        }

        scoredActions.maxByOption(_._2).map(_._1).getOrElse(Action.KeepRunning)

  private def laneCoins(slice: TunnelSlice, lane: Lane): Int =
    Height.values.toList.flatMap(h => slice.coinAt(lane, h)).sum