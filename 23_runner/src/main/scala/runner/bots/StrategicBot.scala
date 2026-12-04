package runner.bots

import runner.*

class StrategicBot(seed: Long = 303L) extends CyberBot:
  override def name: String = "StrategicBot"

  // Оцінка траєкторії
  private final case class Eval(survival: Int, coins: Int, centerBias: Int)
  private given Ordering[Eval] = Ordering.by(e => (e.survival, e.coins, e.centerBias))

  override def decide(observation: Observation): Action =
    val depth = chooseDepth(observation.timeBudgetNanos)
    val horizon = observation.upcoming.take(depth)

    horizon match
      case Nil => Action.KeepRunning
      case head :: tail =>
        // Базовий стан після кінця горизонту
        val baseScores: Map[Lane, Eval] = Map(
          Lane.Left   -> Eval(0, 0, 0),
          Lane.Center -> Eval(0, 0, 1),
          Lane.Right  -> Eval(0, 0, 0)
        )

        val futureByLane: Map[Lane, Eval] = tail.foldRight(baseScores) { (slice, nextLaneEval) =>
          Lane.values.map { lane =>
            val bestForLane = evaluateLane(slice, lane, nextLaneEval).map(_._2).maxOption.getOrElse(Eval(0, 0, 0))
            lane -> bestForLane
          }.toMap
        }

        // Вибір найкращої безпечної дії
        evaluateLane(head, observation.hero.lane, futureByLane).maxByOption(_._2).map(_._1).getOrElse(Action.KeepRunning)

  private def evaluateLane(slice: TunnelSlice, lane: Lane, futureByLane: Map[Lane, Eval]): List[(Action, Eval)] =
    PhysicsBot.safeActions(slice, lane).flatMap { action =>
      PhysicsBot.nextState(lane, action).map { (nextLane, nextStance) =>
        val future = futureByLane(nextLane)
        val coins = PhysicsBot.coinReward(slice, nextLane, nextStance)
        action -> Eval(1 + future.survival, coins + future.coins, future.centerBias)
      }
    }

  private def chooseDepth(budgetNanos: Long): Int =
    if budgetNanos >= 2000000L then 6
    else if budgetNanos >= 500000L then 4
    else if budgetNanos >= 150000L then 2
    else 1