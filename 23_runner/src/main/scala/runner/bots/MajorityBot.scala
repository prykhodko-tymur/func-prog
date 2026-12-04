package runner.bots

import runner.*

class MajorityBot(val bots: List[CyberBot]) extends CyberBot:

  def this(seed: Long = 2026L) = this(List(
    new StrategicBot(seed + 303L),
    new ReflexBot(seed + 202L),
    new GreedyBot(seed + 101L)
  ))

  override def name: String = "MajorityEnsembleBot"

  // Поріг екстреного backpressure (налаштуйте за результатами benchmark)
  private val CriticalBudgetNanos: Long = 150_000L

  override def decide(observation: Observation): Action =
    observation.upcoming.headOption match
      case None => Action.KeepRunning
      case Some(firstSlice) =>
        // Швидкий контур при критично малому бюджеті часу
        if observation.timeBudgetNanos <= CriticalBudgetNanos then
          PhysicsBot.safeActions(firstSlice, observation.hero.lane)
            .headOption
            .getOrElse(Action.KeepRunning)
        else
          val lane = observation.hero.lane

          // 1. Збір голосів і 2. Safety Veto до підрахунку
          val safeVotes: List[(CyberBot, Action)] =
            bots
              .map(bot => (bot, bot.decide(observation)))
              .filter((_, action) => PhysicsBot.isActionSafe(firstSlice, lane, action))

          if safeVotes.isEmpty then
            PhysicsBot.safeActions(firstSlice, lane)
              .headOption
              .getOrElse(Action.KeepRunning)
          else
            val counts: Map[Action, Int] =
              safeVotes.map(_._2).groupBy(identity).view.mapValues(_.size).toMap

            val (topAction, maxVotes) = counts.maxBy(_._2)

            if maxVotes >= 2 then
              // Мажоритарна перемога серед безпечних дій (2:1 або 3:0)
              topAction
            else
              // Нічия (1:1:1 або 1:1 після вето) — пріоритет StrategicBot -> ReflexBot -> інші
              safeVotes.minBy((bot, _) => safetyPriority(bot))._2

  private def safetyPriority(bot: CyberBot): Int =
    bot match
      case _: StrategicBot => 0
      case _: ReflexBot    => 1
      case _               => 2