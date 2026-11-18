package runner.bots

import runner.*
import scala.util.Random

class ReflexBot(seed: Long = 202L) extends CyberBot:

  override def name: String = "ReflexBot"

  override def decide(observation: Observation): Action =
    val currentLane = observation.hero.lane

    observation.upcoming.headOption match
      case None => Action.KeepRunning
      case Some(slice) => actionForLane(slice, currentLane) match
          case Some(safeAction) => safeAction
          case None => evadeToAdjacentLane(slice, currentLane)

  private def actionForLane(slice: TunnelSlice, lane: Lane): Option[Action] =
    val low = hasObstacle(slice, lane, Height.Low)
    val mid = hasObstacle(slice, lane, Height.Mid)
    val high = hasObstacle(slice, lane, Height.High)

    (low, mid, high) match
      case (false, false, false) => Some(Action.KeepRunning)
      case (true,  false, false) => Some(Action.Jump)
      case (false, true,  false) => Some(Action.Duck)
      case (false, false, true) => Some(Action.KeepRunning)
      case (true,  true,  false) => Some(Action.Jump)
      case (false, true,  true) => Some(Action.Duck)
      case (true,  false, true) => None
      case (true,  true,  true) => None

  private def hasObstacle(slice: TunnelSlice, lane: Lane, height: Height): Boolean =
    slice.itemAt(lane, height) == CellItem.Obstacle

  private def evadeToAdjacentLane(slice: TunnelSlice, currentLane: Lane): Action =
    currentLane match
      case Lane.Left  => Action.MoveRight
      case Lane.Right => Action.MoveLeft
      case Lane.Center =>
        val leftPlan  = actionForLane(slice, Lane.Left)
        val rightPlan = actionForLane(slice, Lane.Right)

        (leftPlan, rightPlan) match
          case (Some(Action.KeepRunning), _) => Action.MoveLeft
          case (_, Some(Action.KeepRunning)) => Action.MoveRight
          case (Some(_), _)                  => Action.MoveLeft
          case _                             => Action.MoveRight
