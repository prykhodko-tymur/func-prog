package runner.bots

import runner.*

object PhysicsBot:
  val allActions: List[Action] = List(Action.KeepRunning, Action.Duck, Action.Jump, Action.MoveLeft, Action.MoveRight)

  def occupiedHeights(stance: Stance): List[Height] =
    stance match
      case Stance.Running => List(Height.Low, Height.Mid)
      case Stance.Jumping => List(Height.High)
      case Stance.Ducking => List(Height.Low)

  def nextState(lane: Lane, action: Action): Option[(Lane, Stance)] =
    action match
      case Action.KeepRunning => Some((lane, Stance.Running))
      case Action.Jump        => Some((lane, Stance.Jumping))
      case Action.Duck        => Some((lane, Stance.Ducking))
      case Action.MoveLeft    => lane.left.map(l => (l, Stance.Running))
      case Action.MoveRight   => lane.right.map(l => (l, Stance.Running))

  def isSafeState(slice: TunnelSlice, lane: Lane, stance: Stance): Boolean =
    occupiedHeights(stance).forall(h => !slice.hasObstacleAt(lane, h))

  def isActionSafe(slice: TunnelSlice, lane: Lane, action: Action): Boolean =
    nextState(lane, action).exists((nextLane, nextStance) =>
      isSafeState(slice, nextLane, nextStance)
    )

  def safeActions(slice: TunnelSlice, lane: Lane): List[Action] =
    allActions.filter(isActionSafe(slice, lane, _))

  def coinReward(slice: TunnelSlice, lane: Lane, stance: Stance): Int =
    occupiedHeights(stance).flatMap(h => slice.coinAt(lane, h)).sum