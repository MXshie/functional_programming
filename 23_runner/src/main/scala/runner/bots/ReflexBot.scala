package runner.bots

import runner.*

class ReflexBot(seed: Long = 202L) extends CyberBot:

  override def name: String = "ReflexBot"

  override def decide(observation: Observation): Action =
    val hero = observation.hero
    val lane = hero.lane

    if observation.upcoming.isEmpty then
      Action.KeepRunning
    else
      val slice = observation.upcoming.head

      val low = slice.hasObstacleAt(lane, Height.Low)
      val mid = slice.hasObstacleAt(lane, Height.Mid)
      val high = slice.hasObstacleAt(lane, Height.High)

      if low && high then
        changeLane(slice, lane)
      else if low then
        Action.Jump
      else if mid then
        Action.Duck
      else
        Action.KeepRunning

  private def changeLane(slice: TunnelSlice, lane: Lane): Action =
    val leftLane = lane.left
    val rightLane = lane.right

    if leftLane.isDefined && isSafeLane(slice, leftLane.get) then
      Action.MoveLeft
    else if rightLane.isDefined && isSafeLane(slice, rightLane.get) then
      Action.MoveRight
    else
      Action.KeepRunning

  private def isSafeLane(slice: TunnelSlice, lane: Lane): Boolean =
    val low = slice.hasObstacleAt(lane, Height.Low)
    val mid = slice.hasObstacleAt(lane, Height.Mid)

    !low && !mid
