package runner.bots

import runner.*

class ReflexBot(_seed: Long = 202L) extends CyberBot:

  override def name: String = "ReflexBot"

  override def decide(observation: Observation): Action =
    observation.upcoming.headOption match
      case None =>
        Action.KeepRunning

      case Some(slice) =>
        val lane = observation.hero.lane

        val low = slice.hasObstacleAt(lane, Height.Low)
        val mid = slice.hasObstacleAt(lane, Height.Mid)
        val high = slice.hasObstacleAt(lane, Height.High)

        val preferred =
          (low, mid, high) match
            case (true, _, true) =>
              List(Action.MoveLeft, Action.MoveRight)

            case (true, _, false) =>
              List(
                Action.Jump,
                Action.MoveLeft,
                Action.MoveRight
              )

            case (false, true, _) =>
              List(
                Action.Duck,
                Action.Jump,
                Action.MoveLeft,
                Action.MoveRight
              )

            case (false, false, _) =>
              List(
                Action.KeepRunning,
                Action.Duck,
                Action.Jump,
                Action.MoveLeft,
                Action.MoveRight
              )

        BotRules.safeFallback(observation, preferred)