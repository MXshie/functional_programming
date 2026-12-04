package runner.bots

import runner.*

class GreedyBot(_seed: Long = 101L) extends CyberBot:

  private val reflex = new ReflexBot()

  override def name: String = "GreedyBot"

  override def decide(observation: Observation): Action =
    observation.upcoming match
      case Nil =>
        Action.KeepRunning

      case slice :: remaining =>
        val baseline = reflex.decide(observation)

        val current = BotRules.SimState(
          observation.hero.lane,
          observation.hero.stance
        )

        val safeNow =
          BotRules.legalActions(current.lane).filter { action =>
            BotRules.isSafe(
              slice,
              BotRules.transition(current, action)
            )
          }

        val depth = BotRules.safeSearchDepth(
          observation.timeBudgetNanos,
          observation.upcoming.size
        )

        val safeTrajectories =
          safeNow.filter { action =>
            BotRules.hasSafeTrajectory(
              observation,
              action,
              depth
            )
          }

        val candidates =
          safeTrajectories match
            case Nil        => safeNow
            case available  => available

        candidates
          .maxByOption { action =>
            val nextState =
              BotRules.transition(current, action)

            val coinsNow =
              BotRules.coinValue(slice, nextState)

            val futureCoins =
              remaining.headOption
                .map { nextSlice =>
                  BotRules.bestReachableCoin(
                    nextSlice,
                    nextState
                  )
                }
                .getOrElse(0)

            val laneChangePenalty =
              action match
                case Action.MoveLeft | Action.MoveRight => 1
                case _                                  => 0

            val baselineBonus =
              (action == baseline) match
                case true  => 1
                case false => 0

            (
              coinsNow,
              futureCoins,
              -laneChangePenalty,
              baselineBonus,
              -BotRules.actionOrder(action)
            )
          }
          .getOrElse(
            BotRules.safeFallback(
              observation,
              List(baseline)
            )
          )