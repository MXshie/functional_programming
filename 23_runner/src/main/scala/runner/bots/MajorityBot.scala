package runner.bots

import runner.*

class MajorityBot(val bots: List[CyberBot]) extends CyberBot:

  def this(seed: Long = 2026L) =
    this(
      List(
        new GreedyBot(seed + 101L),
        new ReflexBot(seed + 202L),
        new StrategicBot(seed + 303L)
      )
    )

  private val fastReflex = new ReflexBot()

  private val fastModeThresholdNanos = 500_000L

  override def name: String = "MajorityEnsembleBot"

  override def decide(observation: Observation): Action =
    observation.timeBudgetNanos.compare(fastModeThresholdNanos) match
      case -1 =>
        val action = fastReflex.decide(observation)

        BotRules.isSafeAction(observation, action) match
          case true =>
            action

          case false =>
            BotRules.safeFallback(observation, List(action))

      case _ =>
        val votes = bots.map { bot =>
          (bot.name, bot.decide(observation))
        }

        val safeVotes = votes.filter {
          case (_, action) =>
            BotRules.isSafeAction(observation, action)
        }

        safeVotes match
          case Nil =>
            BotRules.safeFallback(
              observation,
              preferredActions(votes)
            )

          case _ =>
            val depth = BotRules.safeSearchDepth(
              observation.timeBudgetNanos,
              observation.upcoming.size
            )

            val trajectorySafeVotes =
              safeVotes.filter {
                case (_, action) =>
                  BotRules.hasSafeTrajectory(
                    observation,
                    action,
                    depth
                  )
              }

            val votingPool =
              trajectorySafeVotes match
                case Nil       => safeVotes
                case available => available

            val distinctActions =
              votingPool.map(_._2).distinct

            val counts =
              distinctActions.map { action =>
                (
                  action,
                  votingPool.count(_._2 == action)
                )
              }

            val maxVotes =
              counts.map(_._2).max

            val winners =
              counts
                .filter(_._2 == maxVotes)
                .map(_._1)

            winners match
              case action :: Nil =>
                action

              case _ =>
                preferredActions(votingPool)
                  .find(winners.contains)
                  .orElse(
                    winners.minByOption(BotRules.actionOrder)
                  )
                  .getOrElse(Action.KeepRunning)

  private def preferredActions(
                                votes: List[(String, Action)]
                              ): List[Action] =
    List(
      "StrategicBot",
      "ReflexBot",
      "GreedyBot"
    ).flatMap { preferredName =>
      votes
        .find(_._1 == preferredName)
        .map(_._2)
    }.distinct