package runner.bots

import runner.*

class StrategicBot(_seed: Long = 303L) extends CyberBot:

  private case class Node(
                           state: BotRules.SimState,
                           firstAction: Option[Action],
                           safeSlices: Int,
                           coins: Int,
                           laneChanges: Int
                         )

  private case class Plan(
                           firstAction: Action,
                           safeSlices: Int,
                           coins: Int,
                           laneChanges: Int
                         )

  private val reflex = new ReflexBot()

  override def name: String = "StrategicBot"

  override def decide(observation: Observation): Action =
    observation.upcoming match
      case Nil =>
        Action.KeepRunning

      case _ =>
        val reflexChoice = reflex.decide(observation)

        val depth = searchDepth(
          observation.timeBudgetNanos,
          observation.upcoming.size
        )

        depth.compare(1) match
          case -1 | 0 =>
            BotRules.safeFallback(
              observation,
              List(reflexChoice)
            )

          case _ =>
            val initial = BotRules.SimState(
              observation.hero.lane,
              observation.hero.stance
            )

            val start = Node(
              initial,
              None,
              0,
              0,
              0
            )

            val plans = search(
              List(start),
              observation.upcoming.take(depth)
            )

            plans
              .maxByOption { plan =>
                val reflexBonus =
                  (plan.firstAction == reflexChoice) match
                    case true  => 1
                    case false => 0

                (
                  plan.safeSlices,
                  plan.coins,
                  -plan.laneChanges,
                  reflexBonus,
                  -BotRules.actionOrder(plan.firstAction)
                )
              }
              .map(_.firstAction)
              .getOrElse(
                BotRules.safeFallback(
                  observation,
                  List(reflexChoice)
                )
              )

  private def searchDepth(
                           timeBudgetNanos: Long,
                           availableSlices: Int
                         ): Int =
    val requestedDepth =
      timeBudgetNanos.compare(10_000_000L) match
        case 0 | 1 => 4
        case _ =>
          timeBudgetNanos.compare(2_000_000L) match
            case 0 | 1 => 3
            case _ =>
              timeBudgetNanos.compare(500_000L) match
                case 0 | 1 => 2
                case _     => 1

    math.min(requestedDepth, availableSlices)

  private def search(
                      frontier: List[Node],
                      slices: List[TunnelSlice]
                    ): List[Plan] =
    slices match
      case Nil =>
        toPlans(frontier)

      case slice :: remaining =>
        val expanded = frontier.flatMap { node =>
          BotRules.legalActions(node.state.lane).flatMap { action =>
            val nextState =
              BotRules.transition(node.state, action)

            Option.when(BotRules.isSafe(slice, nextState)) {
              val first =
                node.firstAction.orElse(Some(action))

              val laneChange =
                action match
                  case Action.MoveLeft | Action.MoveRight => 1
                  case _                                  => 0

              Node(
                nextState,
                first,
                node.safeSlices + 1,
                node.coins + BotRules.coinValue(slice, nextState),
                node.laneChanges + laneChange
              )
            }.toList
          }
        }

        expanded match
          case Nil =>
            toPlans(frontier)

          case _ =>
            val compacted = expanded
              .groupBy(node => (node.state, node.firstAction))
              .values
              .map(_.maxBy(node =>
                (node.coins, -node.laneChanges)
              ))
              .toList

            search(compacted, remaining)

  private def toPlans(nodes: List[Node]): List[Plan] =
    nodes.flatMap { node =>
      node.firstAction.map { action =>
        Plan(
          action,
          node.safeSlices,
          node.coins,
          node.laneChanges
        )
      }
    }