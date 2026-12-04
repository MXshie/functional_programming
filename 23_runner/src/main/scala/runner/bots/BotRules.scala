package runner.bots

import runner.*

private[bots] object BotRules:

  final case class SimState(lane: Lane, stance: Stance)

  def transition(state: SimState, action: Action): SimState =
    action match
      case Action.MoveLeft =>
        SimState(state.lane.left.getOrElse(state.lane), Stance.Running)

      case Action.MoveRight =>
        SimState(state.lane.right.getOrElse(state.lane), Stance.Running)

      case Action.Jump =>
        SimState(state.lane, Stance.Jumping)

      case Action.Duck =>
        SimState(state.lane, Stance.Ducking)

      case Action.KeepRunning =>
        SimState(state.lane, Stance.Running)

  def legalActions(lane: Lane): List[Action] =
    List(Action.KeepRunning, Action.Jump, Action.Duck) ++
      lane.left.toList.map(_ => Action.MoveLeft) ++
      lane.right.toList.map(_ => Action.MoveRight)

  def isSafe(slice: TunnelSlice, state: SimState): Boolean =
    val low = slice.hasObstacleAt(state.lane, Height.Low)
    val mid = slice.hasObstacleAt(state.lane, Height.Mid)
    val high = slice.hasObstacleAt(state.lane, Height.High)

    state.stance match
      case Stance.Running =>
        !low && !mid

      case Stance.Jumping =>
        !high

      case Stance.Ducking =>
        !low

  def isSafeAction(
                    observation: Observation,
                    action: Action
                  ): Boolean =
    observation.upcoming.headOption.fold(true) { nextSlice =>
      val current = SimState(
        observation.hero.lane,
        observation.hero.stance
      )

      isSafe(nextSlice, transition(current, action))
    }

  def coinValue(slice: TunnelSlice, state: SimState): Int =
    state.stance match
      case Stance.Running =>
        slice.coinAt(state.lane, Height.Low).getOrElse(0) +
          slice.coinAt(state.lane, Height.Mid).getOrElse(0)

      case Stance.Jumping =>
        slice.coinAt(state.lane, Height.High).getOrElse(0)

      case Stance.Ducking =>
        slice.coinAt(state.lane, Height.Low).getOrElse(0)

  def hasSafeContinuation(
                           stateAtCurrentSlice: SimState,
                           following: Option[TunnelSlice]
                         ): Boolean =
    following.forall { slice =>
      legalActions(stateAtCurrentSlice.lane).exists { action =>
        isSafe(slice, transition(stateAtCurrentSlice, action))
      }
    }

  def bestReachableCoin(
                         slice: TunnelSlice,
                         state: SimState
                       ): Int =
    legalActions(state.lane)
      .map(action => transition(state, action))
      .filter(isSafe(slice, _))
      .map(coinValue(slice, _))
      .maxOption
      .getOrElse(0)

  def safeFallback(
                    observation: Observation,
                    preferred: List[Action]
                  ): Action =
    val actions =
      (preferred ++ legalActions(observation.hero.lane)).distinct

    actions
      .find(isSafeAction(observation, _))
      .getOrElse(Action.KeepRunning)

  def actionOrder(action: Action): Int =
    action match
      case Action.KeepRunning => 0
      case Action.Jump        => 1
      case Action.Duck        => 2
      case Action.MoveLeft    => 3
      case Action.MoveRight   => 4

  def safeSearchDepth(
                       timeBudgetNanos: Long,
                       availableSlices: Int
                     ): Int =
    val requestedDepth =
      timeBudgetNanos.compare(10_000_000L) match
        case 0 | 1 => 8
        case _ =>
          timeBudgetNanos.compare(2_000_000L) match
            case 0 | 1 => 5
            case _ =>
              timeBudgetNanos.compare(500_000L) match
                case 0 | 1 => 2
                case _     => 1

    math.min(requestedDepth, availableSlices)

  def hasSafeTrajectory(
                         observation: Observation,
                         firstAction: Action,
                         depth: Int
                       ): Boolean =
    val slices = observation.upcoming.take(depth)

    slices match
      case Nil =>
        true

      case firstSlice :: remainingSlices =>
        val initialState = SimState(
          observation.hero.lane,
          observation.hero.stance
        )

        val afterFirstAction = transition(initialState, firstAction)

        Option.when(isSafe(firstSlice, afterFirstAction)) {
          remainingSlices.foldLeft(List(afterFirstAction)) {
            (states, slice) =>
              states
                .flatMap { state =>
                  legalActions(state.lane).flatMap { action =>
                    val nextState = transition(state, action)

                    Option.when(isSafe(slice, nextState))(nextState).toList
                  }
                }
                .distinct
          }.nonEmpty
        }.getOrElse(false)