package fp

object LeaderboardLogic:

  private val mmrFloor = 0

  def applyEvent(
                  state: LeaderboardState,
                  event: PlayerEvent
                ): LeaderboardState =

    event match

      case PlayerEvent.Win(delta) =>
        val newStreak = state.currentWinStreak + 1

        state.copy(
          mmr = math.max(mmrFloor, state.mmr + delta.value),
          wins = state.wins + 1,
          currentWinStreak = newStreak,
          longestWinStreak =
            math.max(state.longestWinStreak, newStreak)
        )

      case PlayerEvent.Loss(delta) =>
        state.copy(
          mmr = math.max(mmrFloor, state.mmr - delta.value),
          defeats = state.defeats + 1,
          currentWinStreak = 0
        )

      case PlayerEvent.RageQuit(penalty) =>
        state.copy(
          mmr = math.max(mmrFloor, state.mmr - penalty.value),
          rageQuits = state.rageQuits + 1,
          currentWinStreak = 0
        )

      case PlayerEvent.SeasonReset(factor) =>
        state.copy(
          mmr = math.max(
            mmrFloor,
            (BigDecimal(state.mmr) * factor.value / 100)
              .setScale(0, BigDecimal.RoundingMode.HALF_UP)
              .toInt
          )
        )


  def calculateState(
                      events: List[PlayerEvent]
                    ): LeaderboardState =

    events.foldLeft(LeaderboardState.initial)(applyEvent)


  def winrate(state: LeaderboardState): Double =

    val playedMatches =
      state.wins + state.defeats + state.rageQuits

    if playedMatches == 0 then 0.0
    else state.wins.toDouble / playedMatches * 100.0


  def checkInvariant(state: LeaderboardState): Boolean =
    state.mmr >= mmrFloor