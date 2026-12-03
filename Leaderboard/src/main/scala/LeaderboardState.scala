package fp

final case class LeaderboardState(
                                   mmr: Int,
                                   wins: Int,
                                   defeats: Int,
                                   rageQuits: Int,
                                   currentWinStreak: Int,
                                   longestWinStreak: Int
                                 )

object LeaderboardState:

  val initial: LeaderboardState =
    LeaderboardState(
      mmr = 1000,
      wins = 0,
      defeats = 0,
      rageQuits = 0,
      currentWinStreak = 0,
      longestWinStreak = 0
    )
