package fp

import org.scalatest.funsuite.AnyFunSuite

class LeaderboardSpec extends AnyFunSuite:

  test("Player event sequence: victory, defeat, rage quit and calibration"):

    val player = Player(
      id = "1",
      nickname = "PlayerOne",
      initialMMR = 1000,
      events = List(
        PlayerEvent.Victory(1200),
        PlayerEvent.Defeat,
        PlayerEvent.RageQuit,
        PlayerEvent.SeasonalCalibration(1.1)
      )
    )

    assert(LeaderboardLogic.currentMMR(player) == 1053)
    assert(LeaderboardLogic.wins(player) == 1)
    assert(math.abs(LeaderboardLogic.winrate(player) - (100.0 / 3.0)) < 0.0001)
    assert(LeaderboardLogic.longestWinStreak(player) == 1)


  test("MMR cannot fall below zero"):

    val player = Player(
      id = "2",
      nickname = "Beginner",
      initialMMR = 10,
      events = List(
        PlayerEvent.Defeat
      )
    )

    assert(LeaderboardLogic.currentMMR(player) == 0)


  test("Longest win streak"):

    val player = Player(
      id = "3",
      nickname = "Champion",
      initialMMR = 1000,
      events = List(
        PlayerEvent.Victory(1000),
        PlayerEvent.Victory(1100),
        PlayerEvent.Victory(1200),
        PlayerEvent.Defeat,
        PlayerEvent.Victory(1000),
        PlayerEvent.Victory(1000)
      )
    )

    assert(LeaderboardLogic.longestWinStreak(player) == 3)


  test("Winrate with no matches"):

    val player = Player(
      id = "4",
      nickname = "NewPlayer",
      initialMMR = 1000,
      events = List.empty
    )

    assert(LeaderboardLogic.winrate(player) == 0.0)


  test("Leaderboard ranking"):

    val player1 = Player("1", "Alpha", 1000, List(
      PlayerEvent.Victory(1200)
    ))

    val player2 = Player("2", "Beta", 1500, List.empty)

    val leaderboard = Leaderboard(List(player1, player2))

    val result = LeaderboardLogic.ranking(leaderboard)

    assert(result.head._1 == "Beta")