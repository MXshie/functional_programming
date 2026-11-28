package fp

object Main:

  def main(args: Array[String]): Unit =

    val player = Player(
      id = "1",
      nickname = "CyberWolf",
      initialMMR = 1000,
      events = List.empty
    )

    val afterVictory =
      LeaderboardLogic.addEvent(
        player,
        PlayerEvent.Victory(1200)
      )

    val afterDefeat =
      LeaderboardLogic.addEvent(
        afterVictory,
        PlayerEvent.Defeat
      )

    val afterRageQuit =
      LeaderboardLogic.addEvent(
        afterDefeat,
        PlayerEvent.RageQuit
      )

    val finalPlayer =
      LeaderboardLogic.addEvent(
        afterRageQuit,
        PlayerEvent.SeasonalCalibration(1.1)
      )

    println(s"Player: ${finalPlayer.nickname}")
    println(s"MMR: ${LeaderboardLogic.currentMMR(finalPlayer)}")
    println(s"Winrate: ${LeaderboardLogic.winrate(finalPlayer)}%")
    println(s"Longest win streak: ${LeaderboardLogic.longestWinStreak(finalPlayer)}")