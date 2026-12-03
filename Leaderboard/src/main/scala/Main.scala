package fp

object Main:

  def main(args: Array[String]): Unit =

    CsvImporter.importCsv("/variant_19_mmr_leaderboard.csv") match

      case Left(error) =>
        println(s"Import error: $error")

      case Right(result) =>

        val finalState =
          LeaderboardLogic.calculateState(result.events)

        println("===================================")
        println("   ESPORTS MMR LEADERBOARD")
        println("===================================")

        println(s"Valid events: ${result.events.size}")
        println(s"Invalid rows: ${result.errors.size}")

        println(s"Current MMR: ${finalState.mmr}")
        println(s"Wins: ${finalState.wins}")
        println(s"Defeats: ${finalState.defeats}")
        println(s"Rage quits: ${finalState.rageQuits}")

        println(
          f"Winrate: ${LeaderboardLogic.winrate(finalState)}%.2f%%"
        )

        println(
          s"Longest win streak: ${finalState.longestWinStreak}"
        )

        println(
          s"Invariant MMR >= 0: ${LeaderboardLogic.checkInvariant(finalState)}"
        )

        println("===================================")

        println("First 5 errors:")

        result.errors.take(5).foreach { error =>
          println(error.message)
        }