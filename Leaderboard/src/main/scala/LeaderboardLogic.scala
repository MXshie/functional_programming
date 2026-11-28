package fp

object LeaderboardLogic:

  // Добавление в таблицу
  def addPlayer(leaderboard: Leaderboard, player: Player):
  Leaderboard = leaderboard.copy(players = player :: leaderboard.players)


  // Добавление нового события в историю игрока
  def addEvent(player: Player, event: PlayerEvent): Player =
    player.copy(events = player.events :+ event)


  // Расчёт изменения MMR за победу
  private def victoryBonus(currentMMR: Int, opponentMMR: Int): Int =
    math.max(5, 25 + (opponentMMR - currentMMR) / 100)


  // Применение одного события к рейтингу
  private def applyEvent(currentMMR: Int, event: PlayerEvent): Int =

    val updatedMMR = event match

      case PlayerEvent.Victory(opponentMMR) =>
        currentMMR + victoryBonus(currentMMR, opponentMMR)

      case PlayerEvent.Defeat =>
        currentMMR - 20

      case PlayerEvent.RageQuit =>
        currentMMR - 50

      case PlayerEvent.SeasonalCalibration(coefficient) =>
        math.round(currentMMR * coefficient).toInt

    math.max(0, updatedMMR)


  // Текущий рейтинг игрока
  def currentMMR(player: Player): Int =
    player.events.foldLeft(player.initialMMR)(applyEvent)


  // Количество побед
  def wins(player: Player): Int =
    player.events.count {
      case PlayerEvent.Victory(_) => true
      case _ => false
    }


  // Количество сыгранных матчей
  private def playedMatches(player: Player): Int =
    player.events.count {
      case PlayerEvent.Victory(_) => true
      case PlayerEvent.Defeat => true
      case PlayerEvent.RageQuit => true
      case _ => false
    }


  // Процент побед
  def winrate(player: Player): Double =
    val matches = playedMatches(player)

    if matches == 0 then 0.0
    else wins(player).toDouble / matches * 100.0


  // Самая длинная серия побед
  def longestWinStreak(player: Player): Int =

    player.events.foldLeft((0, 0)) {
      case ((current, longest), PlayerEvent.Victory(_)) =>
        val newCurrent = current + 1
        (newCurrent, math.max(longest, newCurrent))

      case ((current, longest), PlayerEvent.Defeat) =>
        (0, longest)

      case ((current, longest), PlayerEvent.RageQuit) =>
        (0, longest)

      case (state, PlayerEvent.SeasonalCalibration(_)) =>
        state
    }._2


  // Рейтинг игроков по убыванию MMR
  def ranking(leaderboard: Leaderboard): List[(String, Int)] =
    leaderboard.players
      .map(player => (player.nickname, currentMMR(player)))
      .sortBy(-_._2)