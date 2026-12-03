package fp

import org.scalatest.funsuite.AnyFunSuite

class LeaderboardSpec extends AnyFunSuite:

  private def win(value: Int): PlayerEvent =
    PlayerEvent.Win(
      WinDelta.create(value.toString, 1).toOption.get
    )

  private def loss(value: Int): PlayerEvent =
    PlayerEvent.Loss(
      LossDelta.create(value.toString, 1).toOption.get
    )

  private def rageQuit(value: Int): PlayerEvent =
    PlayerEvent.RageQuit(
      RagePenalty.create(value.toString, 1).toOption.get
    )

  private def seasonReset(value: String): PlayerEvent =
    PlayerEvent.SeasonReset(
      ResetFactor.create(value, 1).toOption.get
    )


  test("Calculate MMR after different events"):

    val events = List(
      win(30),
      loss(20),
      rageQuit(40),
      seasonReset("80.00")
    )

    val result = LeaderboardLogic.calculateState(events)

    assert(result.mmr == 776)
    assert(result.wins == 1)
    assert(result.defeats == 1)
    assert(result.rageQuits == 1)


  test("Increase MMR after victory"):

    val initial = LeaderboardState.initial

    val result =
      LeaderboardLogic.applyEvent(initial, win(30))

    assert(result.mmr == 1030)
    assert(result.wins == 1)


  test("Decrease MMR after defeat"):

    val initial = LeaderboardState.initial

    val result =
      LeaderboardLogic.applyEvent(initial, loss(20))

    assert(result.mmr == 980)
    assert(result.defeats == 1)


  test("Decrease MMR after rage quit"):

    val initial = LeaderboardState.initial

    val result =
      LeaderboardLogic.applyEvent(initial, rageQuit(40))

    assert(result.mmr == 960)
    assert(result.rageQuits == 1)


  test("Calculate win rate"):

    val events = List(
      win(20),
      win(30),
      loss(15),
      rageQuit(25)
    )

    val result = LeaderboardLogic.calculateState(events)

    assert(
      math.abs(LeaderboardLogic.winrate(result) - 50.0) < 0.0001
    )


  test("Calculate longest winning streak"):

    val events = List(
      win(20),
      win(20),
      win(20),
      loss(15),
      win(20)
    )

    val result = LeaderboardLogic.calculateState(events)

    assert(result.longestWinStreak == 3)
    assert(result.currentWinStreak == 1)


  test("MMR cannot fall below zero"):

    val initial = LeaderboardState(
      mmr = 10,
      wins = 0,
      defeats = 0,
      rageQuits = 0,
      currentWinStreak = 0,
      longestWinStreak = 0
    )

    val result =
      LeaderboardLogic.applyEvent(initial, loss(38))

    assert(result.mmr == 0)
    assert(LeaderboardLogic.checkInvariant(result))


  test("Season reset reduces MMR by percentage"):

    val result =
      LeaderboardLogic.applyEvent(
        LeaderboardState.initial,
        seasonReset("80.00")
      )

    assert(result.mmr == 800)


  test("Zero matches produce zero win rate"):

    val result = LeaderboardState.initial

    assert(LeaderboardLogic.winrate(result) == 0.0)


  test("Invariant holds after a sequence of events"):

    val events = List(
      loss(38),
      rageQuit(75),
      loss(38),
      win(20)
    )

    val result = LeaderboardLogic.calculateState(events)

    assert(LeaderboardLogic.checkInvariant(result))
    assert(result.mmr >= 0)
