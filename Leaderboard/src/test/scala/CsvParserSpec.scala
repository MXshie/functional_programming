package fp

import org.scalatest.funsuite.AnyFunSuite

class CsvParserSpec extends AnyFunSuite:

  test("Parse valid WIN event"):

    val result = CsvParser.parseLine(2, "WIN,25,,,")

    assert(result.isRight)
    assert(result.toOption.get match
      case PlayerEvent.Win(delta) => delta.value == 25
      case _ => false
    )


  test("Parse valid LOSS event"):

    val result = CsvParser.parseLine(2, "LOSS,30,,,")

    assert(result.isRight)
    assert(result.toOption.get match
      case PlayerEvent.Loss(delta) => delta.value == 30
      case _ => false
    )


  test("Parse valid RAGE_QUIT event"):

    val result = CsvParser.parseLine(2, "RAGE_QUIT,50,,,")

    assert(result.isRight)
    assert(result.toOption.get match
      case PlayerEvent.RageQuit(penalty) => penalty.value == 50
      case _ => false
    )


  test("Parse valid SEASON_RESET event"):

    val result = CsvParser.parseLine(2, "SEASON_RESET,75.50,,,")

    assert(result.isRight)
    assert(result.toOption.get match
      case PlayerEvent.SeasonReset(factor) =>
        factor.value == BigDecimal("75.50")
      case _ => false
    )


  test("Reject unknown event"):

    val result = CsvParser.parseLine(2, "UNKNOWN,25,,,")

    assert(result.isLeft)
    assert(result.swap.toOption.get.isInstanceOf[ParseError.UnknownEvent])


  test("Reject empty event code"):

    val result = CsvParser.parseLine(2, ",25,,,")

    assert(result.isLeft)
    assert(result.swap.toOption.get.isInstanceOf[ParseError.EmptyEvent])


  test("Reject row with incorrect number of columns"):

    val result = CsvParser.parseLine(2, "WIN,25,")

    assert(result.isLeft)
    assert(result.swap.toOption.get.isInstanceOf[ParseError.MalformedRow])


  test("Reject WIN delta outside allowed range"):

    val result = CsvParser.parseLine(2, "WIN,50,,,")

    assert(result.isLeft)
    assert(result.swap.toOption.get.isInstanceOf[ParseError.OutOfRange])


  test("Reject malformed integer"):

    val result = CsvParser.parseLine(2, "LOSS,abc,,,")

    assert(result.isLeft)
    assert(result.swap.toOption.get.isInstanceOf[ParseError.InvalidInteger])


  test("Reject SEASON_RESET factor outside allowed range"):

    val result = CsvParser.parseLine(2, "SEASON_RESET,90.00,,,")

    assert(result.isLeft)
    assert(result.swap.toOption.get.isInstanceOf[ParseError.OutOfRange])


  test("Reject SEASON_RESET with more than two decimal places"):

    val result = CsvParser.parseLine(2, "SEASON_RESET,75.555,,,")

    assert(result.isLeft)
    assert(result.swap.toOption.get.isInstanceOf[ParseError.InvalidDecimal])



  test("Import generated Variant 19 CSV"):

    val result =
      CsvImporter.importCsv("/variant_19_mmr_leaderboard.csv")

    result match
      case Left(error) =>
        fail(s"CSV import failed: $error")

      case Right(imported) =>
        println(s"Valid events: ${imported.events.size}")
        println(s"Invalid rows: ${imported.errors.size}")

        assert(imported.events.size == 474882)
        assert(imported.errors.size == 25118)

