package fp

object CsvParser:

  def parseLine(
                 row: Int,
                 line: String
               ): Either[ParseError, PlayerEvent] =

    val parts = line.split(",", -1).map(_.trim)

    if parts.length != 5 then
      Left(ParseError.MalformedRow(row, line, parts.length))

    else if parts(0).isEmpty then
      Left(ParseError.EmptyEvent(row))

    else
      val eventCode = parts(0)
      val p1 = parts(1)

      eventCode match

        case "WIN" =>
          WinDelta.create(p1, row)
            .map(PlayerEvent.Win.apply)

        case "LOSS" =>
          LossDelta.create(p1, row)
            .map(PlayerEvent.Loss.apply)

        case "RAGE_QUIT" =>
          RagePenalty.create(p1, row)
            .map(PlayerEvent.RageQuit.apply)

        case "SEASON_RESET" =>
          ResetFactor.create(p1, row)
            .map(PlayerEvent.SeasonReset.apply)

        case other =>
          Left(ParseError.UnknownEvent(row, other))


  def parseBatch(
                  lines: List[String]
                ): (List[ParseError], List[PlayerEvent]) =

    lines.zipWithIndex
      .partitionMap { case (line, index) =>
        parseLine(index + 2, line)
      }
