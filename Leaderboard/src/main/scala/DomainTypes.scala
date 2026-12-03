package fp

final case class WinDelta private (value: Int)

final case class LossDelta private (value: Int)

final case class RagePenalty private (value: Int)

final case class ResetFactor private (value: BigDecimal)


object WinDelta:

  def create(raw: String, row: Int): Either[ParseError, WinDelta] =

    raw.trim.toIntOption match

      case None =>
        Left(ParseError.InvalidInteger(row, "delta", raw))

      case Some(value) if value < 12 || value > 42 =>
        Left(ParseError.OutOfRange(
          row, "delta", raw, "12", "42"
        ))

      case Some(value) =>
        Right(WinDelta(value))


object LossDelta:

  def create(raw: String, row: Int): Either[ParseError, LossDelta] =

    raw.trim.toIntOption match

      case None =>
        Left(ParseError.InvalidInteger(row, "delta", raw))

      case Some(value) if value < 12 || value > 38 =>
        Left(ParseError.OutOfRange(
          row, "delta", raw, "12", "38"
        ))

      case Some(value) =>
        Right(LossDelta(value))


object RagePenalty:

  def create(raw: String, row: Int): Either[ParseError, RagePenalty] =

    raw.trim.toIntOption match

      case None =>
        Left(ParseError.InvalidInteger(row, "penalty", raw))

      case Some(value) if value < 25 || value > 75 =>
        Left(ParseError.OutOfRange(
          row, "penalty", raw, "25", "75"
        ))

      case Some(value) =>
        Right(RagePenalty(value))


object ResetFactor:

  def create(raw: String, row: Int): Either[ParseError, ResetFactor] =

    scala.util.Try(BigDecimal(raw.trim)).toOption match

      case None =>
        Left(ParseError.InvalidDecimal(
          row, "factor_percent", raw
        ))

      case Some(value) if value < 40 || value > 85 =>
        Left(ParseError.OutOfRange(
          row, "factor_percent", raw, "40", "85"
        ))

      case Some(value) if value.scale > 2 =>
        Left(ParseError.InvalidDecimal(
          row, "factor_percent", raw
        ))

      case Some(value) =>
        Right(ResetFactor(value))
