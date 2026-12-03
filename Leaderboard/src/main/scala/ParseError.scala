package fp

enum ParseError:

  case MalformedRow(
                     row: Int,
                     raw: String,
                     actualColumns: Int
                   )

  case EmptyEvent(row: Int)

  case UnknownEvent(row: Int, code: String)

  case InvalidInteger(
                       row: Int,
                       field: String,
                       raw: String
                     )

  case InvalidDecimal(
                       row: Int,
                       field: String,
                       raw: String
                     )

  case OutOfRange(
                   row: Int,
                   field: String,
                   value: String,
                   min: String,
                   max: String
                 )


  def message: String = this match

    case MalformedRow(row, raw, actual) =>
      s"Row $row: expected 5 columns, got $actual. Data: $raw"

    case EmptyEvent(row) =>
      s"Row $row: event code is empty"

    case UnknownEvent(row, code) =>
      s"Row $row: unknown event '$code'"

    case InvalidInteger(row, field, raw) =>
      s"Row $row: field '$field' is not a valid integer: '$raw'"

    case InvalidDecimal(row, field, raw) =>
      s"Row $row: field '$field' is not a valid decimal: '$raw'"

    case OutOfRange(row, field, value, min, max) =>
      s"Row $row: '$field' value $value is outside [$min, $max]"
