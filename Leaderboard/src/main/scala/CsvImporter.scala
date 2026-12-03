package fp

import scala.io.Source

final case class ImportResult(
                               errors: List[ParseError],
                               events: List[PlayerEvent]
                             )

object CsvImporter:

  def importCsv(resourceName: String): Either[String, ImportResult] =

    val stream =
      Option(getClass.getResourceAsStream(resourceName))

    stream match
      case None =>
        Left(s"CSV file not found: $resourceName")

      case Some(input) =>
        val source = Source.fromInputStream(input, "UTF-8")

        try
          val lines = source.getLines().drop(1).toList

          val (errors, events) =
            CsvParser.parseBatch(lines)

          Right(ImportResult(errors, events))

        catch
          case e: java.io.IOException =>
            Left(s"Cannot read CSV: ${e.getMessage}")

        finally
          source.close()