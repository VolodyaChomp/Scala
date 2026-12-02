package locker

import java.nio.file.{Files, Path}
import java.time.Instant
import scala.io.Source
import scala.util.Using

case class CsvParseResult(
    totalDataRows: Int,
    parseErrors: List[ParseError],
    validEvents: List[LockerEvent]
)

object CsvEventParser:
  val DefaultBaseTime: Instant = Instant.parse("2026-11-20T00:00:00Z")
  val StepSeconds: Long = 30L

  def parseLine(
      line: String,
      lineNumber: Int,
      timestamp: Instant,
      maxCells: Int = CellNumber.MaxCell
  ): Either[ParseError, LockerEvent] =
    val cols = line.split(",", -1)
    if cols.length != 5 then
      Left(ParseError.MalformedRow(lineNumber, line, s"Очікувалось 5 колонок, отримано ${cols.length}"))
    else
      val eventCode = cols(0).trim
      val p1 = cols(1)
      val p2 = cols(2)
      val p3 = cols(3)

      if eventCode.isEmpty then
        Left(ParseError.MalformedRow(lineNumber, line, "Порожній код події"))
      else
        eventCode match
          case "DEPOSIT" =>
            for
              cell <- CellNumber.fromString(p1, lineNumber, maxCells)
              parcelId <- ParcelToken.fromString(p2, lineNumber, "parcel_id")
              size <- ParcelSize.fromString(p3, lineNumber)
            yield LockerEvent.Deposit(cell.value, parcelId.value, size, timestamp)

          case "PICKUP" =>
            for
              cell <- CellNumber.fromString(p1, lineNumber, maxCells)
              parcelId <- ParcelToken.fromString(p2, lineNumber, "parcel_id")
            yield LockerEvent.Pickup(cell.value, parcelId.value, timestamp)

          case "EXPIRED_REMOVAL" =>
            for
              cell <- CellNumber.fromString(p1, lineNumber, maxCells)
              parcelId <- ParcelToken.fromString(p2, lineNumber, "parcel_id")
            yield LockerEvent.ExpiredRemoval(cell.value, parcelId.value, timestamp)

          case "BLOCK_CELL" =>
            for
              cell <- CellNumber.fromString(p1, lineNumber, maxCells)
            yield LockerEvent.BlockCell(cell.value, timestamp)

          case unknown =>
            Left(ParseError.UnknownEvent(lineNumber, unknown))

  def parseLines(
      lines: Seq[String],
      baseTime: Instant = DefaultBaseTime,
      maxCells: Int = CellNumber.MaxCell
  ): CsvParseResult =
    val nonEmpty = lines.zipWithIndex
      .map { case (raw, idx) => (raw.stripLineEnd, idx + 1) }
      .filter { case (raw, _) => raw.trim.nonEmpty }

    val dataRows = nonEmpty match
      case (first, _) +: tail if first.trim.toLowerCase.startsWith("event,") => tail
      case all                                                             => all

    val parsed = dataRows.map { case (raw, lineNum) =>
      val ts = baseTime.plusSeconds(lineNum.toLong * StepSeconds)
      parseLine(raw, lineNum, ts, maxCells)
    }

    val (errors, events) = parsed.toList.partitionMap(identity)
    CsvParseResult(
      totalDataRows = dataRows.size,
      parseErrors = errors,
      validEvents = events
    )

  def parseFile(
      path: Path,
      baseTime: Instant = DefaultBaseTime,
      maxCells: Int = CellNumber.MaxCell
  ): Either[String, CsvParseResult] =
    if !Files.exists(path) then
      Left(s"Файл журналу не знайдено: ${path.toAbsolutePath}")
    else
      Using(Source.fromFile(path.toFile, "UTF-8")) { source =>
        parseLines(source.getLines().toVector, baseTime, maxCells)
      }.toEither.left.map(ex => s"Помилка читання CSV: ${ex.getMessage}")