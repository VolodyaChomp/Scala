package locker

import java.time.{Duration, Instant}
import scala.util.matching.Regex

enum ParcelSize:
  case S, M, L

object ParcelSize:
  def fromString(raw: String, lineNumber: Int = 0): Either[ParseError, ParcelSize] =
    raw.trim match
      case "S"   => Right(ParcelSize.S)
      case "M"   => Right(ParcelSize.M)
      case "L"   => Right(ParcelSize.L)
      case other => Left(ParseError.InvalidEnumValue(lineNumber, "size_class", other))

final case class CellNumber private (value: Int)

object CellNumber:
  val MinCell: Int = 1
  val MaxCell: Int = 48

  def fromInt(n: Int, lineNumber: Int = 0, maxCells: Int = MaxCell): Either[ParseError, CellNumber] =
    if n >= MinCell && n <= maxCells then Right(new CellNumber(n))
    else Left(ParseError.InvalidQuantity(lineNumber, "cell", n.toString))

  def fromString(raw: String, lineNumber: Int = 0, maxCells: Int = MaxCell): Either[ParseError, CellNumber] =
    raw.trim.toIntOption match
      case Some(n) => fromInt(n, lineNumber, maxCells)
      case None    => Left(ParseError.InvalidQuantity(lineNumber, "cell", raw))

final case class ParcelToken private (value: String)

object ParcelToken:
  private val TokenPattern: Regex = "^[A-Za-z0-9._-]{1,64}$".r

  def fromString(raw: String, lineNumber: Int = 0, field: String = "parcel_id"): Either[ParseError, ParcelToken] =
    if TokenPattern.matches(raw) then Right(new ParcelToken(raw))
    else Left(ParseError.InvalidToken(lineNumber, field, raw))

case class Parcel(
    id: String,
    size: ParcelSize,
    cellId: Int,
    depositedAt: Instant
)

enum CellStatus:
  case Free
  case Occupied(parcel: Parcel)
  case Blocked

case class CompletedStorage(
    parcelId: String,
    cellId: Int,
    depositedAt: Instant,
    pickedUpAt: Instant
):
  def duration: Duration = Duration.between(depositedAt, pickedUpAt)

enum LockerEvent:
  case Deposit(cellId: Int, parcelId: String, size: ParcelSize, timestamp: Instant)
  case Pickup(cellId: Int, parcelId: String, timestamp: Instant)
  case ExpiredRemoval(cellId: Int, parcelId: String, timestamp: Instant)
  case BlockCell(cellId: Int, timestamp: Instant)

enum ParseError:
  case MalformedRow(lineNumber: Int, raw: String, reason: String)
  case UnknownEvent(lineNumber: Int, eventCode: String)
  case InvalidQuantity(lineNumber: Int, field: String, raw: String)
  case InvalidToken(lineNumber: Int, field: String, raw: String)
  case InvalidEnumValue(lineNumber: Int, field: String, raw: String)

enum LockerError:
  case InvalidCellId(cellId: Int)
  case EmptyParcelId
  case CellAlreadyOccupied(cellId: Int, existingParcelId: String)
  case CellIsBlocked(cellId: Int)
  case DuplicateParcelId(parcelId: String)
  case ParcelNotFound(parcelId: String)
  case WrongCellForParcel(parcelId: String, expectedCellId: Int, actualCellId: Int)
  case InvalidTimestamp(parcelId: String, depositedAt: Instant, eventTime: Instant)

case class LockerState(
    totalCells: Int,
    cells: Map[Int, CellStatus],
    activeParcels: Map[String, Parcel],
    pickedUpHistory: List[CompletedStorage]
)

object LockerState:
  def empty(totalCells: Int): LockerState =
    require(totalCells > 0, "Кількість комірок має бути більшою за нуль")
    val initialCells = (1 to totalCells).map(_ -> CellStatus.Free).toMap
    LockerState(
      totalCells = totalCells,
      cells = initialCells,
      activeParcels = Map.empty,
      pickedUpHistory = Nil
    )