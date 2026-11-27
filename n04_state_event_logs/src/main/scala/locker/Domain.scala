package locker

import java.time.{Duration, Instant}

enum ParcelSize:
  case S, M, L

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