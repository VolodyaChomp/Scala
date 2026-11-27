package locker

import java.time.Instant

case class ProcessingReport(
    finalState: LockerState,
    rejectedEvents: List[(LockerEvent, LockerError)]
)

object LockerEngine{

  def applyEvent(state: LockerState, event: LockerEvent): Either[LockerError, LockerState] =
    event match
      case LockerEvent.Deposit(cellId, parcelId, size, timestamp) =>
        handleDeposit(state, cellId, parcelId, size, timestamp)
      case LockerEvent.Pickup(cellId, parcelId, timestamp) =>
        handlePickup(state, cellId, parcelId, timestamp)
      case LockerEvent.ExpiredRemoval(cellId, parcelId, timestamp) =>
        handleExpiredRemoval(state, cellId, parcelId, timestamp)
      case LockerEvent.BlockCell(cellId, _) =>
        handleBlockCell(state, cellId)

  private def handleDeposit(
      state: LockerState,
      cellId: Int,
      parcelId: String,
      size: ParcelSize,
      timestamp: Instant
  ): Either[LockerError, LockerState] =
    if parcelId.trim.isEmpty then Left(LockerError.EmptyParcelId)
    else
      state.cells.get(cellId) match
        case None =>
          Left(LockerError.InvalidCellId(cellId))
        case Some(CellStatus.Occupied(existing)) =>
          Left(LockerError.CellAlreadyOccupied(cellId, existing.id))
        case Some(CellStatus.Blocked) =>
          Left(LockerError.CellIsBlocked(cellId))
        case Some(CellStatus.Free) =>
          if state.activeParcels.contains(parcelId) then
            Left(LockerError.DuplicateParcelId(parcelId))
          else
            val parcel = Parcel(parcelId, size, cellId, timestamp)
            Right(
              state.copy(
                cells = state.cells.updated(cellId, CellStatus.Occupied(parcel)),
                activeParcels = state.activeParcels.updated(parcelId, parcel)
              )
            )

  private def handlePickup(
      state: LockerState,
      cellId: Int,
      parcelId: String,
      timestamp: Instant
  ): Either[LockerError, LockerState] =
    validateActiveParcel(state, cellId, parcelId, timestamp).map { parcel =>
      val completed = CompletedStorage(
        parcelId = parcel.id,
        cellId = cellId,
        depositedAt = parcel.depositedAt,
        pickedUpAt = timestamp
      )
      state.copy(
        cells = state.cells.updated(cellId, CellStatus.Free),
        activeParcels = state.activeParcels - parcelId,
        pickedUpHistory = completed :: state.pickedUpHistory
      )
    }

  private def handleExpiredRemoval(
      state: LockerState,
      cellId: Int,
      parcelId: String,
      timestamp: Instant
  ): Either[LockerError, LockerState] =
    validateActiveParcel(state, cellId, parcelId, timestamp).map { _ =>
      state.copy(
        cells = state.cells.updated(cellId, CellStatus.Free),
        activeParcels = state.activeParcels - parcelId
      )
    }

  private def handleBlockCell(
      state: LockerState,
      cellId: Int
  ): Either[LockerError, LockerState] =
    state.cells.get(cellId) match
      case None =>
        Left(LockerError.InvalidCellId(cellId))
      case Some(CellStatus.Occupied(existing)) =>
        Left(LockerError.CellAlreadyOccupied(cellId, existing.id))
      case Some(CellStatus.Free | CellStatus.Blocked) =>
        Right(state.copy(cells = state.cells.updated(cellId, CellStatus.Blocked)))

  private def validateActiveParcel(
      state: LockerState,
      cellId: Int,
      parcelId: String,
      timestamp: Instant
  ): Either[LockerError, Parcel] =
    if !state.cells.contains(cellId) then Left(LockerError.InvalidCellId(cellId))
    else
      state.activeParcels.get(parcelId) match
        case None =>
          Left(LockerError.ParcelNotFound(parcelId))
        case Some(parcel) if parcel.cellId != cellId =>
          Left(LockerError.WrongCellForParcel(parcelId, parcel.cellId, cellId))
        case Some(parcel) if timestamp.isBefore(parcel.depositedAt) =>
          Left(LockerError.InvalidTimestamp(parcelId, parcel.depositedAt, timestamp))
        case Some(parcel) =>
          Right(parcel)

  def processEvents(initialState: LockerState, events: Seq[LockerEvent]): ProcessingReport =
    val (finalState, reversedErrors) = events.foldLeft((initialState, List.empty[(LockerEvent, LockerError)])) {
      case ((currentState, errors), event) =>
        applyEvent(currentState, event) match
          case Right(nextState) => (nextState, errors)
          case Left(err)        => (currentState, (event -> err) :: errors)
    }
    ProcessingReport(finalState, reversedErrors.reverse)
}