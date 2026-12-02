package locker

import java.time.{Duration, Instant}

object LockerAnalytics:

  private val OverdueThreshold: Duration = Duration.ofDays(3)

  def freeCellsCount(state: LockerState): Int =
    state.cells.values.count(_ == CellStatus.Free)

  def blockedCellsCount(state: LockerState): Int =
    state.cells.values.count(_ == CellStatus.Blocked)

  def occupiedCellsCount(state: LockerState): Int =
    state.cells.values.count {
      case CellStatus.Occupied(_) => true
      case _                      => false
    }

  def averageStorageDuration(state: LockerState): Option[Duration] =
    if state.pickedUpHistory.isEmpty then None
    else
      val totalMillis = state.pickedUpHistory.map(_.duration.toMillis).sum
      Some(Duration.ofMillis(totalMillis / state.pickedUpHistory.size))

  def overdueParcels(state: LockerState, now: Instant): List[Parcel] =
    state.activeParcels.values
      .filter(parcel => Duration.between(parcel.depositedAt, now).compareTo(OverdueThreshold) > 0)
      .toList
      .sortBy(_.depositedAt)

  def checkInvariant(state: LockerState): Either[String, Unit] =
    val freeCount = freeCellsCount(state)
    val blockedCount = blockedCellsCount(state)
    val occupiedCells = state.cells.collect { case (id, CellStatus.Occupied(p)) => id -> p }

    if state.cells.size != state.totalCells then
      Left(s"Порушення інваріанта: очікувалось ${state.totalCells} комірок, у стані ${state.cells.size}")
    else if freeCount + occupiedCells.size + blockedCount != state.totalCells then
      Left("Порушення інваріанта: сума статусів комірок не збігається з totalCells")
    else if occupiedCells.size != state.activeParcels.size then
      Left(s"Порушення інваріанта: зайнятих комірок (${occupiedCells.size}) != активних посилок (${state.activeParcels.size})")
    else
      val mismatch = occupiedCells.find { case (cellId, parcel) =>
        parcel.cellId != cellId || !state.activeParcels.get(parcel.id).contains(parcel)
      }
      mismatch match
        case Some((cellId, parcel)) =>
          Left(s"Порушення інваріанта: розсинхронізація посилки ${parcel.id} у комірці $cellId")
        case None =>
          Right(())