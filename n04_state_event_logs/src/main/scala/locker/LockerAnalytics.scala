package locker

import java.time.{Duration, Instant}

object LockerAnalytics:

  private val OverdueThreshold: Duration = Duration.ofDays(3)

  def freeCellsCount(state: LockerState): Int =
    state.cells.values.count(_ == CellStatus.Free)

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