package locker

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import java.time.{Duration, Instant}

class LockerAnalyticsSpec extends AnyFlatSpec with Matchers{

  private val baseTime = Instant.parse("2026-11-20T10:00:00Z")

  "LockerAnalytics.freeCellsCount" should "точно рахувати вільні комірки, ігноруючи зайняті та заблоковані" in {
    val initial = LockerState.empty(5)
    LockerAnalytics.freeCellsCount(initial) shouldBe 5 

    val events = List(
      LockerEvent.Deposit(1, "PKG-1", ParcelSize.S, baseTime),
      LockerEvent.Deposit(2, "PKG-2", ParcelSize.M, baseTime),
      LockerEvent.BlockCell(3, baseTime)
    )
    val stateAfter = LockerEngine.processEvents(initial, events).finalState
    LockerAnalytics.freeCellsCount(stateAfter) shouldBe 2

    val stateAfterPickup = LockerEngine
      .applyEvent(stateAfter, LockerEvent.Pickup(1, "PKG-1", baseTime.plus(Duration.ofHours(2))))
      .getOrElse(fail("Очікувалося успішне отримання"))
    LockerAnalytics.freeCellsCount(stateAfterPickup) shouldBe 3
  }

  "LockerAnalytics.averageStorageDuration" should "повертати None, якщо жодної посилки ще не забрали" in {
    val initial = LockerState.empty(3)
    LockerAnalytics.averageStorageDuration(initial) shouldBe None
  }

  it should "рахувати середній час лише для посилок, забраних клієнтами, ігноруючи ExpiredRemoval" in {
    val events = List(

      LockerEvent.Deposit(1, "PKG-1", ParcelSize.S, baseTime),
      LockerEvent.Pickup(1, "PKG-1", baseTime.plus(Duration.ofHours(10))),


      LockerEvent.Deposit(2, "PKG-2", ParcelSize.M, baseTime),
      LockerEvent.Pickup(2, "PKG-2", baseTime.plus(Duration.ofHours(20))),


      LockerEvent.Deposit(3, "PKG-3", ParcelSize.L, baseTime),
      LockerEvent.ExpiredRemoval(3, "PKG-3", baseTime.plus(Duration.ofHours(100)))
    )

    val finalState = LockerEngine.processEvents(LockerState.empty(5), events).finalState


    LockerAnalytics.averageStorageDuration(finalState) shouldBe Some(Duration.ofHours(15))
  }

  "LockerAnalytics.overdueParcels" should "повертати лише посилки, що зберігаються строго довше 3 днів (72 годин)" in {
    val events = List(

      LockerEvent.Deposit(1, "PKG-OLD", ParcelSize.L, baseTime),

      LockerEvent.Deposit(2, "PKG-EXACT-72H", ParcelSize.M, baseTime.plus(Duration.ofHours(1))),

      LockerEvent.Deposit(3, "PKG-FRESH", ParcelSize.S, baseTime.plus(Duration.ofHours(24)))
    )

    val state = LockerEngine.processEvents(LockerState.empty(5), events).finalState
    val checkTime = baseTime.plus(Duration.ofHours(73))

    val overdue = LockerAnalytics.overdueParcels(state, checkTime)

    overdue.map(_.id) shouldBe List("PKG-OLD")
  }
}