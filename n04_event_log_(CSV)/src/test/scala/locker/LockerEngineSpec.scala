package locker

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import java.time.{Duration, Instant}

class LockerEngineSpec extends AnyFlatSpec with Matchers{

  private val baseTime = Instant.parse("2026-11-20T10:00:00Z")

  "LockerState.empty" should "створювати поштомат із заданою кількістю вільних комірок" in {
    val state = LockerState.empty(5)

    state.totalCells shouldBe 5
    state.cells should have size 5
    state.cells.values.forall(_ == CellStatus.Free) shouldBe true
    state.activeParcels shouldBe empty
    state.pickedUpHistory shouldBe empty
  }

  it should "викидати помилку при спробі створити поштомат з нульовою або від'ємною кількістю комірок" in {
    an[IllegalArgumentException] should be thrownBy LockerState.empty(0)
    an[IllegalArgumentException] should be thrownBy LockerState.empty(-3)
  }

  "LockerEngine" should "коректно обробляти повний життєвий цикл посилок та комірок" in {
    val initial = LockerState.empty(4)

    val events = List(

      LockerEvent.Deposit(1, "PKG-1", ParcelSize.S, baseTime),
      LockerEvent.Deposit(2, "PKG-2", ParcelSize.L, baseTime.plus(Duration.ofHours(1))),

      LockerEvent.Deposit(1, "PKG-ERR", ParcelSize.M, baseTime.plus(Duration.ofHours(2))),

      LockerEvent.Pickup(1, "PKG-1", baseTime.plus(Duration.ofHours(10))),

      LockerEvent.BlockCell(3, baseTime.plus(Duration.ofHours(12))),

      LockerEvent.ExpiredRemoval(2, "PKG-2", baseTime.plus(Duration.ofHours(80)))
    )

    val report = LockerEngine.processEvents(initial, events)
    val finalState = report.finalState

    report.rejectedEvents should have size 1
    report.rejectedEvents.head._2 shouldBe LockerError.CellAlreadyOccupied(1, "PKG-1")

    finalState.cells(1) shouldBe CellStatus.Free
    finalState.cells(2) shouldBe CellStatus.Free
    finalState.cells(3) shouldBe CellStatus.Blocked
    finalState.cells(4) shouldBe CellStatus.Free
    finalState.activeParcels shouldBe empty

    finalState.pickedUpHistory should have size 1
    finalState.pickedUpHistory.head.parcelId shouldBe "PKG-1"
    finalState.pickedUpHistory.head.duration shouldBe Duration.ofHours(10)
  }

  it should "забороняти закладання посилки в уже зайняту комірку" in {
    val s1 = LockerEngine
      .applyEvent(LockerState.empty(3), LockerEvent.Deposit(1, "PKG-1", ParcelSize.M, baseTime))
      .getOrElse(fail("Очікувалося успішне закладання"))

    val result = LockerEngine.applyEvent(
      s1,
      LockerEvent.Deposit(1, "PKG-2", ParcelSize.S, baseTime.plus(Duration.ofMinutes(30)))
    )

    result shouldBe Left(LockerError.CellAlreadyOccupied(1, "PKG-1"))
  }

  it should "забороняти закладання посилки в заблоковану комірку" in {
    val s1 = LockerEngine
      .applyEvent(LockerState.empty(3), LockerEvent.BlockCell(2, baseTime))
      .getOrElse(fail("Очікувалося успішне блокування"))

    val result = LockerEngine.applyEvent(
      s1,
      LockerEvent.Deposit(2, "PKG-1", ParcelSize.L, baseTime.plus(Duration.ofMinutes(15)))
    )

    result shouldBe Left(LockerError.CellIsBlocked(2))
  }

  it should "забороняти дублювання ідентифікатора активної посилки" in {
    val s1 = LockerEngine
      .applyEvent(LockerState.empty(3), LockerEvent.Deposit(1, "PKG-DUP", ParcelSize.S, baseTime))
      .getOrElse(fail("Очікувалося успішне закладання"))

    val result = LockerEngine.applyEvent(
      s1,
      LockerEvent.Deposit(2, "PKG-DUP", ParcelSize.M, baseTime.plus(Duration.ofMinutes(10)))
    )

    result shouldBe Left(LockerError.DuplicateParcelId("PKG-DUP"))
  }

  it should "повертати помилку при спробі забрати неіснуючу посилку або з іншої комірки" in {
    val s1 = LockerEngine
      .applyEvent(LockerState.empty(3), LockerEvent.Deposit(1, "PKG-1", ParcelSize.S, baseTime))
      .getOrElse(fail("Очікувалося успішне закладання"))

    val notFound = LockerEngine.applyEvent(
      s1,
      LockerEvent.Pickup(1, "UNKNOWN", baseTime.plus(Duration.ofHours(1)))
    )
    notFound shouldBe Left(LockerError.ParcelNotFound("UNKNOWN"))

    val wrongCell = LockerEngine.applyEvent(
      s1,
      LockerEvent.Pickup(2, "PKG-1", baseTime.plus(Duration.ofHours(1)))
    )
    wrongCell shouldBe Left(LockerError.WrongCellForParcel("PKG-1", expectedCellId = 1, actualCellId = 2))
  }

  it should "відхиляти події з невалідним номером комірки або некоректним часом" in {
    val initial = LockerState.empty(3)

    LockerEngine.applyEvent(initial, LockerEvent.Deposit(0, "PKG-1", ParcelSize.S, baseTime)) shouldBe
      Left(LockerError.InvalidCellId(0))

    LockerEngine.applyEvent(initial, LockerEvent.Deposit(99, "PKG-1", ParcelSize.S, baseTime)) shouldBe
      Left(LockerError.InvalidCellId(99))

    val s1 = LockerEngine
      .applyEvent(initial, LockerEvent.Deposit(1, "PKG-1", ParcelSize.S, baseTime))
      .getOrElse(fail("Очікувалося успішне закладання"))

    val pastTime = baseTime.minus(Duration.ofMinutes(5))
    LockerEngine.applyEvent(s1, LockerEvent.Pickup(1, "PKG-1", pastTime)) shouldBe
      Left(LockerError.InvalidTimestamp("PKG-1", baseTime, pastTime))
  }
}