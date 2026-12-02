package locker

import java.time.Instant
import scala.io.Source
import scala.util.Using
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class CsvEventParserSpec extends AnyFlatSpec with Matchers {

  private val baseTime = Instant.parse("2026-11-20T10:00:00Z")

  "CsvEventParser.parseLine" should "коректно парсити валідні рядки всіх 4 типів подій" in {
    CsvEventParser.parseLine("DEPOSIT,14,NMC8F1WH4,M,", 2, baseTime) shouldBe
      Right(LockerEvent.Deposit(14, "NMC8F1WH4", ParcelSize.M, baseTime))

    CsvEventParser.parseLine("PICKUP,18,J94TNUQHJD1,,", 3, baseTime) shouldBe
      Right(LockerEvent.Pickup(18, "J94TNUQHJD1", baseTime))

    CsvEventParser.parseLine("EXPIRED_REMOVAL,21,TXKFV8,,", 4, baseTime) shouldBe
      Right(LockerEvent.ExpiredRemoval(21, "TXKFV8", baseTime))

    CsvEventParser.parseLine("BLOCK_CELL,12,,,", 5, baseTime) shouldBe
      Right(LockerEvent.BlockCell(12, baseTime))
  }

  it should "відкидати у Left невалідні рядки за контрактом (smart constructors)" in {
    CsvEventParser.parseLine("DEPOSIT,24,2KZTEPDBZWA4,__INVALID__,", 2, baseTime) shouldBe
      Left(ParseError.InvalidEnumValue(2, "size_class", "__INVALID__"))

    CsvEventParser.parseLine("DEPOSIT,0,PKG1,S,", 3, baseTime) shouldBe
      Left(ParseError.InvalidQuantity(3, "cell", "0"))

    CsvEventParser.parseLine("DEPOSIT,49,PKG1,S,", 4, baseTime) shouldBe
      Left(ParseError.InvalidQuantity(4, "cell", "49"))

    CsvEventParser.parseLine("PICKUP,5,bad token,,", 5, baseTime) shouldBe
      Left(ParseError.InvalidToken(5, "parcel_id", "bad token"))

    CsvEventParser.parseLine("UNKNOWN_OP,5,PKG1,,", 6, baseTime) shouldBe
      Left(ParseError.UnknownEvent(6, "UNKNOWN_OP"))

    CsvEventParser.parseLine("DEPOSIT,5,PKG1", 7, baseTime).isLeft shouldBe true
    CsvEventParser.parseLine(",5,PKG1,,", 8, baseTime).isLeft shouldBe true
  }

  "CsvEventParser + LockerEngine" should "обробляти коротку ручну послідовність CSV-рядків" in {
    val manualLines = List(
      "event,p1,p2,p3,p4",
      "BLOCK_CELL,12,,,",
      "DEPOSIT,14,NMC8F1WH4,M,",
      "DEPOSIT,24,2KZTEPDBZWA4,__INVALID__,",
      "DEPOSIT,12,PKG_BLOCKED,S,",
      "PICKUP,14,NMC8F1WH4,,"
    )

    val parseResult = CsvEventParser.parseLines(manualLines, baseTime)
    parseResult.totalDataRows shouldBe 5
    parseResult.parseErrors should have size 1
    parseResult.validEvents should have size 4

    val report = LockerEngine.processEvents(LockerState.empty(48), parseResult.validEvents)
    report.rejectedEvents should have size 1
    report.rejectedEvents.head._2 shouldBe LockerError.CellIsBlocked(12)
    LockerAnalytics.checkInvariant(report.finalState) shouldBe Right(())
  }

  it should "обробляти реальний журнал variant_08_parcel_locker.csv (500 000 рядків) та зберігати інваріант" in {
    val stream = Option(getClass.getResourceAsStream("/variant_08_parcel_locker.csv"))
      .getOrElse(fail("Ресурс /variant_08_parcel_locker.csv не знайдено у src/test/resources"))

    val lines = Using.resource(Source.fromInputStream(stream, "UTF-8"))(_.getLines().toVector)
    val parseResult = CsvEventParser.parseLines(lines)

    parseResult.totalDataRows shouldBe 500000
    parseResult.parseErrors.size should (be > 15000 and be < 35000)
    parseResult.validEvents.size should be > 460000

    val report = LockerEngine.processEvents(LockerState.empty(48), parseResult.validEvents)

    LockerAnalytics.checkInvariant(report.finalState) shouldBe Right(())
    val totalAccounted =
      LockerAnalytics.freeCellsCount(report.finalState) +
      LockerAnalytics.occupiedCellsCount(report.finalState) +
      LockerAnalytics.blockedCellsCount(report.finalState)
    totalAccounted shouldBe 48
  }
}