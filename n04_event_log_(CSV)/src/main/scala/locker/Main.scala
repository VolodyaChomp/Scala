package locker

import java.nio.file.{Files, Paths}

@main def runSmartLockerDemo(): Unit =
  val candidates = List(
    Paths.get("src", "test", "resources", "variant_08_parcel_locker.csv"),
    Paths.get("generated", "variant_08_parcel_locker.csv")
  )
  val csvPath = candidates.find(Files.exists(_)).getOrElse(candidates.head)
  val totalCells = CellNumber.MaxCell

  CsvEventParser.parseFile(csvPath, maxCells = totalCells) match
    case Left(fileError) =>
      println(s"Помилка відкриття файлу: $fileError")
      println("Згенеруйте файл командою: python generate_event_logs.py --variant 8 --rows 500000")

    case Right(parseResult) =>
      val errorRate =
        if parseResult.totalDataRows == 0 then 0.0
        else parseResult.parseErrors.size.toDouble / parseResult.totalDataRows * 100.0

      println("=== ІМПОРТ ЖУРНАЛУ ПОДІЙ (ВАРІАНТ 8: РОЗУМНИЙ ПОШТОМАТ) ===")
      println(s"Файл: $csvPath")
      println(s"Усього рядків даних: ${parseResult.totalDataRows}")
      println(f"Валідних подій (Right): ${parseResult.validEvents.size}")
      println(f"Відкинуто парсером (Left): ${parseResult.parseErrors.size} ($errorRate%.2f%%)")

      val initialState = LockerState.empty(totalCells)
      val report = LockerEngine.processEvents(initialState, parseResult.validEvents)
      val state = report.finalState

      val endTime = CsvEventParser.DefaultBaseTime.plusSeconds(
        (parseResult.totalDataRows.toLong + 1) * CsvEventParser.StepSeconds
      )

      println("\n=== РЕЗУЛЬТАТИ ЗГОРТАННЯ СТАНУ ТА АНАЛІТИКА ===")
      println(s"Усього комірок: ${state.totalCells}")
      println(s"Вільних комірок: ${LockerAnalytics.freeCellsCount(state)}")
      println(s"Зайнятих комірок: ${LockerAnalytics.occupiedCellsCount(state)}")
      println(s"Заблокованих комірок: ${LockerAnalytics.blockedCellsCount(state)}")
      println(s"Успішно видано клієнтам (PICKUP): ${state.pickedUpHistory.size}")
      println(s"Відхилено бізнес-валідацією (доменні аномалії): ${report.rejectedEvents.size}")

      val avgDurationText = LockerAnalytics
        .averageStorageDuration(state)
        .map(d => s"${d.toHours} год. ${d.toMinutesPart} хв.")
        .getOrElse("немає забраних посилок")
      println(s"Середній час зберігання забраних посилок: $avgDurationText")

      val overdue = LockerAnalytics.overdueParcels(state, endTime)
      println(s"Прострочених посилок (> 3 днів): ${overdue.size} шт.")

      val invariantStatus = LockerAnalytics.checkInvariant(state) match
        case Right(()) => "OK (forbid_deposit_to_occupied_or_blocked_cell дотримано)"
        case Left(msg) => s"ПОМИЛКА: $msg"
      println(s"Перевірка інваріанта: $invariantStatus")