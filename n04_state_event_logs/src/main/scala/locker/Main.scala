package locker

import java.time.{Duration, Instant}

@main def runSmartLockerDemo(): Unit =
  val initialState = LockerState.empty(totalCells = 10)
  val baseTime = Instant.parse("2026-11-20T10:00:00Z")

  val events = List(

    LockerEvent.Deposit(1, "PKG-101", ParcelSize.M, baseTime),
    LockerEvent.Deposit(2, "PKG-102", ParcelSize.S, baseTime.plus(Duration.ofHours(2))),
    LockerEvent.Deposit(3, "PKG-103", ParcelSize.L, baseTime.plus(Duration.ofHours(4))),


    LockerEvent.Deposit(1, "PKG-ERR-1", ParcelSize.S, baseTime.plus(Duration.ofHours(5))),


    LockerEvent.Pickup(1, "PKG-101", baseTime.plus(Duration.ofHours(26))),


    LockerEvent.BlockCell(5, baseTime.plus(Duration.ofHours(30))),


    LockerEvent.Deposit(5, "PKG-ERR-2", ParcelSize.M, baseTime.plus(Duration.ofHours(31))),


    LockerEvent.ExpiredRemoval(2, "PKG-102", baseTime.plus(Duration.ofHours(80)))
  )

  val report = LockerEngine.processEvents(initialState, events)
  val state = report.finalState


  val currentTime = baseTime.plus(Duration.ofHours(90))

  println(s"Усього комірок: ${state.totalCells}")
  println(s"Вільних комірок зараз: ${LockerAnalytics.freeCellsCount(state)}")

  val avgDurationText = LockerAnalytics
    .averageStorageDuration(state)
    .map(d => s"${d.toHours} год. ${d.toMinutesPart} хв.")
    .getOrElse("немає забраних посилок")
  println(s"Середній час зберігання забраних посилок: $avgDurationText")

  val overdue = LockerAnalytics.overdueParcels(state, currentTime)
  println(s"Посилки, що зберігаються довше 3 днів (${overdue.size} шт.):")
  overdue.foreach { p =>
    val hours = Duration.between(p.depositedAt, currentTime).toHours
    println(s"  - ${p.id} (комірка №${p.cellId}, розмір ${p.size}, у комірці вже $hours год.)")
  }

  println(s"Відхилені події (${report.rejectedEvents.size} шт.):")
  report.rejectedEvents.foreach { case (ev, err) =>
    println(s"  - $ev -> Помилка: $err")
  }