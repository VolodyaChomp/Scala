package runner.bots

import runner.*
import scala.util.Random

/**
 * Рефлексивний бот (поки що на випадковій моделі моторики).
 * Студенти замінюють цю реалізацію на чисті патерн-матчинги в Лекції 2.
 */
class ReflexBot(seed: Long = 202L) extends CyberBot:
  private val rng = new Random(seed)

  override def name: String = "ReflexBot"

  override def decide(observation: Observation): Action =
    val currentLane = observation.hero.lane
    val nextSlice = observation.upcoming.head

    val canMoveLeft = currentLane != Lane.Left
    val canMoveRight = currentLane != Lane.Right

// смертельна перешкода
    val myLaneTrap = nextSlice.hasObstacleAt(currentLane, Height.Low) &&
                     nextSlice.hasObstacleAt(currentLane, Height.High)

// функція чи безпечно перейти на цю смугу
    def isSafeToEnter(lane: Lane): Boolean =
      !nextSlice.hasObstacleAt(lane, Height.Low) &&
      !nextSlice.hasObstacleAt(lane, Height.Mid)
    val safeLeft = canMoveLeft && currentLane.left.exists(isSafeToEnter)
    val safeRight = canMoveRight && currentLane.right.exists(isSafeToEnter)

    if myLaneTrap then
      if safeRight then Action.MoveRight
      else if safeLeft then Action.MoveLeft
      else if canMoveRight then Action.MoveRight
      else Action.MoveLeft
    else

//Логіка що робити з кожной перешкодою окремо
      val hasLow = nextSlice.hasObstacleAt(currentLane, Height.Low)
      val hasMid = nextSlice.hasObstacleAt(currentLane, Height.Mid)

      if hasLow then
        Action.Jump
      else if hasMid then
        Action.Duck
      else
        Action.KeepRunning