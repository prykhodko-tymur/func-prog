package gym

import java.time.LocalDate
import org.scalatest.funsuite.AnyFunSuite
import GymEvent.*
import GymError.*

class MembershipEngineSpec extends AnyFunSuite:

  private def d(month: Int, day: Int): LocalDate = LocalDate.of(2026, month, day)

  test("Повний життєвий цикл абонемента коректно обробляє події та рахує аналітику") {
    val events = List(
      ActivateMembership(date = d(5, 1), totalVisits = 20, guestVisits = 2),
      CheckIn(date = d(5, 2)),
      CheckIn(date = d(5, 4)),
      CheckInWithGuest(date = d(5, 6)),
      FreezeMembership(date = d(5, 10), until = d(5, 20)),
      CheckIn(date = d(5, 21))
    )

    val result = MembershipEngine.processEvents(events)

    assert(result.isRight)
    val finalState = result.toOption.get

    assert(MembershipAnalytics.remainingVisits(finalState) == 17)
    assert(finalState.remainingGuestVisits == 1)

    val usedPercent = MembershipAnalytics.usedVisitsPercentage(finalState)
    assert(math.abs(usedPercent - 15.0) < 0.01)

    val history = MembershipAnalytics.visitHistory(finalState)
    assert(
      history == List(
        VisitRecord(d(5, 2), VisitType.Personal),
        VisitRecord(d(5, 4), VisitType.Personal),
        VisitRecord(d(5, 6), VisitType.WithGuest),
        VisitRecord(d(5, 21), VisitType.Personal)
      )
    )
  }

  test("Забороняє прохід через турнікет, якщо абонемент заморожено") {
    val events = List(
      ActivateMembership(d(5, 1), totalVisits = 10, guestVisits = 1),
      FreezeMembership(d(5, 5), until = d(5, 15)),
      CheckIn(d(5, 10))
    )

    assert(MembershipEngine.processEvents(events) == Left(MembershipFrozen(d(5, 15))))
  }

  test("Забороняє гостьовий візит, якщо абонемент заморожено") {
    val events = List(
      ActivateMembership(d(5, 1), totalVisits = 10, guestVisits = 1),
      FreezeMembership(d(5, 5), until = d(5, 15)),
      CheckInWithGuest(d(5, 5))
    )

    assert(MembershipEngine.processEvents(events) == Left(MembershipFrozen(d(5, 15))))
  }

  test("Забороняє прохід через турнікет, коли закінчилися заняття") {
    val events = List(
      ActivateMembership(d(5, 1), totalVisits = 2, guestVisits = 0),
      CheckIn(d(5, 2)),
      CheckIn(d(5, 3)),
      CheckIn(d(5, 4)) // 3-й візит при пакеті на 2 заняття
    )

    assert(MembershipEngine.processEvents(events) == Left(NoVisitsRemaining))
  }

  test("Забороняє гостьовий візит, коли вичерпано ліміт гостьових відвідувань") {
    val events = List(
      ActivateMembership(d(5, 1), totalVisits = 10, guestVisits = 1),
      CheckInWithGuest(d(5, 2)),
      CheckInWithGuest(d(5, 3))
    )

    assert(MembershipEngine.processEvents(events) == Left(NoGuestVisitsRemaining))
  }

  test("Забороняє вхід до активації та відхиляє повторну активацію") {
    val checkInBeforeActivation = MembershipEngine.applyEvent(
      MembershipState.empty,
      CheckIn(d(5, 1))
    )
    assert(checkInBeforeActivation == Left(MembershipNotActive))

    val doubleActivation = MembershipEngine.processEvents(
      List(
        ActivateMembership(d(5, 1), totalVisits = 10, guestVisits = 1),
        ActivateMembership(d(5, 2), totalVisits = 5, guestVisits = 0)
      )
    )
    assert(doubleActivation == Left(AlreadyActivated))
  }