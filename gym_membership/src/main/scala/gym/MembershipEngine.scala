package gym

import java.time.LocalDate
import GymEvent.*
import GymError.*

object MembershipEngine:

  // Правило валідації
  type Rule = MembershipState => Either[GymError, Unit]

  private def requireActive: Rule = state =>
    Either.cond(state.isActive, (), MembershipNotActive)

  private def requireNotActive: Rule = state =>
    Either.cond(!state.isActive, (), AlreadyActivated)

  private def requireNotFrozen(date: LocalDate): Rule = state =>
    state.activeFreezeOn(date) match
      case Some(period) => Left(MembershipFrozen(period.until))
      case None         => Right(())

  private def requireVisits(min: Int): Rule = state =>
    Either.cond(state.remainingVisits >= min, (), NoVisitsRemaining)

  private def requireGuestVisits(min: Int): Rule = state =>
    Either.cond(state.remainingGuestVisits >= min, (), NoGuestVisitsRemaining)

  private def validateAll(state: MembershipState, rules: List[Rule]): Either[GymError, Unit] =
    rules.foldLeft[Either[GymError, Unit]](Right(())) { (acc, rule) => acc.flatMap(_ => rule(state)) }


  def applyEvent(state: MembershipState, event: GymEvent): Either[GymError, MembershipState] = event match
    case ActivateMembership(_, totalVisits, guestVisits) =>
      val validPackage: Rule = _ =>
        Either.cond(totalVisits > 0 && guestVisits >= 0, (), InvalidPackageSize(totalVisits, guestVisits))

      validateAll(state, List(requireNotActive, validPackage)).map { _ =>
        state.copy(isActive = true, initialVisits = totalVisits, remainingVisits = totalVisits,
          initialGuestVisits = guestVisits, remainingGuestVisits = guestVisits)
      }

    case CheckIn(date) =>
      val rules = List(requireActive, requireNotFrozen(date), requireVisits(1))
      validateAll(state, rules).map { _ =>
        state.copy(remainingVisits = state.remainingVisits - 1, visits = VisitRecord(date, VisitType.Personal) :: state.visits)
      }

    case CheckInWithGuest(date) =>
      val rules = List(requireActive, requireNotFrozen(date), requireGuestVisits(1))
      validateAll(state, rules).map { _ =>
        state.copy(remainingGuestVisits = state.remainingGuestVisits - 1, visits = VisitRecord(date, VisitType.WithGuest) :: state.visits)
      }

    case FreezeMembership(from, until) =>
      val validRange: Rule = _ =>
        Either.cond(!until.isBefore(from), (), InvalidFreezePeriod(from, until))

      validateAll(state, List(requireActive, validRange)).map { _ =>
        state.copy(freezePeriods = FreezePeriod(from, until) :: state.freezePeriods)
      }

  def processEvents(events: List[GymEvent], initial: MembershipState = MembershipState.empty): Either[GymError, MembershipState] =
    events.foldLeft[Either[GymError, MembershipState]](Right(initial)) {
      (stateEither, event) => stateEither.flatMap(state => applyEvent(state, event))
    }

object MembershipAnalytics:

  // Кількість занять, що залишилися
  def remainingVisits(state: MembershipState): Int =
    state.remainingVisits

  // Відсоток використаних занять
  def usedVisitsPercentage(state: MembershipState): Double =
    if state.initialVisits <= 0 then 0.0
    else
      val used = state.initialVisits - state.remainingVisits
      (used.toDouble / state.initialVisits) * 100.0

  // Історія відвідувань клубу за датами
  def visitHistory(state: MembershipState): List[VisitRecord] =
    state.visits.sortBy(_.date.toEpochDay)

  // Фільтрація історії через предикат
  def filterVisits(state: MembershipState)(predicate: VisitRecord => Boolean): List[VisitRecord] =
    visitHistory(state).filter(predicate)

  // Групування відвідувань по датах
  def visitsCountByDate(state: MembershipState): Map[LocalDate, Int] =
    state.visits.groupBy(_.date).view.mapValues(_.size).toMap