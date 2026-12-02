package gym

import java.time.LocalDate

enum VisitType:
    case Personal, WithGuest

final case class VisitRecord(date: LocalDate, visitType: VisitType)

final case class FreezePeriod(from: LocalDate, until: LocalDate):
    def contains(date: LocalDate): Boolean =
        !date.isBefore(from) && !date.isAfter(until)

enum GymEvent:
    def date: LocalDate

    case ActivateMembership(date: LocalDate, totalVisits: Int, guestVisits: Int)
    case CheckIn(date: LocalDate)
    case CheckInWithGuest(date: LocalDate)
    case FreezeMembership(date: LocalDate, until: LocalDate)

enum GymError:
    case MembershipNotActive
    case AlreadyActivated
    case InvalidPackageSize(totalVisits: Int, guestVisits: Int)
    case InvalidFreezePeriod(from: LocalDate, until: LocalDate)
    case MembershipFrozen(until: LocalDate)
    case NoVisitsRemaining
    case NoGuestVisitsRemaining

final case class MembershipState(isActive: Boolean = false, initialVisits: Int = 0, remainingVisits: Int = 0, initialGuestVisits: Int = 0,
  remainingGuestVisits: Int = 0, freezePeriods: List[FreezePeriod] = Nil, visits: List[VisitRecord] = Nil):
    def activeFreezeOn(date: LocalDate): Option[FreezePeriod] = freezePeriods.find(_.contains(date))

object MembershipState:
    val empty: MembershipState = MembershipState()