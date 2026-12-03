package evstation

sealed trait StationEvent
case class StartSession(sessionId: String, portPowerKw: BigDecimal, clientBalance: BigDecimal) extends StationEvent
case class EnergyTransfer(sessionId: String, kwh: BigDecimal, amount: BigDecimal) extends StationEvent
case class TopUp(sessionId: String, amount: BigDecimal) extends StationEvent
case class PromoBonus(sessionId: String, amount: BigDecimal) extends StationEvent
// Коригування балансу: На тариф сесії не впливає.
case class BalanceAdjustment(sessionId: String, amount: BigDecimal) extends StationEvent
case class IdlePenalty(sessionId: String, amount: BigDecimal) extends StationEvent
case class FinishSession(sessionId: String, durationMinutes: Int) extends StationEvent

case class ChargingSession(
  id: String,
  portPowerKw: BigDecimal,
  balance: BigDecimal,
  energyKwh: BigDecimal = 0,
  energyCost: BigDecimal = 0,
  idlePenalty: BigDecimal = 0,
  durationMinutes: Int = 0,
  active: Boolean = true,
  powerStopped: Boolean = false
) {
  def finalCost: BigDecimal = energyCost + idlePenalty
}

case class StationState(sessions: List[ChargingSession] = Nil) {
  def session(id: String): Option[ChargingSession] =
    sessions.find(_.id == id)

  def totalEnergyKwh: BigDecimal =
    sessions.map(_.energyKwh).foldLeft(BigDecimal(0))(_ + _)

  def energySharePercent(sessionId: String): Option[BigDecimal] =
    session(sessionId).map { current =>
      val total = totalEnergyKwh
      if (total == 0) BigDecimal(0)
      else (current.energyKwh / total * 100).setScale(2, BigDecimal.RoundingMode.HALF_UP)
    }

  def top3LongestSessions: List[ChargingSession] =
    sessions
      .filterNot(_.active)
      .sortBy(_.durationMinutes)(Ordering[Int].reverse)
      .take(3)
}

object StationService {

  def applyEvent(state: StationState, event: StationEvent): Either[String, StationState] = event match {
    case StartSession(id, power, balance) =>
      if (id.trim.isEmpty) Left("Порожній ідентифікатор сесії")
      else if (state.session(id).isDefined) Left(s"Сесія $id вже існує")
      else if (power <= 0) Left("Некоректна потужність порту")
      else if (balance <= 0) Left("Некоректний баланс клієнта")
      else Right(state.copy(sessions = ChargingSession(id, power, balance) :: state.sessions))

    case EnergyTransfer(id, kwh, amount) =>
      withActive(state, id) { session =>
        if (session.powerStopped)
          Left("Подачу струму вже зупинено: ліміт коштів вичерпано")
        else if (kwh <= 0)
          Left("Некоректний обсяг енергії")
        else if (amount <= 0)
          Left("Некоректна сума")
        else if (amount > session.balance)
          Left("Овердрафт: недостатньо коштів для передачі енергії")
        else {
          val newBalance = session.balance - amount
          Right(update(state, session.copy(
            balance = newBalance,
            energyKwh = session.energyKwh + kwh,
            energyCost = session.energyCost + amount,
            powerStopped = newBalance == 0
          )))
        }
      }

    case TopUp(id, amount) =>
      addFunds(state, id, amount, "Некоректна сума поповнення")

    case PromoBonus(id, amount) =>
      addFunds(state, id, amount, "Некоректна сума бонусу")

    case BalanceAdjustment(id, amount) =>
      withActive(state, id) { session =>
        if (amount == 0)
          Left("Нульове коригування")
        else if (amount < 0 && -amount > session.balance)
          Left("Овердрафт: коригування перевищує залишок")
        else {
          val newBalance = session.balance + amount
          Right(update(state, session.copy(
            balance = newBalance,
            powerStopped = newBalance == 0
          )))
        }
      }

    case IdlePenalty(id, amount) =>
      withActive(state, id) { session =>
        if (amount <= 0)
          Left("Некоректна сума штрафу")
        else if (amount > session.balance)
          Left("Овердрафт: недостатньо коштів для штрафу за простой")
        else {
          val newBalance = session.balance - amount
          Right(update(state, session.copy(
            balance = newBalance,
            idlePenalty = session.idlePenalty + amount,
            powerStopped = session.powerStopped || newBalance == 0
          )))
        }
      }

    case FinishSession(id, minutes) =>
      withActive(state, id) { session =>
        if (minutes <= 0) Left("Некоректна тривалість сесії")
        else Right(update(state, session.copy(durationMinutes = minutes, active = false)))
      }
  }

  // Програти журнал подій з порожнього стану. Перша помилка зупиняє ланцюжок.
  def processEvents(events: List[StationEvent]): Either[String, StationState] =
    events.foldLeft[Either[String, StationState]](Right(StationState())) { (stateEither, event) =>
      stateEither.flatMap(state => applyEvent(state, event))
    }

  private def withActive(
    state: StationState,
    id: String
  )(use: ChargingSession => Either[String, StationState]): Either[String, StationState] =
    state.session(id) match {
      case None =>
        Left(s"Сесію $id не знайдено")
      case Some(session) if !session.active =>
        Left(s"Сесію $id вже завершено, кабель звільнено")
      case Some(session) =>
        use(session)
    }

  // Поповнення і бонус збільшують залишок. Якщо струм був зупинений, його знову можна подавати.
  private def addFunds(
    state: StationState,
    id: String,
    amount: BigDecimal,
    invalidAmount: String
  ): Either[String, StationState] =
    withActive(state, id) { session =>
      if (amount <= 0) Left(invalidAmount)
      else Right(update(state, session.copy(
        balance = session.balance + amount,
        powerStopped = false
      )))
    }

  private def update(state: StationState, session: ChargingSession): StationState =
    state.copy(sessions = session :: state.sessions.filterNot(_.id == session.id))
}
