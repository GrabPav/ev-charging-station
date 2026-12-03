package evstation

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class EvChargingSpec extends AnyFlatSpec with Matchers {

  "StationService" should "рахувати рахунок сесії, енергію за зміну і топ-3" in {
    // S1: старт -> енергія -> бонус -> ще енергія -> штраф -> завершення
    // Далі ще три коротші сесії, щоб було з чого зібрати топ-3.
    val events = List(
      StartSession("S1", BigDecimal("150"), BigDecimal("200")),
      EnergyTransfer("S1", BigDecimal("10"), BigDecimal("80")),
      PromoBonus("S1", BigDecimal("50")),
      BalanceAdjustment("S1", BigDecimal("-10")),
      EnergyTransfer("S1", BigDecimal("6"), BigDecimal("48")),
      IdlePenalty("S1", BigDecimal("22")),
      FinishSession("S1", 95),

      StartSession("S2", BigDecimal("50"), BigDecimal("100")),
      EnergyTransfer("S2", BigDecimal("4"), BigDecimal("32")),
      FinishSession("S2", 40),

      StartSession("S3", BigDecimal("120"), BigDecimal("60")),
      EnergyTransfer("S3", BigDecimal("7"), BigDecimal("56")),
      FinishSession("S3", 70),

      StartSession("S4", BigDecimal("22"), BigDecimal("40")),
      TopUp("S4", BigDecimal("10")),
      EnergyTransfer("S4", BigDecimal("3"), BigDecimal("25")),
      FinishSession("S4", 25)
    )

    val result = StationService.processEvents(events)
    result.isRight shouldBe true

    val state = result.getOrElse(StationState())
    val s1 = state.session("S1").getOrElse(fail("S1 має існувати"))

    // 80 + 48 = 128 за енергію, штраф 22, разом 150.
    // Залишок: 200 - 80 + 50 - 10 - 48 - 22 = 90. Коригування в тариф не входить.
    s1.finalCost shouldBe BigDecimal("150")
    s1.energyCost shouldBe BigDecimal("128")
    s1.idlePenalty shouldBe BigDecimal("22")
    s1.balance shouldBe BigDecimal("90")
    s1.energyKwh shouldBe BigDecimal("16")
    s1.active shouldBe false

    // 16 + 4 + 7 + 3 = 30 кВт·год за зміну. Частка S1 = 16 / 30 * 100
    state.totalEnergyKwh shouldBe BigDecimal("30")
    state.energySharePercent("S1") shouldBe Some(BigDecimal("53.33"))

    // Найдовші завершені сесії: 95, 70 і 40 хвилин
    state.top3LongestSessions.map(_.id) shouldBe List("S1", "S3", "S2")
    state.top3LongestSessions.map(_.durationMinutes) shouldBe List(95, 70, 40)
  }

  it should "зупиняти струм, коли баланс закінчився, і знову дозволяти його після поповнення" in {
    val started = StationService.applyEvent(
      StationState(),
      StartSession("S", BigDecimal("50"), BigDecimal("30"))
    )
    val state = started.getOrElse(fail("сесія має стартувати"))

    val drained = StationService.applyEvent(state, EnergyTransfer("S", BigDecimal("4"), BigDecimal("30")))
    val afterLimit = drained.getOrElse(fail("списання в межах балансу має пройти"))
    val session = afterLimit.session("S").getOrElse(fail("сесія S має існувати"))

    session.balance shouldBe BigDecimal(0)
    session.powerStopped shouldBe true

    val blocked = StationService.applyEvent(afterLimit, EnergyTransfer("S", BigDecimal("1"), BigDecimal("5")))
    blocked.isLeft shouldBe true
    blocked.left.getOrElse("") shouldBe "Подачу струму вже зупинено: ліміт коштів вичерпано"

    val toppedUp = StationService.applyEvent(afterLimit, TopUp("S", BigDecimal("20")))
    val afterTopUp = toppedUp.getOrElse(fail("поповнення має пройти"))
    afterTopUp.session("S").getOrElse(fail("сесія S має існувати")).powerStopped shouldBe false

    val resumed = StationService.applyEvent(afterTopUp, EnergyTransfer("S", BigDecimal("1"), BigDecimal("10")))
    val charging = resumed.getOrElse(fail("після поповнення зарядка має продовжитись"))
    charging.session("S").getOrElse(fail("сесія S має існувати")).balance shouldBe BigDecimal("10")
  }

  it should "відхиляти списання понад баланс і не змінювати стан" in {
    val started = StationService.applyEvent(
      StationState(),
      StartSession("S", BigDecimal("50"), BigDecimal("10"))
    )
    val state = started.getOrElse(fail("сесія має стартувати"))

    val rejected = StationService.applyEvent(state, EnergyTransfer("S", BigDecimal("3"), BigDecimal("15")))

    rejected.isLeft shouldBe true
    rejected.left.getOrElse("") shouldBe "Овердрафт: недостатньо коштів для передачі енергії"

    // Велика передача не пройшла, тому енергія і баланс лишилися як після старту
    state.session("S").getOrElse(fail("сесія S має існувати")).balance shouldBe BigDecimal("10")
    state.session("S").getOrElse(fail("сесія S має існувати")).energyKwh shouldBe BigDecimal(0)
    state.session("S").getOrElse(fail("сесія S має існувати")).powerStopped shouldBe false

    val adjustment = StationService.applyEvent(state, BalanceAdjustment("S", BigDecimal("-11")))
    adjustment.isLeft shouldBe true
    adjustment.left.getOrElse("") shouldBe "Овердрафт: коригування перевищує залишок"
  }

  it should "не пускати події в сесію після звільнення кабелю" in {
    val events = List(
      StartSession("S", BigDecimal("50"), BigDecimal("40")),
      EnergyTransfer("S", BigDecimal("2"), BigDecimal("16")),
      FinishSession("S", 20)
    )
    val state = StationService.processEvents(events).getOrElse(fail("сесія має завершитись"))

    val afterCableReleased = StationService.applyEvent(state, IdlePenalty("S", BigDecimal("5")))
    afterCableReleased.isLeft shouldBe true
    afterCableReleased.left.getOrElse("") shouldBe "Сесію S вже завершено, кабель звільнено"
    state.session("S").getOrElse(fail("сесія S має існувати")).finalCost shouldBe BigDecimal("16")
  }
}
