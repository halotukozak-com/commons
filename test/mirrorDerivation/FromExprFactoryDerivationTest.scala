package halotukozak.mirrorDerivation.fromExpr

import language.experimental.captureChecking
import language.experimental.separationChecking

class FromExprFactoryDerivationTest extends munit.FunSuite:

  test("Mirror-based FromExprFactory derivation (scala/scala3#26541) round-trips all fixtures") {
    assert(Macro.matchApplyPoint, "matchApplyPoint")
    assert(Macro.matchNewPoint, "matchNewPoint")
    assert(Macro.matchNegativePoint, "matchNegativePoint")
    assert(Macro.matchMixed, "matchMixed")
    assert(Macro.matchNestedPerson, "matchNestedPerson")
    assert(Macro.matchDeepCompany, "matchDeepCompany")
    assert(Macro.matchSingleton, "matchSingleton")
    assert(Macro.matchBoxInt, "matchBoxInt")
    assert(Macro.matchBoxBox, "matchBoxBox")
    assert(Macro.matchShapeCircle, "matchShapeCircle")
    assert(Macro.matchShapeRect, "matchShapeRect")
    assert(Macro.matchShapeOrigin, "matchShapeOrigin")
    assert(Macro.matchColorRed, "matchColorRed")
    assert(Macro.matchColorCustom, "matchColorCustom")
    assert(Macro.matchContainer, "matchContainer")
    assert(Macro.matchBlankApply, "matchBlankApply")
    assert(Macro.matchBlankNew, "matchBlankNew")
    assert(Macro.matchResultOk, "matchResultOk")
    assert(Macro.matchResultFail, "matchResultFail")
    assert(Macro.matchVehicleCar, "matchVehicleCar")
    assert(Macro.matchVehicleMotorcycle, "matchVehicleMotorcycle")
    assert(Macro.matchVehicleBicycle, "matchVehicleBicycle")
    assert(Macro.wrongNestedVariantIsNone, "wrongNestedVariantIsNone")
    assert(Macro.matchArithNested, "matchArithNested")
    assert(Macro.matchAscribedPoint, "matchAscribedPoint")
    assert(Macro.matchBracedPoint, "matchBracedPoint")
    assert(Macro.nonMatchingIsNone, "nonMatchingIsNone")
    assert(Macro.wrongTypeIsNone, "wrongTypeIsNone")
    assert(Macro.wrongSumVariantIsNone, "wrongSumVariantIsNone")
    assert(Macro.wrongArityIsNone, "wrongArityIsNone")
    // TODO: re-enable together with `Big25` in the fixtures
    // https://github.com/halotukozak-com/commons/issues/114
    // assert(Macro.roundTripBig25IsNone, "roundTripBig25IsNone")
    assert(Macro.wrongMirrorIsNone, "wrongMirrorIsNone")
    assert(Macro.matchTuple2, "matchTuple2")
    assert(Macro.roundTripTuple5, "roundTripTuple5")
    assert(Macro.roundTrips, "roundTrips")
    assert(Macro.roundTripsContainers, "roundTripsContainers")
    assert(Macro.roundTripsTupleFactories, "roundTripsTupleFactories")
  }
