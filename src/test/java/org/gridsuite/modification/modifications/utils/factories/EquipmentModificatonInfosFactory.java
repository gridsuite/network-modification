/**
 * Copyright (c) 2026, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.modifications.utils.factories;

import com.powsybl.iidm.network.*;
import com.powsybl.iidm.network.extensions.ConnectablePosition;
import com.powsybl.iidm.network.regulation.RegulationMode;
import org.gridsuite.modification.dto.*;

import java.time.Instant;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.UUID;

import static org.gridsuite.modification.modifications.utils.factories.FactoriesConstants.*;
import static org.gridsuite.modification.utils.NetworkUtil.createShuntCompensator;

/**
 * @author Bassel El Cheikh <bassel.el-cheikh_externe at rte-france.com>
 */
public final class EquipmentModificatonInfosFactory {

    private EquipmentModificatonInfosFactory() {
    }

    public static BalancesAdjustmentModificationInfos buildBalancesAdjustment() {
        return BalancesAdjustmentModificationInfos.builder()
                .areas(List.of(
                        BalancesAdjustmentAreaInfos.builder()
                                .name("FR")
                                .countries(List.of(Country.FR))
                                .netPosition(-45d)
                                .shiftType(ShiftType.PROPORTIONAL)
                                .shiftEquipmentType(ShiftEquipmentType.GENERATOR)
                                .build(),
                        BalancesAdjustmentAreaInfos.builder()
                                .name("NE")
                                .countries(List.of(Country.NE))
                                .netPosition(-54d)
                                .shiftType(ShiftType.BALANCED)
                                .shiftEquipmentType(ShiftEquipmentType.GENERATOR)
                                .build(),
                        BalancesAdjustmentAreaInfos.builder()
                                .name("GE")
                                .countries(List.of(Country.GE))
                                .netPosition(0d)
                                .shiftType(ShiftType.PROPORTIONAL)
                                .shiftEquipmentType(ShiftEquipmentType.LOAD)
                                .build(),
                        BalancesAdjustmentAreaInfos.builder()
                                .name("AU")
                                .countries(List.of(Country.AU))
                                .netPosition(100d)
                                .shiftType(ShiftType.BALANCED)
                                .shiftEquipmentType(ShiftEquipmentType.LOAD)
                                .build()
                ))
                .withLoadFlow(false)
                .build();
    }

    public static BatteryModificationInfos buildBatteryModification() {
        return BatteryModificationInfos.builder()
                .stashed(false)
                .equipmentId("v3Battery")
                .equipmentName(new AttributeModification<>("newV1Battery", OperationType.SET))
                .voltageLevelId(new AttributeModification<>("v2", OperationType.SET))
                .busOrBusbarSectionId(new AttributeModification<>("1B", OperationType.SET))
                .targetP(new AttributeModification<>(80.0, OperationType.SET))
                .targetQ(new AttributeModification<>(40.0, OperationType.SET))
                .minP(new AttributeModification<>(0., OperationType.SET))
                .maxP(new AttributeModification<>(100., OperationType.SET))
                .minQ(new AttributeModification<>(-100., OperationType.SET))
                .maxP(new AttributeModification<>(100., OperationType.SET))
                .reactiveCapabilityCurvePoints(List.of(
                        new ReactiveCapabilityCurvePointsInfos(100., 100.,
                                0.1),
                        new ReactiveCapabilityCurvePointsInfos(100., 100.,
                                150.)))
                .droop(new AttributeModification<>(0.1f, OperationType.SET))
                .directTransX(new AttributeModification<>(0.1, OperationType.SET))
                .stepUpTransformerX(new AttributeModification<>(0.2, OperationType.SET))
                .participate(new AttributeModification<>(true, OperationType.SET))
                .reactiveCapabilityCurve(new AttributeModification<>(true, OperationType.SET))
                .pMeasurementValue(new AttributeModification<>(10.0, OperationType.SET))
                .pMeasurementValidity(new AttributeModification<>(false, OperationType.SET))
                .qMeasurementValue(new AttributeModification<>(0.5, OperationType.SET))
                .qMeasurementValidity(new AttributeModification<>(true, OperationType.SET))
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
                .targetV(new AttributeModification<>(48.0, OperationType.SET))
                .voltageRegulationOn(new AttributeModification<>(true, OperationType.SET))
                .voltageRegulationType(
                        new AttributeModification<>(VoltageRegulationType.DISTANT, OperationType.SET))
                .regulatingTerminalId(new AttributeModification<>("v2load", OperationType.SET))
                .regulatingTerminalType(new AttributeModification<>("LOAD", OperationType.SET))
                .regulatingTerminalVlId(new AttributeModification<>("v1", OperationType.SET))
                .build();
    }

    public static GeneratorModificationInfos buildGeneratorModification() {
        return GeneratorModificationInfos.builder()
                .stashed(false)
                .equipmentId("idGenerator")
                .energySource(new AttributeModification<>(EnergySource.SOLAR, OperationType.SET))
                .equipmentName(new AttributeModification<>("newV1Generator", OperationType.SET))
                .voltageLevelId(new AttributeModification<>("v2", OperationType.SET))
                .busOrBusbarSectionId(new AttributeModification<>("1B", OperationType.SET))
                .connectionName(new AttributeModification<>("idGenerator", OperationType.SET))
                .connectionPosition(new AttributeModification<>(1, OperationType.SET))
                .connectionDirection(new AttributeModification<>(ConnectablePosition.Direction.TOP, OperationType.SET))
                .targetP(new AttributeModification<>(80.0, OperationType.SET))
                .targetQ(new AttributeModification<>(40.0, OperationType.SET))
                .targetV(new AttributeModification<>(48.0, OperationType.SET))
                .voltageRegulationOn(new AttributeModification<>(false, OperationType.SET))
                .minP(new AttributeModification<>(0., OperationType.SET))
                .maxP(new AttributeModification<>(100., OperationType.SET))
                .ratedS(new AttributeModification<>(220., OperationType.SET))
                .voltageRegulationType(
                        new AttributeModification<>(VoltageRegulationType.DISTANT, OperationType.SET))
                .plannedActivePowerSetPoint(new AttributeModification<>(10., OperationType.SET))
                .marginalCost(new AttributeModification<>(0.1, OperationType.SET))
                .plannedOutageRate(new AttributeModification<>(.30, OperationType.SET))
                .forcedOutageRate(new AttributeModification<>(.40, OperationType.SET))
                .minQ(new AttributeModification<>(-100., OperationType.SET))
                .maxQ(new AttributeModification<>(100., OperationType.SET))
                .reactiveCapabilityCurvePoints(List.of(
                        new ReactiveCapabilityCurvePointsInfos(100., 100., 0.1),
                        new ReactiveCapabilityCurvePointsInfos(100., 100., 150.)))
                .droop(new AttributeModification<>(0.1f, OperationType.SET))
                .participate(new AttributeModification<>(true, OperationType.SET))
                .directTransX(new AttributeModification<>(0.1, OperationType.SET))
                .stepUpTransformerX(new AttributeModification<>(0.1, OperationType.SET))
                .regulatingTerminalId(new AttributeModification<>("v2load", OperationType.SET))
                .regulatingTerminalType(new AttributeModification<>("LOAD", OperationType.SET))
                .regulatingTerminalVlId(new AttributeModification<>("v1", OperationType.SET))
                .qPercent(new AttributeModification<>(0.1, OperationType.SET))
                .reactiveCapabilityCurve(new AttributeModification<>(true, OperationType.SET))
                .pMeasurementValue(new AttributeModification<>(MEASUREMENT_P_VALUE, OperationType.SET))
                .pMeasurementValidity(new AttributeModification<>(MEASUREMENT_P_VALID, OperationType.SET))
                .qMeasurementValue(new AttributeModification<>(MEASUREMENT_Q_VALUE, OperationType.SET))
                .qMeasurementValidity(new AttributeModification<>(MEASUREMENT_Q_VALID, OperationType.SET))
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
                .build();
    }

    public static EquipmentAttributeModificationInfos buildEquipmentAttributeModification() {
        return EquipmentAttributeModificationInfos.builder()
                .stashed(false)
                .equipmentType(IdentifiableType.SWITCH)
                .equipmentAttributeName("open")
                .equipmentAttributeValue(true)
                .equipmentId("v1b1")
                .build();
    }

    public static LccModificationInfos buildLccModification() {
        return LccModificationInfos.builder()
                .equipmentId("hvdcLine")
                .equipmentName(new AttributeModification<>("newV1Lcc", OperationType.SET))
                .nominalV(new AttributeModification<>(40., OperationType.SET))
                .maxP(new AttributeModification<>(50., OperationType.SET))
                .r(new AttributeModification<>(5., OperationType.SET))
                .activePowerSetpoint(new AttributeModification<>(5., OperationType.SET))
                .convertersMode(new AttributeModification<>(HvdcLine.ConvertersMode.SIDE_1_INVERTER_SIDE_2_RECTIFIER, OperationType.SET))
                .converterStation1(buildLccConverterStationModificationInfos1())
                .converterStation2(buildLccConverterStationModificationInfos2())
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
                .build();
    }

    public static LccConverterStationModificationInfos buildLccConverterStationModificationInfos1() {
        LccShuntCompensatorModificationInfos filter1 = new LccShuntCompensatorModificationInfos("ShuntStation1Id1",
                "ShuntStation1Name1", 0.1, true, false);

        LccShuntCompensatorModificationInfos filter2 = new LccShuntCompensatorModificationInfos("ShuntStation1Id2",
                "ShuntStation1Name2", 0.1, false, false);

        return LccConverterStationModificationInfos.builder()
                .equipmentId("v1lcc")
                .equipmentName(new AttributeModification<>("lcc1Station1Name", OperationType.SET))
                .lossFactor(new AttributeModification<>(40.f, OperationType.SET))
                .powerFactor(new AttributeModification<>(1.f, OperationType.SET))
                .shuntCompensatorsOnSide(List.of(filter1, filter2))
                .build();
    }

    public static LccConverterStationModificationInfos buildLccConverterStationModificationInfos2() {
        return LccConverterStationModificationInfos.builder()
                .equipmentId("v2lcc")
                .equipmentName(new AttributeModification<>("lcc2Station2Name", OperationType.SET))
                .lossFactor(new AttributeModification<>(40.f, OperationType.SET))
                .powerFactor(new AttributeModification<>(1.f, OperationType.SET))
                .shuntCompensatorsOnSide(List.of())
                .build();
    }

    public static LineModificationInfos buildLineModification() {
        return LineModificationInfos.builder()
                .stashed(false)
                .equipmentId("line1")
                .equipmentName(new AttributeModification<>("LineModified", OperationType.SET))
                .connectionName1(new AttributeModification<>("cn1Line1", OperationType.SET))
                .connectionName2(new AttributeModification<>("cn2Line1", OperationType.SET))
                .connectionDirection1(new AttributeModification<>(ConnectablePosition.Direction.TOP, OperationType.SET))
                .connectionDirection2(new AttributeModification<>(ConnectablePosition.Direction.TOP, OperationType.SET))
                .connectionPosition1(new AttributeModification<>(1, OperationType.SET))
                .connectionPosition2(new AttributeModification<>(1, OperationType.SET))
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
                .p1MeasurementValue(new AttributeModification<>(LINE_MEASUREMENT_P_VALUE, OperationType.SET))
                .p1MeasurementValidity(new AttributeModification<>(LINE_MEASUREMENT_P_VALID, OperationType.SET))
                .p2MeasurementValue(new AttributeModification<>(LINE_MEASUREMENT_P_VALUE, OperationType.SET))
                .p2MeasurementValidity(new AttributeModification<>(LINE_MEASUREMENT_P_VALID, OperationType.SET))
                .q1MeasurementValue(new AttributeModification<>(LINE_MEASUREMENT_Q_VALUE, OperationType.SET))
                .q1MeasurementValidity(new AttributeModification<>(LINE_MEASUREMENT_Q_VALID, OperationType.SET))
                .q2MeasurementValue(new AttributeModification<>(LINE_MEASUREMENT_Q_VALUE, OperationType.SET))
                .q2MeasurementValidity(new AttributeModification<>(LINE_MEASUREMENT_Q_VALID, OperationType.SET))
                .enableOLGModification(false)
                .selectedOperationalLimitsGroupId1(new AttributeModification<>("invalid_opLG", OperationType.SET))
                .selectedOperationalLimitsGroupId2(new AttributeModification<>("invalid_opLG", OperationType.SET))
                .lineSegments(List.of(new LineSegmentInfos(UUID.randomUUID().toString(), 1.0, "1", "50", null),
                        new LineSegmentInfos(UUID.randomUUID().toString(), 1.0, "1", null, 0.95)))
                .applySegmentsLimits(true)
                .build();
    }

    public static LoadModificationInfos buildLoadModification() {
        return LoadModificationInfos.builder()
                .stashed(false)
                .equipmentId("v1load")
                .equipmentName(new AttributeModification<>("nameLoad1", OperationType.SET))
                .loadType(new AttributeModification<>(LoadType.FICTITIOUS, OperationType.SET))
                .voltageLevelId(new AttributeModification<>("v2", OperationType.SET))
                .busOrBusbarSectionId(new AttributeModification<>("1B", OperationType.SET))
                .p0(new AttributeModification<>(200.0, OperationType.SET))
                .q0(new AttributeModification<>(30.0, OperationType.SET))
                .pMeasurementValue(new AttributeModification<>(LOAD_MEASUREMENT_P_VALUE, OperationType.SET))
                .pMeasurementValidity(new AttributeModification<>(LOAD_MEASUREMENT_P_VALID, OperationType.SET))
                .qMeasurementValue(new AttributeModification<>(LOAD_MEASUREMENT_Q_VALUE, OperationType.SET))
                .qMeasurementValidity(new AttributeModification<>(LOAD_MEASUREMENT_Q_VALID, OperationType.SET))
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
                .build();
    }

    public static StaticVarCompensatorModificationInfos buildStaticVarCompensatorModification() {
        return StaticVarCompensatorModificationInfos.builder()
                .equipmentId(SVC_ID)
                .equipmentName(new AttributeModification<>("newName", OperationType.SET))
                .minSusceptance(new AttributeModification<>(1., OperationType.SET))
                .maxSusceptance(new AttributeModification<>(40., OperationType.SET))
                .regulationMode(new AttributeModification<>(RegulationMode.REACTIVE_POWER, OperationType.SET))
                .regulating(new AttributeModification<>(true, OperationType.SET))
                .voltageSetpoint(new AttributeModification<>(390., OperationType.SET))
                .reactivePowerSetpoint(new AttributeModification<>(50., OperationType.SET))
                .voltageRegulationType(new AttributeModification<>(VoltageRegulationType.DISTANT, OperationType.SET))
                .regulatingTerminalId(new AttributeModification<>("v3load", OperationType.SET))
                .regulatingTerminalType(new AttributeModification<>("LOAD", OperationType.SET))
                .regulatingTerminalVlId(new AttributeModification<>("v3", OperationType.SET))
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
                .build();
    }

    public static SubstationModificationInfos buildSubstationModification() {
        return SubstationModificationInfos.builder()
                .stashed(false)
                .equipmentId("s3")
                .equipmentName(new AttributeModification<>("newName", OperationType.SET))
                .country(new AttributeModification<>(Country.BQ, OperationType.SET))
                .properties(List.of(FreePropertyInfos.builder().name("p1").value("v1").build(),
                        FreePropertyInfos.builder().name("p2").value("v2").build(),
                        FreePropertyInfos.builder().name("region").value("south").build(),
                        FreePropertyInfos.builder().name("tso").value("").deletionMark(true).build()))
                .build();
    }

    public static ModificationInfos buildShuntCompensatorModification(VoltageLevel v2) {
        createShuntCompensator(v2, "v7shunt", "v7shunt", 25, 225., 10, true, 1, 1, 2, 1, "feeder_v7shunt", 40, ConnectablePosition.Direction.BOTTOM);

        return ShuntCompensatorModificationInfos.builder()
                .stashed(false)
                .equipmentId("v7shunt")
                .shuntCompensatorType(new AttributeModification<>(ShuntCompensatorType.CAPACITOR, OperationType.SET))
                .maxQAtNominalV(new AttributeModification<>(15.0, OperationType.SET))
                .maximumSectionCount(new AttributeModification<>(1, OperationType.SET))
                .sectionCount(new AttributeModification<>(1, OperationType.SET))
                .qMeasurementValue(new AttributeModification<>(SHUNT_MEASUREMENT_Q_VALUE, OperationType.SET))
                .qMeasurementValidity(new AttributeModification<>(SHUNT_MEASUREMENT_Q_VALID, OperationType.SET))
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
                .build();

    }

    public static VoltageInitModificationInfos buildVoltageInitModification() {
        return VoltageInitModificationInfos.builder()
                .stashed(false)
                .batteries(List.of(
                                VoltageInitBatteryModificationInfos.builder()
                                        .batteryId("v1Battery")
                                        .targetQ(225.)
                                        .build(),
                                VoltageInitBatteryModificationInfos.builder()
                                        .batteryId("v2Battery")
                                        .targetV(226.)
                                        .build(),
                                VoltageInitBatteryModificationInfos.builder()
                                        .batteryId("nonExistingBattery")
                                        .targetV(226.)
                                        .build()
                        )
                )
                .generators(List.of(
                        VoltageInitGeneratorModificationInfos.builder()
                                .generatorId("idGenerator")
                                .targetQ(10.)
                                .build(),
                        VoltageInitGeneratorModificationInfos.builder()
                                .generatorId("newGen")
                                .targetV(226.)
                                .build()))
                .transformers(List.of(
                        VoltageInitTransformerModificationInfos.builder()
                                .transformerId("trf1")
                                .ratioTapChangerPosition(2)
                                .ratioTapChangerTargetV(223.)
                                .build(),
                        VoltageInitTransformerModificationInfos.builder()
                                .transformerId("trf2")
                                .ratioTapChangerPosition(2)
                                .build(),
                        VoltageInitTransformerModificationInfos.builder()
                                .transformerId("2wtNotFound")
                                .ratioTapChangerPosition(2)
                                .build(),
                        VoltageInitTransformerModificationInfos.builder()
                                .transformerId("trf6")
                                .ratioTapChangerPosition(2)
                                .ratioTapChangerTargetV(220.)
                                .legSide(ThreeSides.TWO)
                                .build(),
                        VoltageInitTransformerModificationInfos.builder()
                                .transformerId("3wtNotFound")
                                .legSide(ThreeSides.THREE)
                                .build(),
                        VoltageInitTransformerModificationInfos.builder()
                                .transformerId("3wtNotFound")
                                .ratioTapChangerPosition(1)
                                .legSide(ThreeSides.ONE)
                                .build(),
                        VoltageInitTransformerModificationInfos.builder()
                                .transformerId("trf6")
                                .ratioTapChangerPosition(1)
                                .ratioTapChangerTargetV(220.)
                                .legSide(ThreeSides.ONE)
                                .build(),
                        VoltageInitTransformerModificationInfos.builder()
                                .transformerId("trf6")
                                .ratioTapChangerPosition(null)
                                .ratioTapChangerTargetV(220.)
                                .legSide(ThreeSides.TWO)
                                .build(),
                        VoltageInitTransformerModificationInfos.builder()
                                .transformerId("trf6")
                                .ratioTapChangerPosition(2)
                                .ratioTapChangerTargetV(null)
                                .legSide(ThreeSides.TWO)
                                .build()))
                .staticVarCompensators(List.of(
                        VoltageInitStaticVarCompensatorModificationInfos.builder()
                                .staticVarCompensatorId("v5Compensator")
                                .reactivePowerSetpoint(50.)
                                .build(),
                        VoltageInitStaticVarCompensatorModificationInfos.builder()
                                .staticVarCompensatorId("v6Compensator")
                                .voltageSetpoint(372.)
                                .build(),
                        VoltageInitStaticVarCompensatorModificationInfos.builder()
                                .staticVarCompensatorId("svcNotFound")
                                .voltageSetpoint(230.)
                                .build()))
                .vscConverterStations(List.of(
                        VoltageInitVscConverterStationModificationInfos.builder()
                                .vscConverterStationId("v2vsc")
                                .reactivePowerSetpoint(23.)
                                .build(),
                        VoltageInitVscConverterStationModificationInfos.builder()
                                .vscConverterStationId("v2vsc")
                                .voltageSetpoint(560.)
                                .build(),
                        VoltageInitVscConverterStationModificationInfos.builder()
                                .vscConverterStationId("vscNotFound")
                                .voltageSetpoint(218.)
                                .build()))
                .shuntCompensators(List.of(
                        VoltageInitShuntCompensatorModificationInfos.builder()
                                .shuntCompensatorId("v2shunt")
                                .sectionCount(1)
                                .connect(true)
                                .targetV(230.)
                                .build(),
                        VoltageInitShuntCompensatorModificationInfos.builder()
                                .shuntCompensatorId("v5shunt")
                                .sectionCount(0)
                                .connect(true)
                                .targetV(221.)
                                .build(),
                        VoltageInitShuntCompensatorModificationInfos.builder()
                                .shuntCompensatorId("v6shunt")
                                .sectionCount(1)
                                .connect(false)
                                .build(),
                        VoltageInitShuntCompensatorModificationInfos.builder()
                                .shuntCompensatorId("shuntNotFound")
                                .sectionCount(1)
                                .connect(false)
                                .build()))
                .buses(List.of(
                        VoltageInitBusModificationInfos.builder()
                                .voltageLevelId("v2")
                                .busId("busNotFound")
                                .v(400.)
                                .angle(0.)
                                .build(),
                        VoltageInitBusModificationInfos.builder()
                                .voltageLevelId("v1")
                                .busId("v1_0")
                                .v(230.)
                                .angle(0.5)
                                .build(),
                        VoltageInitBusModificationInfos.builder()
                                .voltageLevelId("vlNotFound")
                                .busId("v1_0")
                                .v(230.)
                                .angle(0.5)
                                .build()))
                .rootNetworkName("rootNetwork1")
                .nodeName("node1")
                .computationDate(Instant.now())
                .build();
    }

    public static VoltageLevelModificationInfos buildVoltageLevelModification() {
        return VoltageLevelModificationInfos.builder()
                .stashed(false)
                .equipmentId("v1")
                .equipmentName(new AttributeModification<>("test 1", OperationType.SET))
                .nominalV(new AttributeModification<>(420D, OperationType.SET))
                .lowVoltageLimit(new AttributeModification<>(30D, OperationType.SET))
                .highVoltageLimit(new AttributeModification<>(50D, OperationType.SET))
                .ipMax(new AttributeModification<>(0.8, OperationType.SET))
                .ipMin(new AttributeModification<>(0.7, OperationType.SET))
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
                .busbarSectionVMeasurements(List.of(
                        BusbarSectionVMeasurementInfos.builder()
                                .busbarSectionId("1.1")
                                .vMeasurementValue(new AttributeModification<>(MEASUREMENT_V_VALUE, OperationType.SET))
                                .vMeasurementValidity(new AttributeModification<>(MEASUREMENT_V_VALID, OperationType.SET))
                                .build()))
                .build();
    }

    public static ModificationInfos buildVoltageLevelTopologyModification() {
        List<EquipmentAttributeModificationInfos> equipmentAttributeModificationInfos = new ArrayList<>(
                Arrays.asList(
                        EquipmentAttributeModificationInfos.builder()
                                .equipmentId("v1d1")
                                .equipmentAttributeName("open")
                                .equipmentAttributeValue(false)
                                .equipmentType(IdentifiableType.SWITCH)
                                .build(),
                        EquipmentAttributeModificationInfos.builder()
                                .equipmentId("v1b1")
                                .equipmentAttributeName("open")
                                .equipmentAttributeValue(false)
                                .equipmentType(IdentifiableType.SWITCH)
                                .build(),
                        EquipmentAttributeModificationInfos.builder()
                                .equipmentId("v1blcc")
                                .equipmentAttributeName("open")
                                .equipmentAttributeValue(false)
                                .equipmentType(IdentifiableType.SWITCH)
                                .build(),
                        EquipmentAttributeModificationInfos.builder()
                                .equipmentId("v1dlcc")
                                .equipmentAttributeName("open")
                                .equipmentAttributeValue(false)
                                .equipmentType(IdentifiableType.SWITCH)
                                .build()
                )
        );
        return VoltageLevelTopologyModificationInfos.builder()
                .stashed(false)
                .equipmentId("v1")
                .equipmentAttributeModificationList(equipmentAttributeModificationInfos)
                .build();
    }

    public static VscModificationInfos buildVscModification() {
        return VscModificationInfos.builder()
                .stashed(false)
                .equipmentId("hvdcLine")
                .equipmentName(new AttributeModification<>("hvdcLine", OperationType.SET))
                .nominalV(new AttributeModification<>(39., OperationType.SET))
                .r(new AttributeModification<>(4., OperationType.SET))
                .maxP(new AttributeModification<>(56., OperationType.SET))
                .p0(new AttributeModification<>(5F, OperationType.SET))
                .operatorActivePowerLimitFromSide2ToSide1(new AttributeModification<>(5.6F, OperationType.SET))
                .convertersMode(new AttributeModification<>(HvdcLine.ConvertersMode.SIDE_1_INVERTER_SIDE_2_RECTIFIER, OperationType.SET))
                .activePowerSetpoint(new AttributeModification<>(5., OperationType.SET))
                .operatorActivePowerLimitFromSide1ToSide2(new AttributeModification<>(6.0F, OperationType.SET))
                .operatorActivePowerLimitFromSide2ToSide1(new AttributeModification<>(8F, OperationType.SET))
                .droop(new AttributeModification<>(1F, OperationType.SET))
                .angleDroopActivePowerControl(new AttributeModification<>(true, OperationType.SET))
                .converterStation1(buildConverterStationModificationWithReactiveCapabilityCurve())
                .converterStation2(buildConverterStationModificationWithMinMaxReactiveLimits())
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
                .build();
    }

    public static ConverterStationModificationInfos buildConverterStationModificationWithReactiveCapabilityCurve() {
        return ConverterStationModificationInfos.builder()
                .equipmentId("v1vsc")
                .stashed(false)
                .equipmentName(new AttributeModification<>("v1vsc-name", OperationType.SET))
                .lossFactor(new AttributeModification<>(0.1F, OperationType.SET))
                .reactivePowerSetpoint(new AttributeModification<>(0.2, OperationType.SET))
                .voltageRegulationOn(new AttributeModification<>(true, OperationType.SET))
                .voltageSetpoint(new AttributeModification<>(0.3, OperationType.SET))
                .reactiveCapabilityCurve(new AttributeModification<>(true, OperationType.SET))
                .reactiveCapabilityCurvePoints(List.of(
                        new ReactiveCapabilityCurvePointsInfos(0.4, 11., 0.7),
                        new ReactiveCapabilityCurvePointsInfos(0.6, 12., 0.8)))
                .pMeasurementValue(new AttributeModification<>(CS_1_MEASUREMENT_P_VALUE, OperationType.SET))
                .pMeasurementValidity(new AttributeModification<>(CS_1_MEASUREMENT_P_VALID, OperationType.SET))
                .qMeasurementValue(new AttributeModification<>(CS_1_MEASUREMENT_Q_VALUE, OperationType.SET))
                .qMeasurementValidity(new AttributeModification<>(CS_1_MEASUREMENT_Q_VALID, OperationType.SET))
                .build();
    }

    public static ConverterStationModificationInfos buildConverterStationModificationWithMinMaxReactiveLimits() {
        return ConverterStationModificationInfos.builder()
                .equipmentId("v2vsc")
                .stashed(false)
                .equipmentName(new AttributeModification<>("v2vsc-name", OperationType.SET))
                .lossFactor(new AttributeModification<>(0.1F, OperationType.SET))
                .reactivePowerSetpoint(new AttributeModification<>(0.2, OperationType.SET))
                .voltageRegulationOn(new AttributeModification<>(true, OperationType.SET))
                .voltageSetpoint(new AttributeModification<>(0.3, OperationType.SET))
                .minQ(new AttributeModification<>(0.4, OperationType.SET))
                .maxQ(new AttributeModification<>(0.5, OperationType.SET))
                .reactiveCapabilityCurve(new AttributeModification<>(false, OperationType.SET))
                .pMeasurementValue(new AttributeModification<>(CS_2_MEASUREMENT_P_VALUE, OperationType.SET))
                .pMeasurementValidity(new AttributeModification<>(CS_2_MEASUREMENT_P_VALID, OperationType.SET))
                .qMeasurementValue(new AttributeModification<>(CS_2_MEASUREMENT_Q_VALUE, OperationType.SET))
                .qMeasurementValidity(new AttributeModification<>(CS_2_MEASUREMENT_Q_VALID, OperationType.SET))
                .build();
    }

    public static TwoWindingsTransformerModificationInfos buildTwoWindingsTransformerModification() {
        return TwoWindingsTransformerModificationInfos.builder()
                .equipmentId("trf1")
                .stashed(false)
                .equipmentName(new AttributeModification<>("2wt modified name", OperationType.SET))
                .r(new AttributeModification<>(1., OperationType.SET))
                .x(new AttributeModification<>(2., OperationType.SET))
                .g(new AttributeModification<>(3., OperationType.SET))
                .b(new AttributeModification<>(4., OperationType.SET))
                .ratedU1(new AttributeModification<>(5., OperationType.SET))
                .ratedU2(new AttributeModification<>(6., OperationType.SET))
                .ratedS(new AttributeModification<>(7., OperationType.SET))
                .voltageLevelId1(new AttributeModification<>("v1", OperationType.SET))
                .voltageLevelId2(new AttributeModification<>("v2", OperationType.SET))
                .busOrBusbarSectionId1(new AttributeModification<>("1.1", OperationType.SET))
                .busOrBusbarSectionId2(new AttributeModification<>("1B", OperationType.SET))
                .connectionName1(new AttributeModification<>("trf1", OperationType.SET))
                .connectionName2(new AttributeModification<>("trf1", OperationType.SET))
                .connectionDirection1(new AttributeModification<>(ConnectablePosition.Direction.TOP, OperationType.SET))
                .connectionDirection2(new AttributeModification<>(ConnectablePosition.Direction.TOP, OperationType.SET))
                .connectionPosition1(new AttributeModification<>(1, OperationType.SET))
                .connectionPosition2(new AttributeModification<>(2, OperationType.SET))
                .p1MeasurementValue(new AttributeModification<>(TWT_MEASUREMENT_P_VALUE, OperationType.SET))
                .p1MeasurementValidity(new AttributeModification<>(TWT_MEASUREMENT_P_VALID, OperationType.SET))
                .q1MeasurementValue(new AttributeModification<>(TWT_MEASUREMENT_Q_VALUE, OperationType.SET))
                .q1MeasurementValidity(new AttributeModification<>(TWT_MEASUREMENT_Q_VALID, OperationType.SET))
                .ratioTapChangerToBeEstimated(new AttributeModification<>(true, OperationType.SET))
                .phaseTapChangerToBeEstimated(new AttributeModification<>(false, OperationType.SET))
                .ratioTapChangerPositionMeasurement(new AttributeModification<>(RATIO_TAP_POSITION_MEASUREMENT, OperationType.SET))
                .phaseTapChangerPositionMeasurement(new AttributeModification<>(PHASE_TAP_POSITION_MEASUREMENT, OperationType.SET))
                .ratioTapChanger(RatioTapChangerModificationInfos.builder()
                        .enabled(new AttributeModification<>(true, OperationType.SET))
                        .loadTapChangingCapabilities(new AttributeModification<>(true, OperationType.SET))
                        .regulating(new AttributeModification<>(false, OperationType.SET))
                        .targetV(new AttributeModification<>(100., OperationType.SET))
                        .targetDeadband(new AttributeModification<>(100., OperationType.SET))
                        .lowTapPosition(new AttributeModification<>(1, OperationType.SET))
                        .tapPosition(new AttributeModification<>(1, OperationType.SET))
                        .terminalRefConnectableId(new AttributeModification<>("trf1", OperationType.SET))
                        .terminalRefConnectableType(new AttributeModification<>("TWO_WINDINGS_TRANSFORMER", OperationType.SET))
                        .terminalRefConnectableVlId(new AttributeModification<>("v1", OperationType.SET))
                        .steps(List.of(TapChangerStepCreationInfos.builder()
                                        .index(0)
                                        .r(0)
                                        .g(0)
                                        .b(0)
                                        .x(0)
                                        .rho(1)
                                        .build(),
                                TapChangerStepCreationInfos.builder()
                                        .index(1)
                                        .r(0)
                                        .g(0)
                                        .b(0)
                                        .x(0)
                                        .rho(1)
                                        .build()
                        ))
                        .build())
                .phaseTapChanger(PhaseTapChangerModificationInfos.builder()
                        .enabled(new AttributeModification<>(true, OperationType.SET))
                        .regulationMode(new AttributeModification<>(PhaseTapChanger.RegulationMode.CURRENT_LIMITER, OperationType.SET))
                        .regulationValue(new AttributeModification<>(100., OperationType.SET))
                        .targetDeadband(new AttributeModification<>(100., OperationType.SET))
                        .lowTapPosition(new AttributeModification<>(1, OperationType.SET))
                        .tapPosition(new AttributeModification<>(1, OperationType.SET))
                        .terminalRefConnectableId(new AttributeModification<>("trf1", OperationType.SET))
                        .terminalRefConnectableType(new AttributeModification<>("TWO_WINDINGS_TRANSFORMER", OperationType.SET))
                        .terminalRefConnectableVlId(new AttributeModification<>("v1", OperationType.SET))
                        .steps(List.of(TapChangerStepCreationInfos.builder()
                                        .index(0)
                                        .r(0)
                                        .g(0)
                                        .b(0)
                                        .x(0)
                                        .rho(1)
                                        .alpha(1.)
                                        .build(),
                                TapChangerStepCreationInfos.builder()
                                        .index(1)
                                        .r(0)
                                        .g(0)
                                        .b(0)
                                        .x(0)
                                        .rho(1)
                                        .alpha(1.1)
                                        .build()
                        ))
                        .build())
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
                .enableOLGModification(true)
                .operationalLimitsGroups(List.of(
                        OperationalLimitsGroupModificationInfos.builder()
                                .id("ETE")
                                .applicability(OperationalLimitsGroupInfos.Applicability.SIDE1)
                                .modificationType(OperationalLimitsGroupModificationType.ADD)
                                .currentLimits(CurrentLimitsModificationInfos.builder()
                                        .permanentLimit(800.0)
                                        .temporaryLimits(List.of())
                                        .build()
                                )
                                .limitsProperties(List.of())
                                .build(),
                        OperationalLimitsGroupModificationInfos.builder()
                                .id("ETE")
                                .applicability(OperationalLimitsGroupInfos.Applicability.SIDE2)
                                .modificationType(OperationalLimitsGroupModificationType.ADD)
                                .currentLimits(CurrentLimitsModificationInfos.builder()
                                        .permanentLimit(800.0)
                                        .temporaryLimits(List.of())
                                        .build()
                                )
                                .limitsProperties(List.of())
                                .build()
                ))
                .selectedOperationalLimitsGroupId1(new AttributeModification<>("DEFAULT", OperationType.SET))
                .selectedOperationalLimitsGroupId2(new AttributeModification<>("ETE", OperationType.SET))
                .build();
    }
}
