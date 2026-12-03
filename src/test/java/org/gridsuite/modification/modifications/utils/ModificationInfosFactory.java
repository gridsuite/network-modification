/*
 * Copyright (c) 2026, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 * SPDX-License-Identifier: MPL-2.0
 */
package org.gridsuite.modification.modifications.utils;

import com.powsybl.iidm.network.*;
import com.powsybl.iidm.network.extensions.ConnectablePosition;
import org.gridsuite.modification.ModificationType;
import org.gridsuite.modification.ReactiveVariationMode;
import org.gridsuite.modification.VariationMode;
import org.gridsuite.modification.VariationType;
import org.gridsuite.modification.dto.*;
import org.gridsuite.modification.dto.OperationalLimitsGroupInfos.Applicability;
import org.gridsuite.modification.dto.tabular.LimitSetsTabularModificationInfos;
import org.gridsuite.modification.dto.tabular.TabularCreationInfos;
import org.gridsuite.modification.dto.tabular.TabularModificationInfos;
import org.gridsuite.modification.utils.ModificationCreation;

import java.time.Instant;
import java.time.temporal.ChronoUnit;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.UUID;

import static org.gridsuite.modification.dto.AttributeModification.toAttributeModification;
import static org.gridsuite.modification.utils.NetworkUtil.createShuntCompensator;

/**
 * Static factories building the modification infos used by the network modification tests,
 * shared with other projects (e.g. network-modification-server) to avoid duplicating the builders.
 */
public final class ModificationInfosFactory {

    public static final String PROPERTY_NAME = "property-name";
    public static final String PROPERTY_VALUE = "property-value";
    public static final Double MEASUREMENT_P_VALUE = 11.0;
    public static final Double MEASUREMENT_Q_VALUE = -2.0;
    public static final Boolean MEASUREMENT_P_VALID = false;
    public static final Boolean MEASUREMENT_Q_VALID = true;
    public static final UUID FILTER_ID_1 = UUID.randomUUID();
    public static final UUID FILTER_ID_2 = UUID.randomUUID();
    public static final UUID FILTER_ID_3 = UUID.randomUUID();
    public static final UUID FILTER_ID_4 = UUID.randomUUID();
    public static final UUID FILTER_ID_5 = UUID.randomUUID();
    public static final Double LINE_MEASUREMENT_P_VALUE = 10.0;
    public static final Double LINE_MEASUREMENT_Q_VALUE = -10.0;
    public static final Boolean LINE_MEASUREMENT_P_VALID = true;
    public static final Boolean LINE_MEASUREMENT_Q_VALID = false;
    public static final Double LOAD_MEASUREMENT_P_VALUE = 10.0;
    public static final Double LOAD_MEASUREMENT_Q_VALUE = -10.0;
    public static final Boolean LOAD_MEASUREMENT_P_VALID = true;
    public static final Boolean LOAD_MEASUREMENT_Q_VALID = false;
    public static final String OPERATING_STATUS_LINE_ID = "line2";
    public static final String OPERATING_STATUS_HVDC_LINE_ID = "hvdcLine";
    public static final String OPERATING_STATUS_BRANCH_ID = "trf1";
    public static final String OPERATING_STATUS_BUSBAR_ID = "1.A";
    public static final Double MEASUREMENT_V_VALUE = 400.0;
    public static final Boolean MEASUREMENT_V_VALID = true;
    public static final int RATIO_TAP_POSITION_MEASUREMENT = 3;
    public static final int PHASE_TAP_POSITION_MEASUREMENT = -2;
    public static final Double CS_1_MEASUREMENT_P_VALUE = 400.0;
    public static final Boolean CS_1_MEASUREMENT_P_VALID = true;
    public static final Double CS_1_MEASUREMENT_Q_VALUE = 100.0;
    public static final Boolean CS_1_MEASUREMENT_Q_VALID = false;
    public static final Double CS_2_MEASUREMENT_P_VALUE = 225.0;
    public static final Boolean CS_2_MEASUREMENT_P_VALID = false;
    public static final Double CS_2_MEASUREMENT_Q_VALUE = 50.0;
    public static final Boolean CS_2_MEASUREMENT_Q_VALID = true;
    public static final Double TWT_MEASUREMENT_P_VALUE = 150.0;
    public static final Double TWT_MEASUREMENT_Q_VALUE = -20.0;
    public static final Boolean TWT_MEASUREMENT_P_VALID = false;
    public static final Boolean TWT_MEASUREMENT_Q_VALID = true;
    public static final Double SHUNT_MEASUREMENT_Q_VALUE = 10.0;
    public static final Boolean SHUNT_MEASUREMENT_Q_VALID = true;
    public static final String SVC_ID = "v3Compensator";

    private ModificationInfosFactory() {
    }

    public static EquipmentDeletionInfos buildEquipmentDeletion() {
        return EquipmentDeletionInfos.builder()
                .stashed(false)
                .equipmentType(IdentifiableType.LOAD)
                .equipmentId("v1load")
                .build();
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

    public static BatteryCreationInfos buildBatteryCreationInBusBreaker() {
        return BatteryCreationInfos.builder()
                .stashed(false)
                .equipmentId("idBattery2")
                .equipmentName("nameBattery2")
                .voltageLevelId("v1")
                .busOrBusbarSectionId("bus1")
                .minP(100.0)
                .maxP(600.0)
                .targetP(400.)
                .targetQ(50.)
                .minQ(20.0)
                .maxQ(25.0)
                .droop(5f)
                .voltageRegulationOn(true)
                .targetV(225.)
                .regulatingTerminalId("idGenerator1")
                .regulatingTerminalType("GENERATOR")
                .regulatingTerminalVlId("v1")
                .stepUpTransformerX(60.0)
                .directTransX(61.0)
                .participate(true)
                .reactiveCapabilityCurve(true)
                .reactiveCapabilityCurvePoints(Arrays.asList(new ReactiveCapabilityCurvePointsInfos(2.0, 3.0, 3.1),
                        new ReactiveCapabilityCurvePointsInfos(5.6, 9.8, 10.8)))
                .connectionName("top")
                .connectionDirection(ConnectablePosition.Direction.TOP)
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
                .build();
    }

    public static BatteryCreationInfos buildBatteryCreationInNodeBreaker() {
        // create new battery in voltage level with node/breaker topology (in voltage level "v2" and busbar section "1B")
        return BatteryCreationInfos.builder()
                .stashed(false)
                .equipmentId("idBattery1")
                .equipmentName("idBattery1")
                .voltageLevelId("v2")
                .busOrBusbarSectionId("1B")
                .minP(100.0)
                .maxP(600.0)
                .targetP(400.)
                .targetQ(50.)
                .minQ(20.0)
                .maxQ(25.0)
                .droop(5f)
                .voltageRegulationOn(true)
                .targetV(225.)
                .regulatingTerminalId("v2load")
                .regulatingTerminalType("LOAD")
                .regulatingTerminalVlId("v1")
                .stepUpTransformerX(60.0)
                .directTransX(61.0)
                .participate(true)
                .reactiveCapabilityCurve(true)
                .reactiveCapabilityCurvePoints(Arrays.asList(new ReactiveCapabilityCurvePointsInfos(2.0, 3.0, 3.1),
                        new ReactiveCapabilityCurvePointsInfos(5.6, 9.8, 10.8)))
                .connectionName("top")
                .connectionDirection(ConnectablePosition.Direction.TOP)
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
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

    public static CreateCouplingDeviceInfos buildCreateCouplingDevice() {
        return CreateCouplingDeviceInfos.builder()
            .stashed(false)
            .voltageLevelId("v1")
            .couplingDeviceInfos(CouplingDeviceInfos.builder()
                .busbarSectionId1("bbs1")
                .busbarSectionId2("bbs5")
                .build())
            .build();
    }

    public static CreateVoltageLevelSectionInfos buildCreateVoltageLevelSection() {
        return CreateVoltageLevelSectionInfos.builder()
                .stashed(false)
                .voltageLevelId("v1")
                .busbarSectionId("bbs1")
                .busbarIndex(0)
                .isAfterBusbarSectionId(true)
                .leftSwitchKind("BREAKER")
                .rightSwitchKind("DISCONNECTOR")
                .isAllBusbars(false)
                .isSwitchOpen(true)
                .build();
    }

    public static CreateVoltageLevelTopologyInfos buildCreateVoltageLevelTopology() {
        return CreateVoltageLevelTopologyInfos.builder()
            .stashed(false)
            .voltageLevelId("v1")
            .sectionCount(3)
            .switchKinds(List.of(SwitchKind.BREAKER, SwitchKind.DISCONNECTOR))
            .build();
    }

    public static DeleteAttachingLineInfos buildDeleteAttachingLine() {
        return DeleteAttachingLineInfos.builder()
                .stashed(false)
                .lineToAttachTo1Id("l1")
                .lineToAttachTo2Id("l2")
                .attachedLineId("l3")
                .replacingLine1Id("replacingLineId")
                .replacingLine1Name("replacingLine")
                .build();
    }

    public static DeleteVoltageLevelOnLineInfos buildDeleteVoltageLevelOnLine() {
        return DeleteVoltageLevelOnLineInfos.builder()
               .stashed(false)
               .lineToAttachTo1Id("l1")
               .lineToAttachTo2Id("l2")
               .replacingLine1Id("replacementLineId")
               .replacingLine1Name("replacementLine")
               .build();
    }

    public static GeneratorCreationInfos buildGeneratorCreationInBusBreaker() {
        return GeneratorCreationInfos.builder()
                .stashed(false)
                .equipmentId("idGenerator2")
                .equipmentName("nameGenerator2")
                .voltageLevelId("v1")
                .busOrBusbarSectionId("bus1")
                .energySource(EnergySource.HYDRO)
                .minP(100.0)
                .maxP(600.0)
                .ratedS(10.)
                .targetP(400.)
                .targetQ(50.)
                .voltageRegulationOn(true)
                .targetV(225.)
                .stepUpTransformerX(60.0)
                .directTransX(61.0)
                .minQ(20.0)
                .maxQ(25.0)
                .plannedActivePowerSetPoint(222.)
                .marginalCost(0.50)
                .plannedOutageRate(.85)
                .forcedOutageRate(.96)
                .droop(5f)
                .participate(true)
                .regulatingTerminalId("idGenerator1")
                .regulatingTerminalType("GENERATOR")
                .regulatingTerminalVlId("v1")
                .qPercent(25.)
                .reactiveCapabilityCurve(true)
                .reactiveCapabilityCurvePoints(Arrays.asList(new ReactiveCapabilityCurvePointsInfos(2.0, 3.0, 3.1),
                        new ReactiveCapabilityCurvePointsInfos(5.6, 9.8, 10.8)))
                .connectionName("top")
                .connectionDirection(ConnectablePosition.Direction.TOP)
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
                .build();
    }

    public static GeneratorCreationInfos buildGeneratorCreationInNodeBreaker() {
        // create new generator in voltage level with node/breaker topology (in voltage level "v2" and busbar section "1B")
        return GeneratorCreationInfos.builder()
                .stashed(false)
                .equipmentId("idGenerator1")
                .equipmentName("idGenerator1")
                .voltageLevelId("v2")
                .busOrBusbarSectionId("1B")
                .energySource(EnergySource.HYDRO)
                .minP(100.0)
                .maxP(600.0)
                .ratedS(10.)
                .targetP(400.)
                .targetQ(50.)
                .voltageRegulationOn(true)
                .targetV(225.)
                .stepUpTransformerX(60.0)
                .directTransX(61.0)
                .minQ(20.0)
                .maxQ(25.0)
                .plannedActivePowerSetPoint(111.)
                .marginalCost(0.40)
                .plannedOutageRate(.45)
                .forcedOutageRate(.66)
                .droop(5f)
                .participate(true)
                .regulatingTerminalId("v2load")
                .regulatingTerminalType("LOAD")
                .regulatingTerminalVlId("v1")
                .qPercent(25.)
                .reactiveCapabilityCurve(true)
                .reactiveCapabilityCurvePoints(Arrays.asList(new ReactiveCapabilityCurvePointsInfos(2.0, 3.0, 3.1),
                        new ReactiveCapabilityCurvePointsInfos(5.6, 9.8, 10.8)))
                .connectionName("top")
                .connectionDirection(ConnectablePosition.Direction.TOP)
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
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

    public static GeneratorScalingInfos buildGeneratorScaling() {
        FilterInfos filter1 = FilterInfos.builder()
                .id(FILTER_ID_1)
                .name("filter1")
                .build();

        FilterInfos filter2 = FilterInfos.builder()
                .id(FILTER_ID_2)
                .name("filter2")
                .build();

        FilterInfos filter3 = FilterInfos.builder()
                .id(FILTER_ID_3)
                .name("filter3")
                .build();

        FilterInfos filter4 = FilterInfos.builder()
                .id(FILTER_ID_4)
                .name("filter4")
                .build();

        FilterInfos filter5 = FilterInfos.builder()
                .id(FILTER_ID_5)
                .name("filter5")
                .build();

        ScalingVariationInfos variation1 = ScalingVariationInfos.builder()
                .variationMode(VariationMode.PROPORTIONAL_TO_PMAX)
                .variationValue(50D)
                .filters(List.of(filter1))
                .build();

        ScalingVariationInfos variation2 = ScalingVariationInfos.builder()
                .variationMode(VariationMode.REGULAR_DISTRIBUTION)
                .variationValue(50D)
                .filters(List.of(filter2))
                .build();

        ScalingVariationInfos variation3 = ScalingVariationInfos.builder()
                .variationMode(VariationMode.STACKING_UP)
                .variationValue(50D)
                .filters(List.of(filter3))
                .build();

        ScalingVariationInfos variation4 = ScalingVariationInfos.builder()
                .variationMode(VariationMode.VENTILATION)
                .variationValue(50D)
                .filters(List.of(filter4))
                .build();

        ScalingVariationInfos variation5 = ScalingVariationInfos.builder()
                .variationMode(VariationMode.PROPORTIONAL)
                .variationValue(50D)
                .filters(List.of(filter1, filter5))
                .build();

        return GeneratorScalingInfos.builder()
                .stashed(false)
                .date(Instant.now().truncatedTo(ChronoUnit.MICROS))
                .variationType(VariationType.DELTA_P)
                .variations(List.of(variation1, variation2, variation3, variation4, variation5))
                .build();
    }

    public static GroovyScriptInfos buildGroovyScript() {
        return GroovyScriptInfos.builder()
                .stashed(false)
                .script("network.getGenerator('idGenerator').targetP=12\n")
                .build();
    }

    public static LccCreationInfos buildLccCreationInBusBreaker() {
        return LccCreationInfos.builder()
                .stashed(false)
                .equipmentId("lcc1")
                .equipmentName("lcc1Name")
                .nominalV(39.)
                .r(4.)
                .maxP(56.)
                .convertersMode(HvdcLine.ConvertersMode.SIDE_1_INVERTER_SIDE_2_RECTIFIER)
                .activePowerSetpoint(5.)
                .converterStation1(buildConverterStation1WithShuntCompensatorsOnSide())
                .converterStation2(buildConverterStation2WithShuntCompensatorsOnSide())
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
                .build();
    }

    public static LccConverterStationCreationInfos buildConverterStation1WithShuntCompensatorsOnSide() {
        var filter1 = LccShuntCompensatorInfos.builder()
                .id("ShuntStation1Id1")
                .name("ShuntStation1Name1")
                .maxQAtNominalV(0.1)
                .connectedToHvdc(true)
                .build();

        var filter2 = LccShuntCompensatorInfos.builder()
                .id("ShuntStation1Id2")
                .name("ShuntStation1Name2")
                .maxQAtNominalV(0.1)
                .connectedToHvdc(false)
                .build();

        return LccConverterStationCreationInfos.builder()
                .equipmentId("lcc1Station1Id")
                .equipmentName("lcc1Station1Name")
                .lossFactor(40F)
                .powerFactor(1F)
                .voltageLevelId("v1")
                .busOrBusbarSectionId("bus1")
                .connectionName("top")
                .connectionDirection(ConnectablePosition.Direction.TOP)
                .shuntCompensatorsOnSide(List.of(filter1, filter2))
                .build();
    }

    public static LccConverterStationCreationInfos buildConverterStation2WithShuntCompensatorsOnSide() {
        return LccConverterStationCreationInfos.builder()
                .equipmentId("lcc2Station2Id")
                .equipmentName("lcc2Station2Name")
                .lossFactor(40F)
                .powerFactor(1F)
                .voltageLevelId("v2")
                .busOrBusbarSectionId("bus2")
                .connectionName("top")
                .connectionDirection(ConnectablePosition.Direction.TOP)
                .shuntCompensatorsOnSide(List.of())
                .build();
    }

    public static LccCreationInfos buildLccCreationInNodeBreaker() {
        return LccCreationInfos.builder()
                .stashed(false)
                .equipmentId("lcc1")
                .equipmentName("lcc1Name")
                .nominalV(39.)
                .r(4.)
                .maxP(56.)
                .convertersMode(HvdcLine.ConvertersMode.SIDE_1_INVERTER_SIDE_2_RECTIFIER)
                .activePowerSetpoint(5.)
                .converterStation1(buildConverterStation1WithShuntCompensatorsOnSideNodeBreaker())
                .converterStation2(buildConverterStation2WithShuntCompensatorsOnSideNodeBreaker())
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
                .build();
    }

    public static LccConverterStationCreationInfos buildConverterStation1WithShuntCompensatorsOnSideNodeBreaker() {
        var filter1 = LccShuntCompensatorInfos.builder()
                .id("ShuntStation1Id1")
                .name("ShuntStation1Name1")
                .maxQAtNominalV(0.1)
                .connectedToHvdc(true)
                .build();

        var filter2 = LccShuntCompensatorInfos.builder()
                .id("ShuntStation1Id2")
                .name("ShuntStation1Name2")
                .maxQAtNominalV(0.1)
                .connectedToHvdc(false)
                .build();

        return LccConverterStationCreationInfos.builder()
                .equipmentId("lcc1Station1Id")
                .equipmentName("lcc1Station1Name")
                .lossFactor(40F)
                .powerFactor(1F)
                .voltageLevelId("v1")
                .busOrBusbarSectionId("1.1")
                .connectionName("top")
                .connectionDirection(ConnectablePosition.Direction.TOP)
                .shuntCompensatorsOnSide(List.of(filter1, filter2))
                .build();
    }

    public static LccConverterStationCreationInfos buildConverterStation2WithShuntCompensatorsOnSideNodeBreaker() {
        return LccConverterStationCreationInfos.builder()
                .equipmentId("lcc2Station2Id")
                .equipmentName("lcc2Station2Name")
                .lossFactor(40F)
                .powerFactor(1F)
                .voltageLevelId("v2")
                .busOrBusbarSectionId("1A")
                .connectionName("top")
                .connectionDirection(ConnectablePosition.Direction.TOP)
                .shuntCompensatorsOnSide(List.of())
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

    public static LineCreationInfos buildAttachToNewVlAttachmentLine() {
        return LineCreationInfos.builder()
                .stashed(false)
                .equipmentId("attachmentLine")
                .r(50.6)
                .x(25.3)
                .build();
    }

    public static VoltageLevelCreationInfos buildAttachToNewVlAttachmentPoint() {
        return VoltageLevelCreationInfos.builder()
                .equipmentId("AttPointId")
                .stashed(false)
                .nominalV(0)
                .substationCreation(SubstationCreationInfos.builder().stashed(false)
                        .equipmentId("attachmentPointSubstation")
                        .equipmentName("attachmentPointSubstationName")
                        .country(Country.FR)
                        .properties(List.of(FreePropertyInfos.builder()
                                .added(true)
                                .name("substationProp")
                                .value("valueSubstation")
                                .build()))
                        .build())
                .lowVoltageLimit(50.0)
                .highVoltageLimit(100.0)
                .ipMin(5.0)
                .ipMax(20.0)
                .busbarCount(1)
                .sectionCount(1)
                .switchKinds(List.of())
                .couplingDevices(List.of())
                .properties(List.of(FreePropertyInfos.builder()
                        .added(true)
                        .name("voltageLevelProp")
                        .value("valueVoltageLevel")
                        .build()))
                .build();
    }

    public static VoltageLevelCreationInfos buildAttachToNewVlNewVoltageLevel() {
        return VoltageLevelCreationInfos.builder()
                .stashed(false)
                .equipmentId("newVoltageLevel")
                .equipmentName("NewVoltageLevel")
                .nominalV(379.3)
                .substationId("s1")
                .lowVoltageLimit(0.0)
                .highVoltageLimit(10.0)
                .ipMin(0.0)
                .ipMax(10.0)
                .busbarCount(2)
                .sectionCount(2)
                .switchKinds(List.of(SwitchKind.BREAKER))
                .couplingDevices(Collections.singletonList(CouplingDeviceInfos.builder().busbarSectionId1("1A").busbarSectionId2("1B").build()))
                .properties(List.of(FreePropertyInfos.builder()
                        .added(true)
                        .name("newVoltageLevelProp")
                        .value("newVoltageLevelValue")
                        .build()))
                .build();
    }

    public static LineAttachToVoltageLevelInfos buildLineAttachToNewVoltageLevel() {
        return LineAttachToVoltageLevelInfos.builder()
                .stashed(false)
                .lineToAttachToId("line3")
                .percent(20.0)
                .attachmentPointId("AttPointId")
                .attachmentPointName("attPointName")
                .attachmentPointDetailInformation(buildAttachToNewVlAttachmentPoint())
                .mayNewVoltageLevelInfos(buildAttachToNewVlNewVoltageLevel())
                .existingVoltageLevelId(null)
                .bbsOrBusId("1.A")
                .attachmentLine(buildAttachToNewVlAttachmentLine())
                .newLine1Id("nl1")
                .newLine1Name("NewLine1")
                .newLine2Id("nl2")
                .newLine2Name("NewLine2")
                .build();
    }

    public static LineCreationInfos buildAttachToVlAttachmentLine(String lineName) {
        List<FreePropertyInfos> propertiesList = new ArrayList<>();
        FreePropertyInfos propertyOne = new FreePropertyInfos();
        propertyOne.setName("property");
        propertyOne.setValue("value");
        propertiesList.add(propertyOne);
        List<OperationalLimitsGroupInfos> operationalLimitsList = new ArrayList<>();
        OperationalLimitsGroupInfos limitsGroup = new OperationalLimitsGroupInfos();
        limitsGroup.setId("groupId");
        limitsGroup.setApplicability(OperationalLimitsGroupInfos.Applicability.SIDE1);
        CurrentLimitsInfos currentLimitsInfos = new CurrentLimitsInfos();
        currentLimitsInfos.setPermanentLimit(1.0);
        currentLimitsInfos.setTemporaryLimits(List.of());
        limitsGroup.setCurrentLimits(currentLimitsInfos);
        limitsGroup.setLimitsProperties(List.of());
        operationalLimitsList.add(limitsGroup);
        return LineCreationInfos.builder()
                .stashed(false)
                .equipmentId(lineName)
                .r(50.6)
                .x(25.3)
                .properties(propertiesList)
                .operationalLimitsGroups(operationalLimitsList)
                .build();
    }

    public static VoltageLevelCreationInfos buildAttachToVlNewVoltageLevel() {
        return VoltageLevelCreationInfos.builder()
                .stashed(false)
                .equipmentId("newVoltageLevel")
                .equipmentName("NewVoltageLevel")
                .nominalV(379.3)
                .substationId("s1")
                .lowVoltageLimit(0.0)
                .highVoltageLimit(10.0)
                .ipMin(0.0)
                .ipMax(10.0)
                .busbarCount(2)
                .sectionCount(2)
                .switchKinds(List.of(SwitchKind.BREAKER))
                .couplingDevices(Collections.singletonList(CouplingDeviceInfos.builder().busbarSectionId1("bbs.nw").busbarSectionId2("bbs.ne").build()))
                .build();
    }

    public static LineAttachToVoltageLevelInfos buildLineAttachToVoltageLevel() {
        return LineAttachToVoltageLevelInfos.builder()
                .stashed(false)
                .lineToAttachToId("line3")
                .percent(10.0)
                .attachmentPointId("AttPointId")
                .attachmentPointName("attPointName")
                .mayNewVoltageLevelInfos(buildAttachToVlNewVoltageLevel())
                .existingVoltageLevelId(null)
                .bbsOrBusId("1.A")
                .attachmentLine(buildAttachToVlAttachmentLine("attachmentLine"))
                .newLine1Id("nl1")
                .newLine1Name("NewLine1")
                .newLine2Id("nl2")
                .newLine2Name("NewLine2")
                .build();
    }

    public static LineCreationInfos buildLineCreationInBusBreaker() {
        return buildLineCreationInBusBreaker("limitSet1", "limitSet2");
    }

    public static LineCreationInfos buildLineCreationInBusBreaker(String selectedLimitGroups1, String selectedLimitGroups2) {
        return LineCreationInfos.builder()
            .stashed(false)
            .equipmentId("idLine1")
            .equipmentName("nameLine1")
            .r(100.0)
            .x(100.0)
            .g1(10.0)
            .b1(10.0)
            .g2(20.0)
            .b2(20.0)
            .voltageLevelId1("v1")
            .busOrBusbarSectionId1("bus1")
            .operationalLimitsGroups(
                List.of(
                    OperationalLimitsGroupInfos.builder()
                        .id("limitSet1")
                        .currentLimits(
                            CurrentLimitsInfos.builder().permanentLimit(5.).temporaryLimits(Collections.emptyList()).build()
                        ).applicability(OperationalLimitsGroupInfos.Applicability.SIDE1).limitsProperties(List.of()).build(),
                    OperationalLimitsGroupInfos.builder()
                        .id("limitSet2")
                        .currentLimits(
                            CurrentLimitsInfos.builder().permanentLimit(5.).temporaryLimits(Collections.emptyList()).build()
                        ).applicability(OperationalLimitsGroupInfos.Applicability.SIDE2).limitsProperties(List.of()).build()
                )
            )
            .selectedOperationalLimitsGroupId1(selectedLimitGroups1)
            .selectedOperationalLimitsGroupId2(selectedLimitGroups2)
            .voltageLevelId2("v2")
            .busOrBusbarSectionId2("bus2")
            .lineSegments(List.of(new LineSegmentInfos(UUID.randomUUID().toString(), 1.0, "1", "50", null),
                new LineSegmentInfos(UUID.randomUUID().toString(), 1.0, "1", null, 0.95)))
            .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
            .build();
    }

    public static LineCreationInfos buildLineCreationInMixedTypology() {
        return LineCreationInfos.builder()
            .stashed(false)
            .equipmentId("idLine1")
            .equipmentName("nameLine1")
            .r(100.0)
            .x(100.0)
            .g1(10.0)
            .b1(10.0)
            .g2(20.0)
            .b2(20.0)
            .voltageLevelId1("v1")
            .busOrBusbarSectionId1("1.1")
            .voltageLevelId2("v2")
            .busOrBusbarSectionId2("bus2")
            .connectionName1("cn1Line1")
            .connectionDirection1(ConnectablePosition.Direction.TOP)
            .connectionName2("cn2Line1")
            .connectionDirection2(ConnectablePosition.Direction.TOP)
            .connectionPosition1(0)
            .connectionPosition2(0)
            .lineSegments(List.of(new LineSegmentInfos(UUID.randomUUID().toString(), 1.0, "1", "50", null),
                new LineSegmentInfos(UUID.randomUUID().toString(), 1.0, "1", null, 0.95)))
            .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
            .build();
    }

    public static LineCreationInfos buildLineCreationInNodeBreaker() {
        return LineCreationInfos.builder()
                .stashed(false)
                .equipmentId("idLine")
                .equipmentName("nameLine")
                .r(100.0)
                .x(100.0)
                .g1(10.0)
                .b1(10.0)
                .g2(20.0)
                .b2(20.0)
                .voltageLevelId1("v1")
                .busOrBusbarSectionId1("1.1")
                .voltageLevelId2("v2")
                .busOrBusbarSectionId2("1A")
                .connectionName1("cn1Line")
                .connectionDirection1(ConnectablePosition.Direction.TOP)
                .connectionName2("cn2Line")
                .connectionDirection2(ConnectablePosition.Direction.BOTTOM)
                .connectionPosition1(0)
                .connectionPosition2(0)
                .lineSegments(List.of(new LineSegmentInfos(UUID.randomUUID().toString(), 1.0, "1", "50", null),
                    new LineSegmentInfos(UUID.randomUUID().toString(), 1.0, "1", null, 0.95)))
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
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

    public static LinesAttachToSplitLinesInfos buildLinesAttachToSplitLines() {
        return LinesAttachToSplitLinesInfos.builder()
                .stashed(false)
                .lineToAttachTo1Id("l1")
                .lineToAttachTo2Id("l2")
                .attachedLineId("l3")
                .voltageLevelId("v4")
                .bbsBusId("bbs4")
                .replacingLine1Id("nl1")
                .replacingLine1Name("NewLine1")
                .replacingLine2Id("nl2")
                .replacingLine2Name("NewLine2")
                .build();
    }

    public static LineSplitWithVoltageLevelInfos buildLineSplitWithNewVoltageLevel() {
        VoltageLevelCreationInfos vl1 = buildLineSplitNewVoltageLevelCreationInfos();

        return LineSplitWithVoltageLevelInfos.builder()
            .stashed(false)
            .lineToSplitId("line2")
            .percent(10.0)
            .mayNewVoltageLevelInfos(vl1)
            .existingVoltageLevelId(null)
            .bbsOrBusId("newVoltageLevel_1_1")
            .newLine1Id("nl1v")
            .newLine1Name("NewLine1")
            .newLine2Id("nl2v")
            .newLine2Name("NewLine2")
            .build();
    }

    public static LoadCreationInfos buildLoadCreationInBusBreaker() {
        return LoadCreationInfos.builder()
            .stashed(false)
            .equipmentId("idLoad1")
            .equipmentName("nameLoad1")
            .voltageLevelId("v1")
            .busOrBusbarSectionId("bus1")
            .loadType(LoadType.FICTITIOUS)
            .p0(200.0)
            .q0(30.0)
            .connectionName("top")
            .connectionDirection(ConnectablePosition.Direction.TOP)
            .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
            .build();
    }

    public static LoadCreationInfos buildLoadCreationInNodeBreaker() {
        return LoadCreationInfos.builder()
            .stashed(false)
            .equipmentId("idLoad1")
            .equipmentName("nameLoad1")
            .voltageLevelId("v2")
            .busOrBusbarSectionId("1B")
            .loadType(LoadType.AUXILIARY)
            .p0(100.0)
            .q0(60.0)
            .connectionDirection(ConnectablePosition.Direction.TOP)
            .connectionName("top")
            .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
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

    public static LoadScalingInfos buildLoadScaling() {
        FilterInfos filter1 = FilterInfos.builder()
            .id(FILTER_ID_1)
            .name("filter1")
            .build();

        FilterInfos filter2 = FilterInfos.builder()
            .id(FILTER_ID_2)
            .name("filter2")
            .build();

        FilterInfos filter3 = FilterInfos.builder()
            .id(FILTER_ID_3)
            .name("filter3")
            .build();

        FilterInfos filter4 = FilterInfos.builder()
            .id(FILTER_ID_4)
            .name("filter4")
            .build();

        FilterInfos filter5 = FilterInfos.builder()
            .id(FILTER_ID_5)
            .name("filter5")
            .build();

        ScalingVariationInfos variation1 = ScalingVariationInfos.builder()
            .variationMode(VariationMode.REGULAR_DISTRIBUTION)
            .reactiveVariationMode(ReactiveVariationMode.CONSTANT_Q)
            .variationValue(50D)
            .filters(List.of(filter2))
            .build();

        ScalingVariationInfos variation2 = ScalingVariationInfos.builder()
            .variationMode(VariationMode.VENTILATION)
            .reactiveVariationMode(ReactiveVariationMode.CONSTANT_Q)
            .variationValue(50D)
            .filters(List.of(filter4))
            .build();

        ScalingVariationInfos variation3 = ScalingVariationInfos.builder()
            .variationMode(VariationMode.PROPORTIONAL)
            .reactiveVariationMode(ReactiveVariationMode.CONSTANT_Q)
            .variationValue(50D)
            .filters(List.of(filter1, filter5))
            .build();

        ScalingVariationInfos variation4 = ScalingVariationInfos.builder()
            .variationMode(VariationMode.PROPORTIONAL)
            .reactiveVariationMode(ReactiveVariationMode.CONSTANT_Q)
            .variationValue(100D)
            .filters(List.of(filter3))
            .build();

        ScalingVariationInfos variation5 = ScalingVariationInfos.builder()
            .variationMode(VariationMode.REGULAR_DISTRIBUTION)
            .reactiveVariationMode(ReactiveVariationMode.TAN_PHI_FIXED)
            .variationValue(50D)
            .filters(List.of(filter3))
            .build();

        return LoadScalingInfos.builder()
            .stashed(false)
            .date(Instant.now().truncatedTo(ChronoUnit.MICROS))
            .variationType(VariationType.DELTA_P)
            .variations(List.of(variation1, variation2, variation3, variation4, variation5))
            .build();
    }

    public static LineSplitWithVoltageLevelInfos buildLineSplitWithVoltageLevel() {
        return LineSplitWithVoltageLevelInfos.builder()
            .stashed(false)
            .lineToSplitId("line2")
            .percent(10.0)
            .mayNewVoltageLevelInfos(null)
            .existingVoltageLevelId("v4")
            .bbsOrBusId("1.A")
            .newLine1Id("nl1v")
            .newLine1Name("NewLine1")
            .newLine2Id("nl2v")
            .newLine2Name("NewLine2")
            .build();
    }

    public static VoltageLevelCreationInfos buildLineSplitNewVoltageLevelCreationInfos() {
        return VoltageLevelCreationInfos.builder()
                .stashed(false)
                .equipmentId("newVoltageLevel")
                .equipmentName("NewVoltageLevel")
                .nominalV(379.3)
                .substationId("s1")
                .lowVoltageLimit(0.0)
                .highVoltageLimit(10.0)
                .ipMin(0.0)
                .ipMax(10.0)
                .busbarCount(2)
                .sectionCount(2)
                .switchKinds(Arrays.asList(SwitchKind.BREAKER))
                .couplingDevices(Arrays.asList(CouplingDeviceInfos.builder().busbarSectionId1("1A").busbarSectionId2("1B").build()))
                .properties(List.of(FreePropertyInfos.builder()
                        .added(true)
                        .name("voltageLevelProp")
                        .value("valueVoltageLevel")
                        .build()))
                .build();
    }

    public static OperatingStatusModificationInfos buildOperatingStatusModificationEnergiseSideOneLine() {
        return OperatingStatusModificationInfos.builder()
                .stashed(false)
                .equipmentId(OPERATING_STATUS_LINE_ID)
                .energizedVoltageLevelId("vl1")
                .action(OperatingStatusModificationInfos.ActionType.ENERGISE_END_ONE).build();
    }

    public static OperatingStatusModificationInfos buildOperatingStatusModificationEnergiseSideTwoLine() {
        return OperatingStatusModificationInfos.builder()
                .stashed(false)
                .equipmentId(OPERATING_STATUS_LINE_ID)
                .energizedVoltageLevelId("vl2")
                .action(OperatingStatusModificationInfos.ActionType.ENERGISE_END_TWO).build();
    }

    public static OperatingStatusModificationInfos buildOperatingStatusModificationLockoutHvdcLine() {
        return OperatingStatusModificationInfos.builder()
                .stashed(false)
                .equipmentId(OPERATING_STATUS_HVDC_LINE_ID)
                .energizedVoltageLevelId("energizedVoltageLevelId")
                .action(OperatingStatusModificationInfos.ActionType.LOCKOUT).build();
    }

    public static OperatingStatusModificationInfos buildOperatingStatusModificationLockoutLine() {
        return OperatingStatusModificationInfos.builder()
                .stashed(false)
                .equipmentId(OPERATING_STATUS_LINE_ID)
                .energizedVoltageLevelId("energizedVoltageLevelId")
                .action(OperatingStatusModificationInfos.ActionType.LOCKOUT).build();
    }

    public static OperatingStatusModificationInfos buildOperatingStatusModificationSwitchOnLine() {
        return OperatingStatusModificationInfos.builder()
                .stashed(false)
                .equipmentId(OPERATING_STATUS_LINE_ID)
                .energizedVoltageLevelId("energizedVoltageLevelId")
                .action(OperatingStatusModificationInfos.ActionType.SWITCH_ON).build();
    }

    public static OperatingStatusModificationInfos buildOperatingStatusModificationTrip2WTransformer() {
        return OperatingStatusModificationInfos.builder()
                .stashed(false)
                .equipmentId(OPERATING_STATUS_BRANCH_ID)
                .energizedVoltageLevelId("energizedVoltageLevelId")
                .action(OperatingStatusModificationInfos.ActionType.TRIP).build();
    }

    public static OperatingStatusModificationInfos buildOperatingStatusModificationTripBusBar() {
        return OperatingStatusModificationInfos.builder()
                .stashed(false)
                .equipmentId(OPERATING_STATUS_BUSBAR_ID)
                .action(OperatingStatusModificationInfos.ActionType.TRIP).build();
    }

    public static OperatingStatusModificationInfos buildOperatingStatusModificationTripHvdcLine() {
        return OperatingStatusModificationInfos.builder()
                .stashed(false)
                .equipmentId(OPERATING_STATUS_HVDC_LINE_ID)
                .energizedVoltageLevelId("energizedVoltageLevelId")
                .action(OperatingStatusModificationInfos.ActionType.TRIP).build();
    }

    public static OperatingStatusModificationInfos buildOperatingStatusModificationTripLine() {
        return OperatingStatusModificationInfos.builder()
                .stashed(false)
                .equipmentId(OPERATING_STATUS_LINE_ID)
                .energizedVoltageLevelId("energizedVoltageLevelId")
                .action(OperatingStatusModificationInfos.ActionType.TRIP).build();
    }

    public static MoveVoltageLevelFeederBaysInfos buildMoveVoltageLevelFeederBays() {
        List<MoveFeederBayInfos> moveFeederBayInfos = new ArrayList<>();
        moveFeederBayInfos.add(MoveFeederBayInfos.builder().equipmentId("v3load")
            .busbarSectionId("3B")
            .connectionSide(null)
            .connectionName("v3loadrename")
            .connectionPosition(4)
            .connectionDirection(ConnectablePosition.Direction.TOP)
            .build());
        moveFeederBayInfos.add(MoveFeederBayInfos.builder()
            .equipmentId("line2")
            .busbarSectionId("3B")
            .connectionSide(ThreeSides.TWO.toString())
            .connectionName("line2NameV3")
            .connectionPosition(10)
            .connectionDirection(ConnectablePosition.Direction.BOTTOM)
            .build());
        return MoveVoltageLevelFeederBaysInfos.builder()
            .voltageLevelId("v3")
            .feederBays(moveFeederBayInfos)
            .build();
    }

    public static ShuntCompensatorCreationInfos buildShuntCompensatorCreationInBusBreaker() {
        return ShuntCompensatorCreationInfos.builder()
            .stashed(false)
            .date(Instant.now().truncatedTo(ChronoUnit.MICROS))
            .equipmentId("shuntOneId")
            .equipmentName("hopOne")
            .maximumSectionCount(10)
            .sectionCount(6)
            .maxSusceptance(0.)
            .voltageLevelId("v2")
            .busOrBusbarSectionId("bus2")
            .connectionName("cn2")
            .connectionDirection(ConnectablePosition.Direction.UNDEFINED)
            .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
            .build();
    }

    public static ShuntCompensatorCreationInfos buildShuntCompensatorCreationInNodeBreaker() {
        return ShuntCompensatorCreationInfos.builder()
                .stashed(false)
                .date(Instant.now().truncatedTo(ChronoUnit.MICROS))
                .equipmentId("shuntOneId")
                .equipmentName("hop")
                .maximumSectionCount(10)
                .sectionCount(6)
                .maxSusceptance(0.)
                .voltageLevelId("v2")
                .busOrBusbarSectionId("1B")
                .connectionName("cn")
                .connectionPosition(99)
                .connectionDirection(ConnectablePosition.Direction.UNDEFINED)
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
                .build();
    }

    public static StaticVarCompensatorCreationInfos buildStaticVarCompensatorCreationInBusBreaker() {
        return StaticVarCompensatorCreationInfos.builder()
                .stashed(false)
                .equipmentId("idStaticVarCompensator2")
                .equipmentName("nameStaticVarCompensator2")
                .voltageLevelId("v1")
                .busOrBusbarSectionId("bus1")
                .connectionName("top")
                .connectionDirection(ConnectablePosition.Direction.TOP)
                .maxSusceptance(null)
                .minSusceptance(null)
                .maxQAtNominalV(224.0)
                .minQAtNominalV(200.0)
                .regulationMode(StaticVarCompensator.RegulationMode.VOLTAGE)
                .voltageSetpoint(120.0)
                .reactivePowerSetpoint(300.0)
                .voltageRegulationType(VoltageRegulationType.DISTANT)
                .regulatingTerminalVlId("v1")
                .regulatingTerminalId("idGenerator1")
                .regulatingTerminalType("GENERATOR")
                .standbyAutomatonOn(true)
                .standby(true)
                .b0(221.0)
                .lowVoltageSetpoint(200.0)
                .highVoltageSetpoint(400.0)
                .lowVoltageThreshold(250.0)
                .highVoltageThreshold(300.0)
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
                .build();
    }

    public static StaticVarCompensatorCreationInfos buildStaticVarCompensatorCreationInNodeBreaker() {
        return StaticVarCompensatorCreationInfos.builder()
                .stashed(false)
                .equipmentId("idStaticVarCompensator1")
                .equipmentName("nameStaticVarCompensator1")
                .voltageLevelId("v2")
                .busOrBusbarSectionId("1B")
                .connectionName("top")
                .connectionDirection(ConnectablePosition.Direction.TOP)
                .maxSusceptance(224.0)
                .minSusceptance(200.0)
                .maxQAtNominalV(null)
                .minQAtNominalV(null)
                .regulationMode(StaticVarCompensator.RegulationMode.VOLTAGE)
                .voltageSetpoint(120.0)
                .reactivePowerSetpoint(300.0)
                .voltageRegulationType(VoltageRegulationType.LOCAL)
                .standbyAutomatonOn(false)
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
                .build();
    }

    public static StaticVarCompensatorModificationInfos buildStaticVarCompensatorModification() {
        return StaticVarCompensatorModificationInfos.builder()
                .equipmentId(SVC_ID)
                .equipmentName(new AttributeModification<>("newName", OperationType.SET))
                .minSusceptance(new AttributeModification<>(1., OperationType.SET))
                .maxSusceptance(new AttributeModification<>(40., OperationType.SET))
                .regulationMode(new AttributeModification<>(StaticVarCompensator.RegulationMode.REACTIVE_POWER, OperationType.SET))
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

    public static SubstationCreationInfos buildSubstationCreation() {
        return SubstationCreationInfos.builder()
                .stashed(false)
                .equipmentId("SubstationId")
                .equipmentName("SubstationName")
                .country(Country.AF)
                .properties(List.of(FreePropertyInfos.builder().name("DEMO").value("DemoC").build()))
                .build();
    }

    public static EquipmentDeletionInfos buildSubstationDeletion() {
        return EquipmentDeletionInfos.builder()
                .stashed(false)
                .equipmentType(IdentifiableType.SUBSTATION)
                .equipmentId("s1")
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

    public static TabularCreationInfos buildShuntCompensatorCreations() {
        List<ModificationInfos> creations = List.of(
                ShuntCompensatorCreationInfos.builder()
                        .equipmentId("id1").equipmentName("name1").voltageLevelId("v1").busOrBusbarSectionId("1.1")
                        .connectionName("feederId1").connectionDirection(ConnectablePosition.Direction.TOP).connectionPosition(100).terminalConnected(true)
                        .sectionCount(1).maximumSectionCount(1)
                        .maxSusceptance(2.)
                        .date(Instant.now())
                        .build(),
                ShuntCompensatorCreationInfos.builder()
                        .equipmentId("id2").equipmentName("name2").voltageLevelId("v2").busOrBusbarSectionId("1A")
                        .connectionName("feederId2").connectionDirection(ConnectablePosition.Direction.BOTTOM).connectionPosition(100).terminalConnected(false)
                        .sectionCount(5).maximumSectionCount(10)
                        .shuntCompensatorType(ShuntCompensatorType.REACTOR).maxQAtNominalV(2.)
                        .date(Instant.now())
                        .build(),
                ShuntCompensatorCreationInfos.builder()
                        .equipmentId("id3").equipmentName("name3").voltageLevelId("v3").busOrBusbarSectionId("3A")
                        .connectionName("feederId3").connectionDirection(ConnectablePosition.Direction.BOTTOM).connectionPosition(100).terminalConnected(false).terminalConnected(true)
                        .sectionCount(6).maximumSectionCount(8)
                        .maxSusceptance(88.)
                        .date(Instant.now())
                        .build(),
                ShuntCompensatorCreationInfos.builder()
                        .equipmentId("id4").equipmentName("name4").voltageLevelId("v4").busOrBusbarSectionId("1.A")
                        .connectionName("feederId4").connectionDirection(ConnectablePosition.Direction.BOTTOM).connectionPosition(100).terminalConnected(false)
                        .sectionCount(2).maximumSectionCount(2)
                        .shuntCompensatorType(ShuntCompensatorType.CAPACITOR).maxQAtNominalV(7.)
                        .date(Instant.now())
                        .build(),
                ShuntCompensatorCreationInfos.builder()
                        .equipmentId("id5").equipmentName("name5").voltageLevelId("v5").busOrBusbarSectionId("1A1")
                        .connectionName("name5").connectionDirection(ConnectablePosition.Direction.BOTTOM).connectionPosition(100).terminalConnected(false).terminalConnected(true)
                        .sectionCount(15).maximumSectionCount(20)
                        .shuntCompensatorType(ShuntCompensatorType.CAPACITOR).maxQAtNominalV(2.)
                        .date(Instant.now())
                        .build()
        );
        return TabularCreationInfos.builder()
                .modificationType(ModificationType.SHUNT_COMPENSATOR_CREATION)
                .modifications(creations)
                .stashed(false)
                .date(Instant.now())
                .build();
    }

    public static TabularCreationInfos buildTabularBatteryCreations() {
        List<ModificationInfos> creations = List.of(
            BatteryCreationInfos.builder()
                .equipmentId("id1").equipmentName("name1").voltageLevelId("v1").busOrBusbarSectionId("1.1")
                .connectionName("feederId1").connectionDirection(ConnectablePosition.Direction.TOP).connectionPosition(100).terminalConnected(true)
                .minP(0).maxP(100)
                .targetP(50).targetQ(20D)
                .minQ(7D).maxQ(13D).participate(true).droop(0.5F)
                .reactiveCapabilityCurve(false).reactiveCapabilityCurvePoints(List.of())
                .date(Instant.now())
                .build(),
            BatteryCreationInfos.builder()
                .equipmentId("id2").equipmentName("name2").voltageLevelId("v2").busOrBusbarSectionId("1A")
                .connectionName("feederId2").connectionDirection(ConnectablePosition.Direction.BOTTOM).connectionPosition(100).terminalConnected(false)
                .minP(0).maxP(500)
                .targetP(300).targetQ(40D)
                .minQ(7D).maxQ(100D).participate(false)
                .reactiveCapabilityCurve(false).reactiveCapabilityCurvePoints(List.of())
                .date(Instant.now())
                .build(),
            BatteryCreationInfos.builder()
                .equipmentId("id3").voltageLevelId("v3").busOrBusbarSectionId("3A")
                .connectionName("feederId3").connectionDirection(ConnectablePosition.Direction.BOTTOM).connectionPosition(100).terminalConnected(false).terminalConnected(true)
                .minP(0).maxP(200)
                .targetP(150).targetQ(400D)
                .reactiveCapabilityCurve(false).reactiveCapabilityCurvePoints(List.of())
                .date(Instant.now())
                .build(),
            BatteryCreationInfos.builder()
                .equipmentId("id4").equipmentName("name4").voltageLevelId("v4").busOrBusbarSectionId("1.A")
                .connectionName("feederId4").connectionDirection(ConnectablePosition.Direction.BOTTOM).connectionPosition(100).terminalConnected(false)
                .minP(0).maxP(800)
                .targetP(700).targetQ(20D)
                .participate(false)
                .reactiveCapabilityCurve(true).reactiveCapabilityCurvePoints(List.of(ReactiveCapabilityCurvePointsInfos.builder().p(1.).minQ(2.).maxQ(3.).build(),
                        ReactiveCapabilityCurvePointsInfos.builder().p(5.).minQ(6.).maxQ(7.).build(), ReactiveCapabilityCurvePointsInfos.builder().p(9.).minQ(10.).maxQ(11.).build()))
                .date(Instant.now())
                .build(),
            BatteryCreationInfos.builder()
                .equipmentId("id5").voltageLevelId("v5").busOrBusbarSectionId("1A1")
                .connectionName("name5").connectionDirection(ConnectablePosition.Direction.BOTTOM).connectionPosition(100).terminalConnected(false).terminalConnected(true)
                .minP(0).maxP(200).targetQ(400D)
                .targetP(150)
                .reactiveCapabilityCurve(false).reactiveCapabilityCurvePoints(List.of())
                .date(Instant.now())
                .build(),
            BatteryCreationInfos.builder()
                .equipmentId("id6").voltageLevelId("v5").busOrBusbarSectionId("1A1")
                .connectionName("v6battery").connectionDirection(ConnectablePosition.Direction.BOTTOM).connectionPosition(100).terminalConnected(false).terminalConnected(true)
                .minP(0).maxP(200).targetQ(400D)
                .targetP(150)
                .reactiveCapabilityCurve(true).reactiveCapabilityCurvePoints(List.of(ReactiveCapabilityCurvePointsInfos.builder().p(1.).minQ(2.).maxQ(3.).build(),
                        ReactiveCapabilityCurvePointsInfos.builder().p(5.).minQ(6.).maxQ(7.).build(), ReactiveCapabilityCurvePointsInfos.builder().p(9.).minQ(10.).maxQ(11.).build()))
                .date(Instant.now())
                .build(),
            BatteryCreationInfos.builder()
                .equipmentId("id7").voltageLevelId("v6").busOrBusbarSectionId("1B1")
                .connectionName("v5battery").connectionDirection(ConnectablePosition.Direction.BOTTOM).connectionPosition(100).terminalConnected(false)
                .minP(0).maxP(200).targetQ(400D)
                .targetP(150)
                .minQ(1.).maxQ(100.)
                .reactiveCapabilityCurve(true).reactiveCapabilityCurvePoints(List.of(ReactiveCapabilityCurvePointsInfos.builder().p(1.).minQ(2.).maxQ(3.).build(),
                        ReactiveCapabilityCurvePointsInfos.builder().p(5.).minQ(6.).maxQ(7.).build(), ReactiveCapabilityCurvePointsInfos.builder().p(9.).minQ(10.).maxQ(11.).build()))
                .date(Instant.now())
                .build()
        );
        return TabularCreationInfos.builder()
            .modificationType(ModificationType.BATTERY_CREATION)
            .modifications(creations)
            .stashed(false)
            .date(Instant.now())
            .build();
    }

    public static TabularCreationInfos buildTabularGeneratorCreations() {
        List<ModificationInfos> creations = List.of(
            GeneratorCreationInfos.builder()
                .equipmentId("id1").equipmentName("name1").voltageLevelId("v1").busOrBusbarSectionId("1.1")
                .connectionName("feederId1").connectionDirection(ConnectablePosition.Direction.TOP).connectionPosition(100).terminalConnected(true)
                .energySource(EnergySource.HYDRO).minP(0).maxP(100).ratedS(10D)
                .targetP(50).targetQ(20D).voltageRegulationOn(true).targetV(370D)
                .plannedActivePowerSetPoint(70D).marginalCost(5D).plannedOutageRate(8D).forcedOutageRate(3D)
                .minQ(7D).maxQ(13D).participate(true).droop(0.5F)
                .directTransX(5D).stepUpTransformerX(45D)
                .regulatingTerminalId("v2load").regulatingTerminalType("LOAD").regulatingTerminalVlId("v2").qPercent(35D)
                .reactiveCapabilityCurve(false).reactiveCapabilityCurvePoints(List.of())
                .date(Instant.now())
                .build(),
            GeneratorCreationInfos.builder()
                .equipmentId("id2").equipmentName("name2").voltageLevelId("v2").busOrBusbarSectionId("1A")
                .connectionName("feederId2").connectionDirection(ConnectablePosition.Direction.BOTTOM).connectionPosition(100).terminalConnected(false)
                .energySource(EnergySource.NUCLEAR).minP(0).maxP(500)
                .targetP(300).targetQ(400D).voltageRegulationOn(false)
                .plannedActivePowerSetPoint(200D).forcedOutageRate(3D)
                .minQ(7D).maxQ(100.).participate(false)
                .stepUpTransformerX(45D)
                .reactiveCapabilityCurve(false).reactiveCapabilityCurvePoints(List.of())
                .date(Instant.now())
                .build(),
            GeneratorCreationInfos.builder()
                .equipmentId("id3").voltageLevelId("v3").busOrBusbarSectionId("3A")
                .connectionName("feederId3").connectionDirection(ConnectablePosition.Direction.BOTTOM).connectionPosition(100).terminalConnected(false).terminalConnected(true)
                .energySource(EnergySource.WIND).minP(0).maxP(200)
                .targetP(150).voltageRegulationOn(true).targetV(375D)
                .reactiveCapabilityCurve(false).reactiveCapabilityCurvePoints(List.of())
                .date(Instant.now())
                .build(),
            GeneratorCreationInfos.builder()
                .equipmentId("id4").equipmentName("name4").voltageLevelId("v4").busOrBusbarSectionId("1.A")
                .connectionName("feederId4").connectionDirection(ConnectablePosition.Direction.BOTTOM).connectionPosition(100).terminalConnected(false)
                .energySource(EnergySource.OTHER).minP(0).maxP(800)
                .targetP(700).targetQ(20D).voltageRegulationOn(true).targetV(373D)
                .marginalCost(5D).plannedOutageRate(8D)
                .participate(false)
                .directTransX(5D)
                .regulatingTerminalId("v5load").regulatingTerminalType("LOAD").regulatingTerminalVlId("v5").qPercent(75D)
                .reactiveCapabilityCurve(true).reactiveCapabilityCurvePoints(List.of(ReactiveCapabilityCurvePointsInfos.builder().p(1.).minQ(2.).maxQ(3.).build(),
                        ReactiveCapabilityCurvePointsInfos.builder().p(5.).minQ(6.).maxQ(7.).build(), ReactiveCapabilityCurvePointsInfos.builder().p(9.).minQ(10.).maxQ(11.).build()))
                .date(Instant.now())
                .build(),
            GeneratorCreationInfos.builder()
                .equipmentId("id5").voltageLevelId("v5").busOrBusbarSectionId("1A1")
                .connectionName("name5").connectionDirection(ConnectablePosition.Direction.BOTTOM).connectionPosition(100).terminalConnected(false).terminalConnected(true)
                .energySource(EnergySource.WIND).minP(0).maxP(200)
                .targetP(150).voltageRegulationOn(true).targetV(375D)
                .reactiveCapabilityCurve(false).reactiveCapabilityCurvePoints(List.of())
                .build(),
            GeneratorCreationInfos.builder()
                .equipmentId("id6").voltageLevelId("v5").busOrBusbarSectionId("1A1")
                .connectionName("v5generator").connectionDirection(ConnectablePosition.Direction.BOTTOM).connectionPosition(100).terminalConnected(false).terminalConnected(true)
                .energySource(EnergySource.WIND).minP(0).maxP(200)
                .targetP(150).voltageRegulationOn(true).targetV(375D)
                .reactiveCapabilityCurve(true).reactiveCapabilityCurvePoints(List.of(ReactiveCapabilityCurvePointsInfos.builder().p(1.).minQ(2.).maxQ(3.).build(),
                        ReactiveCapabilityCurvePointsInfos.builder().p(5.).minQ(6.).maxQ(7.).build(), ReactiveCapabilityCurvePointsInfos.builder().p(9.).minQ(10.).maxQ(11.).build()))
                .date(Instant.now())
                .build(),
            GeneratorCreationInfos.builder()
                .equipmentId("id7").voltageLevelId("v6").busOrBusbarSectionId("1B1")
                .connectionName("v6generator").connectionDirection(ConnectablePosition.Direction.BOTTOM).connectionPosition(100).terminalConnected(false)
                .energySource(EnergySource.HYDRO).minP(0).maxP(200)
                .targetP(150).voltageRegulationOn(true).targetV(375D)
                .minQ(1.).maxQ(100.)
                .reactiveCapabilityCurve(true).reactiveCapabilityCurvePoints(List.of(ReactiveCapabilityCurvePointsInfos.builder().p(1.).minQ(2.).maxQ(3.).build(),
                        ReactiveCapabilityCurvePointsInfos.builder().p(5.).minQ(6.).maxQ(7.).build(), ReactiveCapabilityCurvePointsInfos.builder().p(9.).minQ(10.).maxQ(11.).build()))
                .date(Instant.now())
                .build()
        );
        return TabularCreationInfos.builder()
            .modificationType(ModificationType.GENERATOR_CREATION)
            .modifications(creations)
            .stashed(false)
            .date(Instant.now())
            .build();
    }

    public static TabularCreationInfos buildTabularLoadCreations() {
        List<ModificationInfos> creations = List.of(
            LoadCreationInfos.builder()
                .equipmentId("id1").equipmentName("name1").voltageLevelId("v1").busOrBusbarSectionId("1.1")
                .connectionName("feederId1").connectionDirection(ConnectablePosition.Direction.TOP).connectionPosition(100).terminalConnected(true)
                .loadType(LoadType.AUXILIARY).p0(0).q0(100)
                .date(Instant.now())
                .build(),
            LoadCreationInfos.builder()
                .equipmentId("id2").equipmentName("name2").voltageLevelId("v2").busOrBusbarSectionId("1A")
                .connectionName("feederId2").connectionDirection(ConnectablePosition.Direction.BOTTOM).connectionPosition(100).terminalConnected(false)
                .loadType(LoadType.FICTITIOUS).p0(0).q0(500)
                .date(Instant.now())
                .build(),
            LoadCreationInfos.builder()
                .equipmentId("id3").voltageLevelId("v3").busOrBusbarSectionId("3A")
                .connectionName("feederId3").connectionDirection(ConnectablePosition.Direction.BOTTOM).connectionPosition(100).terminalConnected(false).terminalConnected(true)
                .loadType(LoadType.UNDEFINED).p0(0).q0(200)
                .date(Instant.now())
                .build(),
            LoadCreationInfos.builder()
                .equipmentId("id4").equipmentName("name4").voltageLevelId("v4").busOrBusbarSectionId("1.A")
                .connectionName("feederId4").connectionDirection(ConnectablePosition.Direction.BOTTOM).connectionPosition(100).terminalConnected(false)
                .loadType(LoadType.AUXILIARY).p0(0).q0(800)
                .date(Instant.now())
                .build(),
            LoadCreationInfos.builder()
                .equipmentId("id5").voltageLevelId("v5").busOrBusbarSectionId("1A1")
                .connectionName("name5").connectionDirection(ConnectablePosition.Direction.BOTTOM).connectionPosition(100).terminalConnected(false).terminalConnected(true)
                .loadType(LoadType.FICTITIOUS).p0(0).q0(200)
                .date(Instant.now())
                .build(),
            LoadCreationInfos.builder()
                .equipmentId("v5load").voltageLevelId("v5").busOrBusbarSectionId("1A1")
                .connectionName("v5load").connectionDirection(ConnectablePosition.Direction.BOTTOM).connectionPosition(100).terminalConnected(false).terminalConnected(true)
                .loadType(LoadType.UNDEFINED).p0(0).q0(200)
                .date(Instant.now())
                .build()
        );
        return TabularCreationInfos.builder()
            .modificationType(ModificationType.LOAD_CREATION)
            .modifications(creations)
            .stashed(false)
            .csvFilename("filename")
            .date(Instant.now())
            .build();
    }

    public static ModificationInfos buildCompositeModification() {
        List<ModificationInfos> modifications = List.of(
                CompositeModificationInfos.builder()
                        .activated(true)
                        .name("sub composite 1")
                        .modificationsInfos(
                                List.of(
                                        ModificationCreation.getModificationGenerator("idGenerator", "other idGenerator name"),
                                        // this should throw an error but not stop the execution of the composite modification and all the other content
                                        buildThrowingModification()
                                )
                        ).build(),
                ModificationCreation.getModificationGenerator("idGenerator", "new idGenerator name"),
                ModificationCreation.getCreationLoad("v1", "idLoad", "nameLoad", "1.1", LoadType.UNDEFINED),
                ModificationCreation.getCreationBattery("v1", "idBattery", "nameBattery", "1.1"),
                // test of a composite modification inside a composite modification inside a composite modification
                CompositeModificationInfos.builder()
                        .activated(true)
                        .name("sub composite 2")
                        .modificationsInfos(
                                List.of(
                                        CompositeModificationInfos.builder()
                                                .activated(true)
                                                .name("sub sub composite")
                                                .modificationsInfos(
                                                        List.of(ModificationCreation.getModificationGenerator("idGenerator", "other idGenerator name again"))
                                                ).build(),
                                        ModificationCreation.getModificationGenerator("idGenerator", "even newer idGenerator name")
                                )
                        ).build()
        );
        return CompositeModificationInfos.builder()
                .name("main composite")
                .modificationsInfos(modifications)
                .stashed(false)
                .build();
    }

    public static GeneratorCreationInfos buildThrowingModification() {
        return ModificationCreation.getCreationGenerator(
                "v1", "idGenerator", "nameGenerator", "1B", "v2load", "LOAD", "v1"
        );
    }

    public static FilterInfos filterInfos(UUID id, String name) {
        return FilterInfos.builder().id(id).name(name).build();
    }

    public static GenerationDispatchInfos buildGenerationDispatch() {
        return GenerationDispatchInfos.builder()
                .stashed(false)
                .lossCoefficient(20.)
                .defaultOutageRate(0.)
                // filter 3 only contains generators missing in the test networks: the filter is loaded and serialized
                // by the generic tests (apply, round trip serialization) without changing the dispatch
                .generatorsWithoutOutage(List.of(filterInfos(FILTER_ID_3, "filter3")))
                .generatorsWithFixedSupply(List.of())
                .generatorsFrequencyReserve(List.of())
                .substationsGeneratorsOrdering(List.of())
                .build();
    }

    public static ModificationInfos buildModificationReference() {
        ModificationInfos compositeInfo = buildCompositeModification();
        return ModificationReferenceInfos.builder()
                .referenceType(ModificationReferenceInfos.Type.COMPOSITE)
                .referencedId(UUID.randomUUID())
                .referencedInfos(compositeInfo)
                .stashed(false)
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

    public static TwoWindingsTransformerCreationInfos buildTwoWindingsTransformerCreationMixedBreaker() {
        return TwoWindingsTransformerCreationInfos.builder()
                .stashed(false)
                .equipmentId("id2wt1")
                .equipmentName("2wtName")
                .voltageLevelId1("v1")
                .busOrBusbarSectionId1("1.1")
                .connected1(true)
                .voltageLevelId2("v3")
                .busOrBusbarSectionId2("bus3")
                .connected2(true)
                .g(100.0)
                .b(200.0)
                .ratedU1(1000)
                .ratedU2(1010)
                .ratedS(1.)
                .x(300)
                .r(400)
                .connectionName1("cnid2wt1")
                .connectionDirection1(ConnectablePosition.Direction.TOP)
                .connectionName2("cnid2wt2")
                .connectionDirection2(ConnectablePosition.Direction.TOP)
                .phaseTapChanger(PhaseTapChangerCreationInfos.builder()
                        .lowTapPosition(1)
                        .tapPosition(2)
                        .terminalRefConnectableId("v1load")
                        .terminalRefConnectableVlId("v1")
                        .regulating(false)
                        .terminalRefConnectableType("LOAD")
                        .regulationMode(PhaseTapChanger.RegulationMode.CURRENT_LIMITER)
                        .steps(List.of(TapChangerStepCreationInfos.builder()
                                        .index(1)
                                        .rho(1)
                                        .r(0)
                                        .x(0)
                                        .g(0)
                                        .b(0)
                                        .alpha(0)
                                        .build(),
                                TapChangerStepCreationInfos.builder()
                                        .index(2)
                                        .rho(1)
                                        .r(0)
                                        .x(0)
                                        .g(0)
                                        .b(0)
                                        .alpha(0.)
                                        .build(),
                                TapChangerStepCreationInfos.builder()
                                        .index(3)
                                        .rho(1)
                                        .r(0)
                                        .x(0)
                                        .g(0)
                                        .b(0)
                                        .alpha(0.)
                                        .build()
                        )).build())
                .ratioTapChanger(RatioTapChangerCreationInfos.builder()
                        .lowTapPosition(5)
                        .tapPosition(6)
                        .regulating(true)
                        .targetDeadband(1.)
                        .terminalRefConnectableId("v1load")
                        .terminalRefConnectableVlId("v1")
                        .terminalRefConnectableType("LOAD")
                        .loadTapChangingCapabilities(true)
                        .targetV(5.)
                        .steps(List.of(TapChangerStepCreationInfos.builder()
                                        .index(5)
                                        .rho(1)
                                        .r(0)
                                        .x(0)
                                        .g(0)
                                        .b(0)
                                        .build(),
                                TapChangerStepCreationInfos.builder()
                                        .index(6)
                                        .rho(1)
                                        .r(0)
                                        .x(0)
                                        .g(0)
                                        .b(0)
                                        .build(),
                                TapChangerStepCreationInfos.builder()
                                        .index(7)
                                        .rho(1)
                                        .r(0)
                                        .x(0)
                                        .g(0)
                                        .b(0)
                                        .build(),
                                TapChangerStepCreationInfos.builder()
                                        .index(8)
                                        .rho(1)
                                        .r(0)
                                        .x(0)
                                        .g(0)
                                        .b(0)
                                        .build()
                        ))
                        .build())
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
                .build();
    }

    public static TwoWindingsTransformerCreationInfos buildTwoWindingsTransformerCreationBusBreaker() {
        return TwoWindingsTransformerCreationInfos.builder()
                .stashed(false)
                .equipmentId("new2wt")
                .equipmentName("new2wt")
                .r(1.)
                .x(2.)
                .g(3.)
                .b(4.)
                .ratedU1(5.)
                .ratedU2(6.)
                .ratedS(1.)
                .voltageLevelId1("v1")
                .busOrBusbarSectionId1("bus1")
                .connected1(true)
                .voltageLevelId2("v12")
                .busOrBusbarSectionId2("bus12")
                .connected2(true)
                .operationalLimitsGroups(
                    List.of(
                        OperationalLimitsGroupInfos.builder()
                            .id("limitSet1")
                            .currentLimits(
                                    CurrentLimitsInfos.builder()
                            .permanentLimit(3.)
                            .temporaryLimits(
                                    List.of(CurrentTemporaryLimitCreationInfos.builder().name("IT5").acceptableDuration(98647).value(45.).build())
                            ).build()
                        ).applicability(Applicability.SIDE1).limitsProperties(List.of()).build(),
                        OperationalLimitsGroupInfos.builder()
                            .id("limitSet2")
                            .currentLimits(
                                CurrentLimitsInfos.builder()
                                    .permanentLimit(2.)
                                    .temporaryLimits(
                                        List.of(CurrentTemporaryLimitCreationInfos.builder().name("IT10").acceptableDuration(683647).value(791.).build())
                                    ).build()).applicability(Applicability.SIDE2)
                            .limitsProperties(List.of())
                            .build()
                    )
                )
                .selectedOperationalLimitsGroupId1("limitSet1")
                .selectedOperationalLimitsGroupId2("limitSet2")
                .connectionName1("cn201")
                .connectionDirection1(ConnectablePosition.Direction.TOP)
                .connectionName2("cn202")
                .connectionDirection2(ConnectablePosition.Direction.TOP)
                .phaseTapChanger(PhaseTapChangerCreationInfos.builder()
                        .lowTapPosition(1)
                        .tapPosition(2)
                        .terminalRefConnectableId("idGenerator1")
                        .terminalRefConnectableVlId("v1")
                        .regulating(false)
                        .terminalRefConnectableType("GENERATOR")
                        .regulationMode(PhaseTapChanger.RegulationMode.CURRENT_LIMITER)
                        .steps(List.of(TapChangerStepCreationInfos.builder()
                                        .index(1)
                                        .rho(1)
                                        .r(0)
                                        .x(0)
                                        .g(0)
                                        .b(0)
                                        .alpha(0)
                                        .build(),
                                TapChangerStepCreationInfos.builder()
                                        .index(2)
                                        .rho(1)
                                        .r(0)
                                        .x(0)
                                        .g(0)
                                        .b(0)
                                        .alpha(0.)
                                        .build(),
                                TapChangerStepCreationInfos.builder()
                                        .index(3)
                                        .rho(1)
                                        .r(0)
                                        .x(0)
                                        .g(0)
                                        .b(0)
                                        .alpha(0.)
                                        .build()
                        )).build())
                .ratioTapChanger(RatioTapChangerCreationInfos.builder()
                        .lowTapPosition(5)
                        .tapPosition(6)
                        .regulating(true)
                        .targetDeadband(1.)
                        .terminalRefConnectableId("idGenerator1")
                        .terminalRefConnectableVlId("v2")
                        .terminalRefConnectableType("GENERATOR")
                        .loadTapChangingCapabilities(true)
                        .targetV(5.)
                        .steps(List.of(TapChangerStepCreationInfos.builder()
                                        .index(5)
                                        .rho(1)
                                        .r(0)
                                        .x(0)
                                        .g(0)
                                        .b(0)
                                        .build(),
                                TapChangerStepCreationInfos.builder()
                                        .index(6)
                                        .rho(1)
                                        .r(0)
                                        .x(0)
                                        .g(0)
                                        .b(0)
                                        .build(),
                                TapChangerStepCreationInfos.builder()
                                        .index(7)
                                        .rho(1)
                                        .r(0)
                                        .x(0)
                                        .g(0)
                                        .b(0)
                                        .build(),
                                TapChangerStepCreationInfos.builder()
                                        .index(8)
                                        .rho(1)
                                        .r(0)
                                        .x(0)
                                        .g(0)
                                        .b(0)
                                        .build()
                        ))
                        .build())
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
                .build();
    }

    public static NetworkReductionInfos buildNetworkReduction() {
        return NetworkReductionInfos.builder()
                .filters(List.of(new FilterInfos(FILTER_ID_1, "S3"), new FilterInfos(FILTER_ID_2, "S3 and S4")))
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

    public static VscCreationInfos buildVscCreation() {
        return VscCreationInfos.builder()
                .stashed(false)
                .equipmentId("vsc1")
                .equipmentName("vsc1Name")
                .nominalV(39.)
                .r(4.)
                .maxP(56.)
                .p0(5F)
                .operatorActivePowerLimitFromSide2ToSide1(5.6F)
                .convertersMode(HvdcLine.ConvertersMode.SIDE_1_INVERTER_SIDE_2_RECTIFIER)
                .activePowerSetpoint(5.)
                .operatorActivePowerLimitFromSide1ToSide2(6.0F)
                .operatorActivePowerLimitFromSide2ToSide1(8F)
                .droop(1F)
                .angleDroopActivePowerControl(true)
                .converterStation1(buildConverterStationCreationWithReactiveCapabilityCurve())
                .converterStation2(buildConverterStationCreationWithMinMaxReactiveLimits())
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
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

    public static ModificationInfos buildVoltageLevelCreation() {
        VoltageLevelCreationInfos voltageLevelInfos = ModificationCreation.getCreationVoltageLevel("s2", "vlId", "vlName");
        voltageLevelInfos.setProperties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()));
        return voltageLevelInfos;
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

    public static EquipmentDeletionInfos buildVoltageLevelDeletion() {
        return EquipmentDeletionInfos.builder()
                .stashed(false)
                .equipmentType(IdentifiableType.VOLTAGE_LEVEL)
                .equipmentId("v1")
                .build();
    }

    public static LimitSetsTabularModificationInfos buildLimitSetModifications() {
        return LimitSetsTabularModificationInfos.builder()
                .modificationType(ModificationType.LINE_MODIFICATION)
                .modifications(List.of(
                        LineModificationInfos.builder().equipmentId("line1")
                                .selectedOperationalLimitsGroupId1(new AttributeModification<>("", OperationType.UNSET))
                                .operationalLimitsGroups(
                                        List.of(
                                                OperationalLimitsGroupModificationInfos.builder()
                                                        .id("DEFAULT")
                                                        .applicability(OperationalLimitsGroupInfos.Applicability.SIDE1)
                                                        .modificationType(OperationalLimitsGroupModificationType.MODIFY)
                                                        .temporaryLimitsModificationType(TemporaryLimitModificationType.REPLACE)
                                                        .currentLimits(CurrentLimitsModificationInfos.builder()
                                                                .temporaryLimits(List.of(
                                                                        CurrentTemporaryLimitModificationInfos.builder()
                                                                                .modificationType(TemporaryLimitModificationType.REPLACE)
                                                                                .name(toAttributeModification("test1", OperationType.SET))
                                                                                .acceptableDuration(toAttributeModification(2, OperationType.SET))
                                                                                .value(toAttributeModification(10., OperationType.SET))
                                                                                .build()
                                                                )).build())
                                                        .build(),
                                                OperationalLimitsGroupModificationInfos.builder()
                                                        .id("DEFAULT")
                                                        .applicability(OperationalLimitsGroupInfos.Applicability.SIDE1)
                                                        .modificationType(OperationalLimitsGroupModificationType.MODIFY)
                                                        .temporaryLimitsModificationType(TemporaryLimitModificationType.ADD)
                                                        .currentLimits(CurrentLimitsModificationInfos.builder()
                                                                .temporaryLimits(List.of(
                                                                        CurrentTemporaryLimitModificationInfos.builder()
                                                                                .modificationType(TemporaryLimitModificationType.ADD)
                                                                                .name(toAttributeModification("test2", OperationType.SET))
                                                                                .acceptableDuration(toAttributeModification(1, OperationType.SET))
                                                                                .value(toAttributeModification(10., OperationType.SET))
                                                                                .build()
                                                                )).build())
                                                        .build()))
                                .date(Instant.now())
                                .build(),
                        LineModificationInfos.builder()
                                .equipmentId("line2")
                                .selectedOperationalLimitsGroupId1(new AttributeModification<>("DEFAULT", OperationType.SET))
                                .selectedOperationalLimitsGroupId2(new AttributeModification<>("", OperationType.UNSET))
                                .operationalLimitsGroups(List.of(
                                        OperationalLimitsGroupModificationInfos.builder()
                                                .id("DEFAULT")
                                                .applicability(OperationalLimitsGroupInfos.Applicability.SIDE1)
                                                .modificationType(OperationalLimitsGroupModificationType.ADD)
                                                .temporaryLimitsModificationType(TemporaryLimitModificationType.ADD)
                                                .currentLimits(CurrentLimitsModificationInfos.builder()
                                                        .permanentLimit(99.)
                                                        .temporaryLimits(List.of(
                                                                CurrentTemporaryLimitModificationInfos.builder()
                                                                        .modificationType(TemporaryLimitModificationType.ADD)
                                                                        .name(toAttributeModification("test1", OperationType.SET))
                                                                        .acceptableDuration(toAttributeModification(1, OperationType.SET))
                                                                        .value(toAttributeModification(10., OperationType.SET))
                                                                        .build()
                                                        )).build())
                                                .build()))
                                .date(Instant.now())
                                .build(),
                        // Should generate an warning because there's no match for this temporary limit modification
                        LineModificationInfos.builder().equipmentId("line1").operationalLimitsGroups(List.of(OperationalLimitsGroupModificationInfos.builder()
                                        .id("DEFAULT")
                                        .applicability(OperationalLimitsGroupInfos.Applicability.SIDE1)
                                        .modificationType(OperationalLimitsGroupModificationType.MODIFY)
                                        .temporaryLimitsModificationType(TemporaryLimitModificationType.MODIFY)
                                        .currentLimits(CurrentLimitsModificationInfos.builder()
                                                .temporaryLimits(List.of(
                                                        // throws a warning
                                                        CurrentTemporaryLimitModificationInfos.builder()
                                                                .modificationType(TemporaryLimitModificationType.MODIFY)
                                                                .name(toAttributeModification("test0", OperationType.SET))
                                                                .acceptableDuration(toAttributeModification(3, OperationType.SET))
                                                                .value(toAttributeModification(10., OperationType.SET))
                                                                .build(),
                                                        // valid modification
                                                        CurrentTemporaryLimitModificationInfos.builder()
                                                                .modificationType(TemporaryLimitModificationType.MODIFY)
                                                                .name(toAttributeModification("test1", OperationType.SET))
                                                                .acceptableDuration(toAttributeModification(2, OperationType.SET))
                                                                .value(toAttributeModification(50., OperationType.SET))
                                                                .build(),
                                                        CurrentTemporaryLimitModificationInfos.builder()
                                                                .modificationType(TemporaryLimitModificationType.ADD)
                                                                .name(toAttributeModification("test2_plus", OperationType.SET))
                                                                .acceptableDuration(toAttributeModification(1, OperationType.SET))
                                                                .value(toAttributeModification(25., OperationType.SET))
                                                                .build(),
                                                        CurrentTemporaryLimitModificationInfos.builder()
                                                                .modificationType(TemporaryLimitModificationType.DELETE)
                                                                .name(toAttributeModification("test2", OperationType.SET))
                                                                .acceptableDuration(toAttributeModification(1, OperationType.SET))
                                                                .value(toAttributeModification(15., OperationType.SET))
                                                                .build()
                                                )).build())
                                        .build()))
                                .date(Instant.now())
                                .build(),
                        //Should fail since provided operational limit group already exists on this side
                        LineModificationInfos.builder()
                                .equipmentId("line2")
                                .selectedOperationalLimitsGroupId1(new AttributeModification<>("DEFAULT", OperationType.SET))
                                .selectedOperationalLimitsGroupId2(new AttributeModification<>("DEFAULT", OperationType.SET))
                                .operationalLimitsGroups(List.of(OperationalLimitsGroupModificationInfos.builder()
                                        .id("DEFAULT")
                                        .applicability(OperationalLimitsGroupInfos.Applicability.SIDE1)
                                        .modificationType(OperationalLimitsGroupModificationType.ADD)
                                        .temporaryLimitsModificationType(TemporaryLimitModificationType.ADD)
                                        .build()))
                                .date(Instant.now())
                                .build(),
                        //group0 already exists in network for this equipment
                        LineModificationInfos.builder()
                                .equipmentId("line2")
                                .selectedOperationalLimitsGroupId2(new AttributeModification<>("group0", OperationType.SET))
                                .operationalLimitsGroups(List.of(
                                        OperationalLimitsGroupModificationInfos.builder()
                                                .id("group0")
                                                .applicability(OperationalLimitsGroupInfos.Applicability.SIDE2)
                                                .modificationType(OperationalLimitsGroupModificationType.REPLACE)
                                                .temporaryLimitsModificationType(TemporaryLimitModificationType.ADD)
                                                .currentLimits(CurrentLimitsModificationInfos.builder()
                                                        .permanentLimit(99.)
                                                        .temporaryLimits(List.of(
                                                                CurrentTemporaryLimitModificationInfos.builder()
                                                                        .modificationType(TemporaryLimitModificationType.ADD)
                                                                        .name(toAttributeModification("test1", OperationType.SET))
                                                                        .acceptableDuration(toAttributeModification(1, OperationType.SET))
                                                                        .value(toAttributeModification(10., OperationType.SET))
                                                                        .build()
                                                        )).build())
                                                .build()))
                                .date(Instant.now())
                                .build(),
                        //group0 already exists in network for this equipment, so MODIFY_OR_ADD will be a modification
                        LineModificationInfos.builder()
                                .equipmentId("line2")
                                .selectedOperationalLimitsGroupId2(new AttributeModification<>("group0", OperationType.SET))
                                .operationalLimitsGroups(List.of(
                                        OperationalLimitsGroupModificationInfos.builder()
                                                .id("group0")
                                                .applicability(OperationalLimitsGroupInfos.Applicability.SIDE2)
                                                .modificationType(OperationalLimitsGroupModificationType.MODIFY_OR_ADD)
                                                .temporaryLimitsModificationType(TemporaryLimitModificationType.ADD)
                                                .currentLimits(CurrentLimitsModificationInfos.builder()
                                                        .permanentLimit(100.)
                                                        .build())
                                                .build()))
                                .date(Instant.now())
                                .build(),
                        LineModificationInfos.builder()
                                .equipmentId("line2")
                                .selectedOperationalLimitsGroupId2(new AttributeModification<>("group0", OperationType.SET))
                                .operationalLimitsGroups(List.of(
                                        OperationalLimitsGroupModificationInfos.builder()
                                                .id("UNKNOWN")
                                                .applicability(OperationalLimitsGroupInfos.Applicability.SIDE2)
                                                .build()))
                                .date(Instant.now())
                                .build())
                )
                .date(Instant.now())
                .build();
    }

    public static ModificationInfos buildTabularLineModifications() {
        List<ModificationInfos> modifications = List.of(
                LineModificationInfos.builder().equipmentId("line1").r(new AttributeModification<>(10., OperationType.SET)).date(Instant.now()).build(),
                LineModificationInfos.builder().equipmentId("line2").x(new AttributeModification<>(20., OperationType.SET)).date(Instant.now()).build(),
                LineModificationInfos.builder().equipmentId("line3").g1(new AttributeModification<>(30., OperationType.SET)).date(Instant.now()).build(),
                LineModificationInfos.builder().equipmentId("line3").b1(new AttributeModification<>(40., OperationType.SET)).date(Instant.now()).build(),
                LineModificationInfos.builder().equipmentId("unknownLine").b2(new AttributeModification<>(60., OperationType.SET)).date(Instant.now()).build()
        );
        return TabularModificationInfos.builder()
                .modificationType(ModificationType.LINE_MODIFICATION)
                .modifications(modifications)
                .stashed(false)
                .date(Instant.now())
                .build();
    }

    public static ModificationInfos buildTabularGeneratorModifications() {
        List<ModificationInfos> modifications = List.of(
                GeneratorModificationInfos.builder().equipmentId("idGenerator").maxP(new AttributeModification<>(500., OperationType.SET)).date(Instant.now()).build(),
                GeneratorModificationInfos.builder().equipmentId("v5generator").maxP(new AttributeModification<>(500., OperationType.SET)).date(Instant.now()).build(),
                GeneratorModificationInfos.builder().equipmentId("v6generator").maxP(new AttributeModification<>(500., OperationType.SET)).date(Instant.now()).build(),
                GeneratorModificationInfos.builder().equipmentId("unknownGenerator").maxP(new AttributeModification<>(500., OperationType.SET)).date(Instant.now()).build()
        );
        return TabularModificationInfos.builder()
                .modificationType(ModificationType.GENERATOR_MODIFICATION)
                .modifications(modifications)
                .stashed(false)
                .date(Instant.now())
                .build();
    }

    public static ModificationInfos buildTabularSubstationModifications() {

        List<ModificationInfos> modifications = List.of(
                SubstationModificationInfos.builder().equipmentId("s1").equipmentName(new AttributeModification<>("s1", OperationType.SET)).country(new AttributeModification<>(Country.BE,
                        OperationType.SET)).date(Instant.now()).build(),
                SubstationModificationInfos.builder().equipmentId("s2").equipmentName(new AttributeModification<>("s2", OperationType.SET)).country(new AttributeModification<>(Country.BE,
                        OperationType.SET)).date(Instant.now()).build()
        );
        return TabularModificationInfos.builder()
                .modificationType(ModificationType.SUBSTATION_MODIFICATION)
                .modifications(modifications)
                .stashed(false)
                .date(Instant.now())
                .build();
    }

    public static ModificationInfos buildTabularShuntCompensatorModifications() {
        List<ModificationInfos> modifications = List.of(
                ShuntCompensatorModificationInfos.builder().equipmentId("v2shunt").maximumSectionCount(new AttributeModification<>(100, OperationType.SET)).sectionCount(new AttributeModification<>(10,
                        OperationType.SET)).date(Instant.now()).build(),
                ShuntCompensatorModificationInfos.builder().equipmentId("v5shunt").maximumSectionCount(new AttributeModification<>(200, OperationType.SET)).sectionCount(new AttributeModification<>(20,
                        OperationType.SET)).date(Instant.now()).build()
        );
        return TabularModificationInfos.builder()
                .modificationType(ModificationType.SHUNT_COMPENSATOR_MODIFICATION)
                .modifications(modifications)
                .stashed(false)
                .date(Instant.now())
                .build();
    }

    public static ModificationInfos buildTabularLoadModifications() {
        List<ModificationInfos> modifications = List.of(
                LoadModificationInfos.builder().equipmentId("v1load").q0(new AttributeModification<>(300., OperationType.SET)).date(Instant.now()).build(),
                LoadModificationInfos.builder().equipmentId("v2load").q0(new AttributeModification<>(300., OperationType.SET)).date(Instant.now()).build(),
                LoadModificationInfos.builder().equipmentId("v3load").q0(new AttributeModification<>(300., OperationType.SET)).date(Instant.now()).build()
        );
        return TabularModificationInfos.builder()
                .modificationType(ModificationType.LOAD_MODIFICATION)
                .modifications(modifications)
                .stashed(false)
                .date(Instant.now())
                .build();
    }

    public static ModificationInfos buildTabularVoltageLevelModifications() {
        List<ModificationInfos> modifications = List.of(
                VoltageLevelModificationInfos.builder().equipmentId("v1").nominalV(new AttributeModification<>(300., OperationType.SET)).highVoltageLimit(new AttributeModification<>(400.,
                        OperationType.SET)).lowVoltageLimit(new AttributeModification<>(299., OperationType.SET)).date(Instant.now()).build(),
                VoltageLevelModificationInfos.builder().equipmentId("v2").nominalV(new AttributeModification<>(300., OperationType.SET)).highVoltageLimit(new AttributeModification<>(400.,
                        OperationType.SET)).lowVoltageLimit(new AttributeModification<>(299., OperationType.SET)).date(Instant.now()).build()
        );
        return TabularModificationInfos.builder()
                .modificationType(ModificationType.VOLTAGE_LEVEL_MODIFICATION)
                .modifications(modifications)
                .stashed(false)
                .date(Instant.now())
                .build();
    }

    public static ModificationInfos buildTabularTwoWindingsTransformerModifications() {
        List<ModificationInfos> modifications = List.of(
                buildOneModification("trf1", 0.0),
                buildOneModification("trf2", 1.0),
                buildOneModification("unknownTwt", 1.0)
        );
        return TabularModificationInfos.builder()
                .modificationType(ModificationType.TWO_WINDINGS_TRANSFORMER_MODIFICATION)
                .modifications(modifications)
                .stashed(false)
                .date(Instant.now())
                .build();
    }

    public static ModificationInfos buildTabularBatteryModifications() {
        List<ModificationInfos> modifications = List.of(
                BatteryModificationInfos.builder().equipmentId("v1Battery").maxP(new AttributeModification<>(50., OperationType.SET)).date(Instant.now()).build(),
                BatteryModificationInfos.builder().equipmentId("v2Battery").minP(new AttributeModification<>(5., OperationType.SET)).date(Instant.now()).build(),
                BatteryModificationInfos.builder().equipmentId("v3Battery").targetP(new AttributeModification<>(5., OperationType.SET)).date(Instant.now()).build(),
                BatteryModificationInfos.builder().equipmentId("unknownBattery").targetQ(new AttributeModification<>(500., OperationType.SET)).date(Instant.now()).build()
        );
        return TabularModificationInfos.builder()
                .modificationType(ModificationType.BATTERY_MODIFICATION)
                .modifications(modifications)
                .csvFilename("batteries.csv")
                .stashed(false)
                .date(Instant.now())
                .build();
    }

    public static TwoWindingsTransformerCreationInfos buildTwoWindingsTransformerCreationNodeBreaker() {
        return buildTwoWindingsTransformerCreationNodeBreaker(null, null);
    }

    public static TwoWindingsTransformerCreationInfos buildTwoWindingsTransformerCreationNodeBreaker(String selectedLimitGroups1, String selectedLimitGroups2) {
        return TwoWindingsTransformerCreationInfos.builder()
                .stashed(false)
                .equipmentId("new2wt")
                .equipmentName("new2wt")
                .r(1.)
                .x(2.)
                .g(3.)
                .b(4.)
                .ratedU1(5.)
                .ratedU2(6.)
                .ratedS(1.)
                .voltageLevelId1("v1")
                .busOrBusbarSectionId1("1.1")
                .connected1(true)
                .voltageLevelId2("v2")
                .busOrBusbarSectionId2("1A")
                .connected2(true)
                .operationalLimitsGroups(
                    List.of(
                        OperationalLimitsGroupInfos.builder()
                            .id("group1")
                            .currentLimits(
                                    CurrentLimitsInfos.builder().permanentLimit(3.).temporaryLimits(List.of(CurrentTemporaryLimitCreationInfos.builder().name("IT5").acceptableDuration(
                                            2147483647).value(671.).build())).build()
                            ).applicability(Applicability.SIDE1).limitsProperties(List.of()).build(),
                        OperationalLimitsGroupInfos.builder()
                                .id("group2")
                            .currentLimits(
                                CurrentLimitsInfos.builder().permanentLimit(2.).temporaryLimits(List.of(CurrentTemporaryLimitCreationInfos.builder().name("IT10").acceptableDuration(683647).value(
                                        791.).build())).build()
                            ).applicability(Applicability.SIDE2).limitsProperties(List.of()).build()
                    )
                )
                .connectionName1("cn201")
                .connectionDirection1(ConnectablePosition.Direction.TOP)
                .connected1(true)
                .connectionName2("cn202")
                .connectionDirection2(ConnectablePosition.Direction.TOP)
                .connected2(true)
                .phaseTapChanger(PhaseTapChangerCreationInfos.builder()
                        .lowTapPosition(1)
                        .tapPosition(2)
                        .terminalRefConnectableId("v1load")
                        .terminalRefConnectableVlId("v1")
                        .regulating(false)
                        .terminalRefConnectableType("LOAD")
                        .regulationMode(PhaseTapChanger.RegulationMode.CURRENT_LIMITER)
                        .steps(List.of(TapChangerStepCreationInfos.builder()
                                        .index(1)
                                        .rho(1)
                                        .r(0)
                                        .x(0)
                                        .g(0)
                                        .b(0)
                                        .alpha(0)
                                        .build(),
                                TapChangerStepCreationInfos.builder()
                                        .index(2)
                                        .rho(1)
                                        .r(0)
                                        .x(0)
                                        .g(0)
                                        .b(0)
                                        .alpha(0.)
                                        .build(),
                                TapChangerStepCreationInfos.builder()
                                        .index(3)
                                        .rho(1)
                                        .r(0)
                                        .x(0)
                                        .g(0)
                                        .b(0)
                                        .alpha(0.)
                                        .build()
                        )).build())
                .ratioTapChanger(RatioTapChangerCreationInfos.builder()
                        .lowTapPosition(5)
                        .tapPosition(6)
                        .regulating(true)
                        .targetDeadband(1.)
                        .terminalRefConnectableId("v2load")
                        .terminalRefConnectableVlId("v2")
                        .terminalRefConnectableType("LOAD")
                        .loadTapChangingCapabilities(true)
                        .targetV(5.)
                        .steps(List.of(TapChangerStepCreationInfos.builder()
                                        .index(5)
                                        .rho(1)
                                        .r(0)
                                        .x(0)
                                        .g(0)
                                        .b(0)
                                        .build(),
                                TapChangerStepCreationInfos.builder()
                                        .index(6)
                                        .rho(1)
                                        .r(0)
                                        .x(0)
                                        .g(0)
                                        .b(0)
                                        .build(),
                                TapChangerStepCreationInfos.builder()
                                        .index(7)
                                        .rho(1)
                                        .r(0)
                                        .x(0)
                                        .g(0)
                                        .b(0)
                                        .build(),
                                TapChangerStepCreationInfos.builder()
                                        .index(8)
                                        .rho(1)
                                        .r(0)
                                        .x(0)
                                        .g(0)
                                        .b(0)
                                        .build()
                        ))
                        .build())
            .selectedOperationalLimitsGroupId1(selectedLimitGroups1)
            .selectedOperationalLimitsGroupId1(selectedLimitGroups2)
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
                .build();
    }

    public static ConverterStationCreationInfos buildConverterStationCreationWithMinMaxReactiveLimits() {
        return ConverterStationCreationInfos.builder()
                .equipmentId("stationId2")
                .equipmentName("station2")
                .voltageRegulationOn(false)
                .reactivePowerSetpoint(23.)
                .reactiveCapabilityCurve(false)
                .maxQ(66.)
                .lossFactor(4F)
                .minQ(55.)
                .voltageSetpoint(34.)
                .voltageLevelId("v2")
                .busOrBusbarSectionId("1B")
                .connectionName("top")
                .connectionDirection(ConnectablePosition.Direction.TOP)
                .reactiveCapabilityCurve(false)
                .build();
    }

    public static ConverterStationCreationInfos buildConverterStationCreationWithReactiveCapabilityCurve() {
        var point1 = ReactiveCapabilityCurvePointsInfos.builder()
                .p(0.4)
                .maxQ(3.)
                .minQ(0.)
                .build();
        var point2 = ReactiveCapabilityCurvePointsInfos.builder()
                .p(0.6)
                .maxQ(2.)
                .minQ(1.1)
                .build();

        return ConverterStationCreationInfos.builder()
                .equipmentId("stationId1")
                .equipmentName("station1")
                .voltageRegulationOn(true)
                .voltageSetpoint(66.)
                .reactivePowerSetpoint(44.)
                .lossFactor(40F)
                .reactiveCapabilityCurve(true)
                .reactiveCapabilityCurvePoints(List.of(point1, point2))
                .voltageLevelId("v1")
                .busOrBusbarSectionId("1.1")
                .connectionName("top")
                .connectionDirection(ConnectablePosition.Direction.TOP)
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

    private static TwoWindingsTransformerModificationInfos buildOneModification(String equipmentId, Double seriesResistance) {
        return TwoWindingsTransformerModificationInfos.builder().equipmentId(equipmentId)
                .r(new AttributeModification<>(seriesResistance, OperationType.SET))
                .date(Instant.now())
                .build();
    }
}
