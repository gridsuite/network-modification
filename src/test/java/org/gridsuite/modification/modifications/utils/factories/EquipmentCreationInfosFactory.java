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
import org.gridsuite.modification.dto.OperationalLimitsGroupInfos.Applicability;
import org.gridsuite.modification.utils.ModificationCreation;

import java.time.Instant;
import java.time.temporal.ChronoUnit;
import java.util.*;

import static org.gridsuite.modification.modifications.utils.factories.FactoriesConstants.*;

/**
 * @author Bassel El Cheikh <bassel.el-cheikh_externe at rte-france.com>
 */
public final class EquipmentCreationInfosFactory {

    private EquipmentCreationInfosFactory() {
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
                .regulationMode(RegulationMode.VOLTAGE)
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
                .regulationMode(RegulationMode.VOLTAGE)
                .voltageSetpoint(120.0)
                .reactivePowerSetpoint(300.0)
                .voltageRegulationType(VoltageRegulationType.LOCAL)
                .standbyAutomatonOn(false)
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

    public static CreateVoltageLevelTopologyInfos buildCreateVoltageLevelTopology() {
        return CreateVoltageLevelTopologyInfos.builder()
                .stashed(false)
                .voltageLevelId("v1")
                .sectionCount(3)
                .switchKinds(List.of(SwitchKind.BREAKER, SwitchKind.DISCONNECTOR))
                .build();
    }

    public static ModificationInfos buildVoltageLevelCreation() {
        VoltageLevelCreationInfos voltageLevelInfos = ModificationCreation.getCreationVoltageLevel("s2", "vlId", "vlName");
        voltageLevelInfos.setProperties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()));
        return voltageLevelInfos;
    }
}
