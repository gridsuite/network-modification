/**
 * Copyright (c) 2026, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.modifications.utils.factories;

import com.powsybl.iidm.network.Country;
import com.powsybl.iidm.network.EnergySource;
import com.powsybl.iidm.network.LoadType;
import com.powsybl.iidm.network.extensions.ConnectablePosition;
import org.gridsuite.modification.ModificationType;
import org.gridsuite.modification.dto.*;
import org.gridsuite.modification.dto.OperationalLimitsGroupInfos;
import org.gridsuite.modification.dto.tabular.LimitSetsTabularModificationInfos;
import org.gridsuite.modification.dto.tabular.TabularCreationInfos;
import org.gridsuite.modification.dto.tabular.TabularModificationInfos;

import java.time.Instant;
import java.util.List;

import static org.gridsuite.modification.dto.AttributeModification.toAttributeModification;

/**
 * @author Bassel El Cheikh <bassel.el-cheikh_externe at rte-france.com>
 */
public final class TabularModificationInfosFactory {

    private TabularModificationInfosFactory() {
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
                        .minQ(0.).maxQ(20.)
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
                        .minQ(0.).maxQ(20.)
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
                        .minQ(0.).maxQ(20.)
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
                        .minQ(0.).maxQ(20.)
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

    private static TwoWindingsTransformerModificationInfos buildOneModification(String equipmentId, Double seriesResistance) {
        return TwoWindingsTransformerModificationInfos.builder().equipmentId(equipmentId)
                .r(new AttributeModification<>(seriesResistance, OperationType.SET))
                .date(Instant.now())
                .build();
    }
}
