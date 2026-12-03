package org.gridsuite.modification.modifications.utils.factories;

import com.powsybl.iidm.network.EnergySource;
import com.powsybl.iidm.network.LoadType;
import com.powsybl.iidm.network.extensions.ConnectablePosition;
import org.gridsuite.modification.ModificationType;
import org.gridsuite.modification.dto.*;
import org.gridsuite.modification.dto.tabular.TabularCreationInfos;

import java.time.Instant;
import java.util.List;

public final class TabularModificationInfosFactory {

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
}
