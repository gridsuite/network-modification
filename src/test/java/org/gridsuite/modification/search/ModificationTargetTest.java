/*
 * Copyright (c) 2026, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.search;

import com.fasterxml.jackson.databind.ObjectMapper;
import com.powsybl.iidm.network.IdentifiableType;
import org.gridsuite.modification.ModificationType;
import org.gridsuite.modification.ReactiveVariationMode;
import org.gridsuite.modification.dto.*;
import org.gridsuite.modification.dto.byfilter.assignment.DoubleAssignmentInfos;
import org.gridsuite.modification.dto.byfilter.formula.FormulaInfos;
import org.gridsuite.modification.dto.tabular.TabularModificationInfos;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.Set;
import java.util.UUID;

import static org.gridsuite.modification.search.ModificationTarget.NOT_EVALUABLE;
import static org.gridsuite.modification.search.ModificationTarget.equipment;
import static org.gridsuite.modification.search.ModificationTarget.filter;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * What modifications declare they act on, read from their content.
 *
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
class ModificationTargetTest {

    private static FilterInfos filterInfos(UUID id) {
        return FilterInfos.builder().id(id).build();
    }

    @Test
    void testEquipmentModifications() {
        assertEquals(List.of(equipment("L1", IdentifiableType.LINE)),
            LineModificationInfos.builder().equipmentId("L1").build().getTargetsStream().toList());
        // the type of the equipment is not known
        assertEquals(List.of(equipment("B1", null, Set.of("operatingStatus"))),
            OperatingStatusModificationInfos.builder().equipmentId("B1").build().getTargetsStream().toList());
        assertEquals(List.of(equipment("SW1", IdentifiableType.SWITCH)),
            EquipmentAttributeModificationInfos.builder().equipmentId("SW1").equipmentType(IdentifiableType.SWITCH).build().getTargetsStream().toList());
    }

    @Test
    void testEquipmentsHeldByAModification() {
        assertEquals(List.of(equipment("VL1", IdentifiableType.VOLTAGE_LEVEL), equipment("S1", IdentifiableType.SUBSTATION)),
            VoltageLevelCreationInfos.builder().equipmentId("VL1")
                .substationCreation(SubstationCreationInfos.builder().equipmentId("S1").build())
                .build().getTargetsStream().toList());

        assertEquals(List.of(equipment("VL1", IdentifiableType.VOLTAGE_LEVEL), equipment("SW1", IdentifiableType.SWITCH)),
            VoltageLevelTopologyModificationInfos.builder().equipmentId("VL1")
                .equipmentAttributeModificationList(List.of(EquipmentAttributeModificationInfos.builder().equipmentId("SW1").equipmentType(IdentifiableType.SWITCH).build()))
                .build().getTargetsStream().toList());

        assertEquals(List.of(equipment("HVDC1", IdentifiableType.HVDC_LINE), equipment("CS1", IdentifiableType.HVDC_CONVERTER_STATION),
                equipment("CS2", IdentifiableType.HVDC_CONVERTER_STATION)),
            VscModificationInfos.builder().equipmentId("HVDC1")
                .converterStation1(ConverterStationModificationInfos.builder().equipmentId("CS1").build())
                .converterStation2(ConverterStationModificationInfos.builder().equipmentId("CS2").build())
                .build().getTargetsStream().toList());

        // only the shunt compensators selected to be deleted with the converter station
        HvdcLccDeletionInfos hvdcLccDeletionInfos = new HvdcLccDeletionInfos();
        hvdcLccDeletionInfos.setMcsOnSide1(List.of(new HvdcLccDeletionInfos.ShuntCompensatorInfos("MCS1", true), new HvdcLccDeletionInfos.ShuntCompensatorInfos("MCS2", false)));
        assertEquals(List.of(equipment("LCC1", IdentifiableType.HVDC_CONVERTER_STATION), equipment("MCS1", IdentifiableType.SHUNT_COMPENSATOR)),
            EquipmentDeletionInfos.builder().equipmentId("LCC1").equipmentType(IdentifiableType.HVDC_CONVERTER_STATION)
                .equipmentInfos(hvdcLccDeletionInfos)
                .build().getTargetsStream().toList());

        assertEquals(List.of(equipment("L1", IdentifiableType.LINE), equipment("L1_1", IdentifiableType.LINE), equipment("L1_2", IdentifiableType.LINE),
                equipment("VL_NEW", IdentifiableType.VOLTAGE_LEVEL)),
            LineSplitWithVoltageLevelInfos.builder().lineToSplitId("L1").newLine1Id("L1_1").newLine2Id("L1_2")
                .mayNewVoltageLevelInfos(VoltageLevelCreationInfos.builder().equipmentId("VL_NEW").build())
                .existingVoltageLevelId(null)
                .build().getTargetsStream().toList());

        assertEquals(List.of(equipment("G1", IdentifiableType.GENERATOR), equipment("T1", null), equipment("SH1", IdentifiableType.SHUNT_COMPENSATOR)),
            VoltageInitModificationInfos.builder()
                .generators(List.of(VoltageInitGeneratorModificationInfos.builder().generatorId("G1").build()))
                .transformers(List.of(VoltageInitTransformerModificationInfos.builder().transformerId("T1").build()))
                .shuntCompensators(List.of(VoltageInitShuntCompensatorModificationInfos.builder().shuntCompensatorId("SH1").build()))
                .build().getTargetsStream().toList());
    }

    @Test
    void testModificationsHoldingModifications() {
        TabularModificationInfos tabular = TabularModificationInfos.builder()
            .modificationType(ModificationType.LINE_MODIFICATION)
            .modifications(List.of(LineModificationInfos.builder().equipmentId("L1").build(), LineModificationInfos.builder().equipmentId("L2").build()))
            .build();
        assertEquals(List.of(equipment("L1", IdentifiableType.LINE), equipment("L2", IdentifiableType.LINE)), tabular.getTargetsStream().toList());

        // a stashed modification is out of the composite content, a nested composite is not
        CompositeModificationInfos composite = CompositeModificationInfos.builder().modificationsInfos(List.of(
                LoadModificationInfos.builder().equipmentId("LD1").build(),
                LoadModificationInfos.builder().equipmentId("LD2").stashed(true).build(),
                CompositeModificationInfos.builder().modificationsInfos(List.of(tabular)).build()))
            .build();
        assertEquals(List.of(equipment("LD1", IdentifiableType.LOAD), equipment("L1", IdentifiableType.LINE), equipment("L2", IdentifiableType.LINE)),
            composite.getTargetsStream().toList());

        assertEquals(List.of(equipment("LD1", IdentifiableType.LOAD)),
            ModificationReferenceInfos.builder().referencedInfos(LoadModificationInfos.builder().equipmentId("LD1").build()).build().getTargetsStream().toList());
        // without its content
        assertEquals(List.of(NOT_EVALUABLE), ModificationReferenceInfos.builder().build().getTargetsStream().toList());
    }

    @Test
    void testModificationsByFilter() {
        UUID filter1 = UUID.randomUUID();
        UUID filter2 = UUID.randomUUID();
        // the reactive power of the loads changes, unless it is kept
        assertEquals(List.of(filter(filter1, IdentifiableType.LOAD, Set.of("p0", "q0")), filter(filter2, IdentifiableType.LOAD, Set.of("p0", "q0"))),
            LoadScalingInfos.builder().variations(List.of(
                    ScalingVariationInfos.builder().filters(List.of(filterInfos(filter1), filterInfos(filter2))).build()))
                .build().getTargetsStream().toList());
        assertEquals(List.of(filter(filter1, IdentifiableType.GENERATOR, Set.of("targetP"))),
            GeneratorScalingInfos.builder().variations(List.of(ScalingVariationInfos.builder().filters(List.of(filterInfos(filter1))).build()))
                .build().getTargetsStream().toList());
        assertEquals(List.of(filter(filter1, IdentifiableType.LINE)),
            ByFilterDeletionInfos.builder().equipmentType(IdentifiableType.LINE).filters(List.of(filterInfos(filter1))).build().getTargetsStream().toList());
        assertEquals(List.of(filter(filter1, IdentifiableType.BATTERY)),
            ByFormulaModificationInfos.builder().identifiableType(IdentifiableType.BATTERY)
                .formulaInfosList(List.of(FormulaInfos.builder().filters(List.of(filterInfos(filter1))).build()))
                .build().getTargetsStream().toList());
        assertEquals(List.of(filter(filter2, IdentifiableType.GENERATOR)),
            ModificationByAssignmentInfos.builder().equipmentType(IdentifiableType.GENERATOR)
                .assignmentInfosList(List.of(DoubleAssignmentInfos.builder().filters(List.of(filterInfos(filter2))).build()))
                .build().getTargetsStream().toList());
        // every generator, whatever its filters
        assertEquals(List.of(new ModificationTarget.EquipmentType(IdentifiableType.GENERATOR, Set.of("targetP"))),
            GenerationDispatchInfos.builder().generatorsWithoutOutage(List.of(filterInfos(filter1))).build().getTargetsStream().toList());
    }

    @Test
    void testModifiedAttributes() {
        // the set attribute modifications, the non empty collections, the fields of the nested objects; not the flags
        LineModificationInfos lineModification = LineModificationInfos.builder().equipmentId("L1")
            .r(new AttributeModification<>(1., OperationType.SET))
            .x(new AttributeModification<>(null, OperationType.UNSET))
            .b1(null)
            .enableOLGModification(true)
            .operationalLimitsGroups(List.of(OperationalLimitsGroupModificationInfos.builder().id("WINTER").build()))
            .properties(List.of())
            .build();
        assertEquals(List.of(equipment("L1", IdentifiableType.LINE, Set.of("r", "x", "operationalLimitsGroups"))),
            lineModification.getTargetsStream().toList());

        TwoWindingsTransformerModificationInfos transformerModification = TwoWindingsTransformerModificationInfos.builder().equipmentId("T1")
            .ratedU1(new AttributeModification<>(400., OperationType.SET))
            .ratioTapChanger(RatioTapChangerModificationInfos.builder()
                .targetV(new AttributeModification<>(225., OperationType.SET))
                .steps(List.of(TapChangerStepCreationInfos.builder().index(0).rho(1).build()))
                .build())
            .phaseTapChanger(new PhaseTapChangerModificationInfos())
            .build();
        assertEquals(List.of(equipment("T1", IdentifiableType.TWO_WINDINGS_TRANSFORMER, Set.of("ratedU1", "ratioTapChanger.targetV", "ratioTapChanger.steps"))),
            transformerModification.getTargetsStream().toList());

        // the converter stations of a HVDC are targets of their own
        assertEquals(List.of(equipment("HVDC1", IdentifiableType.HVDC_LINE, Set.of("maxP")),
                equipment("CS1", IdentifiableType.HVDC_CONVERTER_STATION, Set.of("voltageSetpoint"))),
            VscModificationInfos.builder().equipmentId("HVDC1")
                .maxP(new AttributeModification<>(1000., OperationType.SET))
                .converterStation1(ConverterStationModificationInfos.builder().equipmentId("CS1")
                    .voltageSetpoint(new AttributeModification<>(400., OperationType.SET)).build())
                .build().getTargetsStream().toList());

        // a creation or a deletion acts on the whole equipment
        assertEquals(List.of(equipment("G1", IdentifiableType.GENERATOR)),
            GeneratorCreationInfos.builder().equipmentId("G1").targetP(100.).build().getTargetsStream().toList());
        assertEquals(List.of(equipment("SW1", IdentifiableType.SWITCH, Set.of("open"))),
            EquipmentAttributeModificationInfos.builder().equipmentId("SW1").equipmentType(IdentifiableType.SWITCH)
                .equipmentAttributeName("open").equipmentAttributeValue(true).build().getTargetsStream().toList());

        assertEquals(List.of(equipment("G1", IdentifiableType.GENERATOR, Set.of("targetV")),
                equipment("T1", null, Set.of("ratioTapChanger.tapPosition"))),
            VoltageInitModificationInfos.builder()
                .generators(List.of(VoltageInitGeneratorModificationInfos.builder().generatorId("G1").targetV(400.).build()))
                .transformers(List.of(VoltageInitTransformerModificationInfos.builder().transformerId("T1").ratioTapChangerPosition(3).build()))
                .build().getTargetsStream().toList());
    }

    @Test
    void testAttributesEditedByFilter() {
        UUID filterId = UUID.randomUUID();
        // the field edited by a modification by filter, translated for the equipment type
        assertEquals(List.of(filter(filterId, IdentifiableType.GENERATOR, Set.of("targetP"))),
            ModificationByAssignmentInfos.builder().equipmentType(IdentifiableType.GENERATOR)
                .assignmentInfosList(List.of(DoubleAssignmentInfos.builder().editedField("ACTIVE_POWER_SET_POINT").filters(List.of(filterInfos(filterId))).build()))
                .build().getTargetsStream().toList());
        assertEquals(List.of(filter(filterId, IdentifiableType.LOAD, Set.of("p0"))),
            ByFormulaModificationInfos.builder().identifiableType(IdentifiableType.LOAD)
                .formulaInfosList(List.of(FormulaInfos.builder().editedField("ACTIVE_POWER_SET_POINT").filters(List.of(filterInfos(filterId))).build()))
                .build().getTargetsStream().toList());
        assertEquals(List.of(filter(filterId, IdentifiableType.LOAD, Set.of("p0"))),
            LoadScalingInfos.builder().variations(List.of(ScalingVariationInfos.builder().reactiveVariationMode(ReactiveVariationMode.CONSTANT_Q)
                    .filters(List.of(filterInfos(filterId))).build()))
                .build().getTargetsStream().toList());
    }

    @Test
    void testAttributeNames() {
        // the field edited by a modification by filter, translated for the equipment type
        assertEquals(Set.of("targetP"), AttributeNames.ofEditedField(IdentifiableType.GENERATOR, "ACTIVE_POWER_SET_POINT"));
        assertEquals(Set.of("p0"), AttributeNames.ofEditedField(IdentifiableType.LOAD, "ACTIVE_POWER_SET_POINT"));
        assertEquals(Set.of("ratioTapChanger.targetV"), AttributeNames.ofEditedField(IdentifiableType.TWO_WINDINGS_TRANSFORMER, "TARGET_V"));
        assertEquals(Set.of("properties"), AttributeNames.ofEditedField(IdentifiableType.LINE, "FREE_PROPERTIES"));
        // an unknown field stays as it is, no field gives no attribute
        assertEquals(Set.of("UNKNOWN"), AttributeNames.ofEditedField(IdentifiableType.GENERATOR, "UNKNOWN"));
        assertEquals(Set.of(), AttributeNames.ofEditedField(IdentifiableType.GENERATOR, null));

        assertTrue(AttributeNames.matches("ratioTapChanger.targetV", Set.of("ratioTapChanger")));
        assertTrue(AttributeNames.matches("ratioTapChanger.targetV", Set.of("ratioTapChanger.targetV")));
        assertFalse(AttributeNames.matches("ratioTapChanger.targetV", Set.of("targetV")));
        assertFalse(AttributeNames.matches("ratioTapChangerX", Set.of("ratioTapChanger")));
    }

    @Test
    void testNotEvaluableModifications() {
        assertEquals(List.of(NOT_EVALUABLE), GroovyScriptInfos.builder().script("network.getLine('L1')").build().getTargetsStream().toList());
        assertEquals(List.of(NOT_EVALUABLE), NetworkReductionInfos.builder().filters(List.of()).build().getTargetsStream().toList());
    }

    @Test
    void testTargetsAreNotSerialized() throws Exception {
        String json = new ObjectMapper().findAndRegisterModules()
            .writeValueAsString(LineModificationInfos.builder().equipmentId("L1").build());
        assertFalse(json.contains("targets"), json);
        assertFalse(json.contains("targetedEquipmentType"), json);
    }
}
