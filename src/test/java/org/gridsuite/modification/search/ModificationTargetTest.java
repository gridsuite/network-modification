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
import org.gridsuite.modification.dto.*;
import org.gridsuite.modification.dto.byfilter.assignment.DoubleAssignmentInfos;
import org.gridsuite.modification.dto.byfilter.formula.FormulaInfos;
import org.gridsuite.modification.dto.tabular.TabularModificationInfos;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.Set;
import java.util.UUID;

import static org.gridsuite.modification.search.ModificationTarget.NOT_EVALUABLE;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests the targets of the modifications.
 *
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
class ModificationTargetTest {

    private static ModificationTarget equipment(String id, IdentifiableType type, String... attributes) {
        return new ModificationTarget.Equipment(id, type, Set.of(attributes));
    }

    private static ModificationTarget filter(UUID filterId, IdentifiableType type, String... attributes) {
        return new ModificationTarget.Filter(filterId, type, Set.of(attributes));
    }

    private static FilterInfos filterInfos(UUID id) {
        return FilterInfos.builder().id(id).build();
    }

    @Test
    void testEquipmentModifications() {
        assertEquals(List.of(equipment("L1", IdentifiableType.LINE)),
            LineModificationInfos.builder().equipmentId("L1").build().getTargetsStream().toList());
        assertEquals(List.of(equipment("B1", null, "operatingStatus")),
            OperatingStatusModificationInfos.builder().equipmentId("B1").build().getTargetsStream().toList());
        assertEquals(List.of(equipment("SW1", IdentifiableType.SWITCH, "open")),
            EquipmentAttributeModificationInfos.builder().equipmentId("SW1").equipmentType(IdentifiableType.SWITCH)
                .equipmentAttributeName("open").equipmentAttributeValue(true).build().getTargetsStream().toList());
        assertEquals(List.of(NOT_EVALUABLE), new LineModificationInfos().getTargetsStream().toList());
    }

    @Test
    void testModifiedAttributes() {
        LineModificationInfos lineModification = LineModificationInfos.builder().equipmentId("L1")
            .r(new AttributeModification<>(1., OperationType.SET))
            .x(new AttributeModification<>(null, OperationType.UNSET))
            .b1(null)
            .enableOLGModification(true)
            .operationalLimitsGroups(List.of(OperationalLimitsGroupModificationInfos.builder().id("WINTER").build()))
            .properties(List.of())
            .build();
        assertEquals(List.of(equipment("L1", IdentifiableType.LINE, "r", "x", "operationalLimitsGroups")),
            lineModification.getTargetsStream().toList());

        TwoWindingsTransformerModificationInfos transformerModification = TwoWindingsTransformerModificationInfos.builder().equipmentId("T1")
            .ratedU1(new AttributeModification<>(400., OperationType.SET))
            .ratioTapChanger(RatioTapChangerModificationInfos.builder()
                .targetV(new AttributeModification<>(225., OperationType.SET))
                .steps(List.of(TapChangerStepCreationInfos.builder().index(0).rho(1).build()))
                .build())
            .phaseTapChanger(new PhaseTapChangerModificationInfos())
            .build();
        assertEquals(List.of(equipment("T1", IdentifiableType.TWO_WINDINGS_TRANSFORMER, "ratedU1", "ratioTapChanger.targetV", "ratioTapChanger.steps")),
            transformerModification.getTargetsStream().toList());

        assertEquals(List.of(equipment("HVDC1", IdentifiableType.HVDC_LINE, "maxP"), equipment("CS1", IdentifiableType.HVDC_CONVERTER_STATION, "voltageSetpoint")),
            VscModificationInfos.builder().equipmentId("HVDC1")
                .maxP(new AttributeModification<>(1000., OperationType.SET))
                .converterStation1(ConverterStationModificationInfos.builder().equipmentId("CS1")
                    .voltageSetpoint(new AttributeModification<>(400., OperationType.SET)).build())
                .build().getTargetsStream().toList());
    }

    @Test
    void testNestedModifications() {
        assertEquals(List.of(equipment("VL1", IdentifiableType.VOLTAGE_LEVEL), equipment("S1", IdentifiableType.SUBSTATION)),
            VoltageLevelCreationInfos.builder().equipmentId("VL1")
                .substationCreation(SubstationCreationInfos.builder().equipmentId("S1").build())
                .build().getTargetsStream().toList());
        assertEquals(List.of(equipment("VL1", IdentifiableType.VOLTAGE_LEVEL), equipment("SW1", IdentifiableType.SWITCH, "open")),
            VoltageLevelTopologyModificationInfos.builder().equipmentId("VL1")
                .equipmentAttributeModificationList(List.of(EquipmentAttributeModificationInfos.builder().equipmentId("SW1")
                    .equipmentType(IdentifiableType.SWITCH).equipmentAttributeName("open").equipmentAttributeValue(true).build()))
                .build().getTargetsStream().toList());
    }

    @Test
    void testCreationsAndDeletions() {
        assertEquals(List.of(equipment("G1", IdentifiableType.GENERATOR)),
            GeneratorCreationInfos.builder().equipmentId("G1").targetP(100.).build().getTargetsStream().toList());
        assertEquals(List.of(equipment("L1", IdentifiableType.LINE)),
            EquipmentDeletionInfos.builder().equipmentId("L1").equipmentType(IdentifiableType.LINE).build().getTargetsStream().toList());
    }

    @Test
    void testModificationsHoldingModifications() {
        TabularModificationInfos tabular = TabularModificationInfos.builder()
            .modificationType(ModificationType.LINE_MODIFICATION)
            .modifications(List.of(LineModificationInfos.builder().equipmentId("L1").build(), LineModificationInfos.builder().equipmentId("L2").build()))
            .build();
        assertEquals(List.of(equipment("L1", IdentifiableType.LINE), equipment("L2", IdentifiableType.LINE)), tabular.getTargetsStream().toList());

        CompositeModificationInfos composite = CompositeModificationInfos.builder().modificationsInfos(List.of(
                LoadModificationInfos.builder().equipmentId("LD1").build(),
                LoadModificationInfos.builder().equipmentId("LD2").stashed(true).build(),
                CompositeModificationInfos.builder().modificationsInfos(List.of(tabular)).build()))
            .build();
        assertEquals(List.of(equipment("LD1", IdentifiableType.LOAD), equipment("L1", IdentifiableType.LINE), equipment("L2", IdentifiableType.LINE)),
            composite.getTargetsStream().toList());
    }

    @Test
    void testModificationsByFilter() {
        UUID filter1 = UUID.randomUUID();
        UUID filter2 = UUID.randomUUID();
        assertEquals(List.of(filter(filter1, IdentifiableType.GENERATOR, "targetP"), filter(filter2, IdentifiableType.GENERATOR, "targetP")),
            ModificationByAssignmentInfos.builder().equipmentType(IdentifiableType.GENERATOR)
                .assignmentInfosList(List.of(DoubleAssignmentInfos.builder().editedField("ACTIVE_POWER_SET_POINT")
                    .filters(List.of(filterInfos(filter1), filterInfos(filter2))).build()))
                .build().getTargetsStream().toList());
        assertEquals(List.of(filter(filter1, IdentifiableType.LOAD, "p0")),
            ByFormulaModificationInfos.builder().identifiableType(IdentifiableType.LOAD)
                .formulaInfosList(List.of(FormulaInfos.builder().editedField("ACTIVE_POWER_SET_POINT").filters(List.of(filterInfos(filter1))).build()))
                .build().getTargetsStream().toList());
    }

    @Test
    void testAttributeNames() {
        assertEquals(Set.of("targetP"), AttributeNames.ofEditedField(IdentifiableType.GENERATOR, "ACTIVE_POWER_SET_POINT"));
        assertEquals(Set.of("p0"), AttributeNames.ofEditedField(IdentifiableType.LOAD, "ACTIVE_POWER_SET_POINT"));
        assertEquals(Set.of("ratioTapChanger.targetV"), AttributeNames.ofEditedField(IdentifiableType.TWO_WINDINGS_TRANSFORMER, "TARGET_V"));
        assertEquals(Set.of("properties"), AttributeNames.ofEditedField(IdentifiableType.LINE, "FREE_PROPERTIES"));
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
        assertEquals(List.of(NOT_EVALUABLE), GenerationDispatchInfos.builder().build().getTargetsStream().toList());
        assertEquals(List.of(NOT_EVALUABLE), LineSplitWithVoltageLevelInfos.builder().lineToSplitId("L1").build().getTargetsStream().toList());
    }

    @Test
    void testTargetsAreNotSerialized() throws Exception {
        String json = new ObjectMapper().findAndRegisterModules()
            .writeValueAsString(LineModificationInfos.builder().equipmentId("L1").build());
        assertFalse(json.contains("targets"), json);
        assertFalse(json.contains("targetedEquipmentType"), json);
    }
}
