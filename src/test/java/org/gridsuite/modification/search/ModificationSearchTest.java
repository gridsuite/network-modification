/*
 * Copyright (c) 2026, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.search;

import com.powsybl.iidm.network.IdentifiableType;
import org.gridsuite.filter.ExpertFilter;
import org.gridsuite.filter.IdentifierListFilter;
import org.gridsuite.filter.rule.StringExpertRule;
import org.gridsuite.filter.utils.EquipmentType;
import org.gridsuite.filter.utils.expertfilter.FieldType;
import org.gridsuite.filter.utils.expertfilter.OperatorType;
import org.gridsuite.modification.ModificationType;
import org.gridsuite.modification.context.FilterLoader;
import org.gridsuite.modification.dto.*;
import org.gridsuite.modification.dto.byfilter.assignment.DoubleAssignmentInfos;
import org.gridsuite.modification.dto.tabular.TabularModificationInfos;
import org.junit.jupiter.api.Test;

import java.util.*;
import java.util.stream.IntStream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Searching modifications matching criteria, from their content only.
 *
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
class ModificationSearchTest {

    private static final UUID ID_LIST_FILTER = UUID.randomUUID();
    private static final UUID CRITERIA_FILTER = UUID.randomUUID();
    private static final UUID MISSING_FILTER = UUID.randomUUID();

    private static <T extends ModificationInfos> T withUuid(T modification) {
        modification.setUuid(UUID.randomUUID());
        return modification;
    }

    private static ModificationInfos lineModification(String id) {
        return withUuid(LineModificationInfos.builder().equipmentId(id).build());
    }

    private static ModificationInfos generatorAssignment(UUID filterId) {
        return withUuid(ModificationByAssignmentInfos.builder().equipmentType(IdentifiableType.GENERATOR)
            .assignmentInfosList(List.of(DoubleAssignmentInfos.builder().filters(List.of(FilterInfos.builder().id(filterId).build())).build()))
            .build());
    }

    /**
     * A filter loader serving a filter listing ids and a filter on criteria, counting its calls
     */
    private static final class TestFilterLoader implements FilterLoader {
        private final List<List<UUID>> calls = new ArrayList<>();

        @Override
        public Map<UUID, org.gridsuite.filter.Filter> load(List<UUID> filterUuids) {
            calls.add(filterUuids);
            Map<UUID, org.gridsuite.filter.Filter> filters = new HashMap<>();
            filterUuids.forEach(filterUuid -> {
                if (filterUuid.equals(ID_LIST_FILTER)) {
                    filters.put(filterUuid, new IdentifierListFilter(EquipmentType.GENERATOR, Set.of("G1", "G2")));
                } else if (filterUuid.equals(CRITERIA_FILTER)) {
                    filters.put(filterUuid, new ExpertFilter(EquipmentType.GENERATOR,
                        new StringExpertRule(FieldType.ID, OperatorType.BEGINS_WITH, "G", null)));
                }
            });
            return filters;
        }
    }

    private static <T> AttributeModification<T> set(T value) {
        return new AttributeModification<>(value, OperationType.SET);
    }

    private static ModificationInfos generatorAssignment(UUID filterId, String editedField) {
        return withUuid(ModificationByAssignmentInfos.builder().equipmentType(IdentifiableType.GENERATOR)
            .assignmentInfosList(List.of(DoubleAssignmentInfos.builder().editedField(editedField)
                .filters(List.of(FilterInfos.builder().id(filterId).build())).build()))
            .build());
    }

    private static SearchCriterion criterion(IdentifiableType type, Set<String> ids, Set<UUID> filterIds, String... attributes) {
        return new SearchCriterion(type, ids, filterIds, Set.of(attributes));
    }

    private static List<UUID> uuids(List<ModificationSearchResult> results) {
        return results.stream().map(ModificationSearchResult::modificationUuid).toList();
    }

    @Test
    void testSearchAListInAList() {
        ModificationInfos line1 = lineModification("L1");
        ModificationInfos line2 = lineModification("L2");
        ModificationInfos transformer = withUuid(TwoWindingsTransformerModificationInfos.builder().equipmentId("T1").build());
        ModificationInfos load = withUuid(LoadModificationInfos.builder().equipmentId("LD1").build());
        ModificationInfos tabular = withUuid(TabularModificationInfos.builder().modificationType(ModificationType.LINE_MODIFICATION)
            .modifications(IntStream.range(0, 1000).mapToObj(i -> lineModification("TAB_L" + i)).toList())
            .build());

        List<ModificationSearchResult> results = ModificationSearch.search(List.of(line1, line2, transformer, load, tabular),
            List.of(SearchCriterion.equipments(IdentifiableType.LINE, "L1", "TAB_L500", "TAB_L7", "UNKNOWN"),
                SearchCriterion.equipments(IdentifiableType.TWO_WINDINGS_TRANSFORMER, "T1")),
            null);

        assertEquals(List.of(
                new ModificationSearchResult(line1.getUuid(), ModificationType.LINE_MODIFICATION, ModificationMatchType.DIRECT, Set.of("L1"), Set.of(), Set.of(), Set.of()),
                new ModificationSearchResult(transformer.getUuid(), ModificationType.TWO_WINDINGS_TRANSFORMER_MODIFICATION, ModificationMatchType.DIRECT, Set.of("T1"), Set.of(), Set.of(), Set.of()),
                new ModificationSearchResult(tabular.getUuid(), ModificationType.TABULAR_MODIFICATION, ModificationMatchType.DIRECT, Set.of("TAB_L7", "TAB_L500"), Set.of(), Set.of(), Set.of())),
            results);
    }

    @Test
    void testSearchWithTypes() {
        ModificationInfos line = lineModification("X");
        ModificationInfos operatingStatus = withUuid(OperatingStatusModificationInfos.builder().equipmentId("X").build());

        // a line X is not a load X, an equipment of unknown type may be
        assertEquals(List.of(operatingStatus.getUuid()),
            uuids(ModificationSearch.search(List.of(line, operatingStatus), List.of(SearchCriterion.equipments(IdentifiableType.LOAD, "X")), null)));
        assertEquals(List.of(line.getUuid(), operatingStatus.getUuid()),
            uuids(ModificationSearch.search(List.of(line, operatingStatus), List.of(SearchCriterion.equipments(IdentifiableType.LINE, "X")), null)));

        // the operating status of any line: the one of an equipment of unknown type may be
        ModificationInfos lineR = withUuid(LineModificationInfos.builder().equipmentId("X").r(set(1.)).build());
        assertEquals(List.of(new ModificationSearchResult(operatingStatus.getUuid(), ModificationType.OPERATING_STATUS_MODIFICATION, ModificationMatchType.POTENTIAL,
                Set.of(), Set.of(), Set.of(IdentifiableType.LINE), Set.of("operatingStatus"))),
            ModificationSearch.search(List.of(lineR, operatingStatus), List.of(criterion(IdentifiableType.LINE, Set.of(), Set.of(), "operatingStatus")), null));
        assertTrue(ModificationSearch.search(List.of(lineR, operatingStatus), List.of(criterion(IdentifiableType.LINE, Set.of(), Set.of(), "x")), null).isEmpty());
    }

    @Test
    void testSearchThroughFilters() {
        ModificationInfos byIdList = generatorAssignment(ID_LIST_FILTER);
        ModificationInfos byCriteria = generatorAssignment(CRITERIA_FILTER);
        ModificationInfos byMissingFilter = generatorAssignment(MISSING_FILTER);
        ModificationInfos dispatch = withUuid(GenerationDispatchInfos.builder().build());
        ModificationInfos script = withUuid(GroovyScriptInfos.builder().script("").build());
        TestFilterLoader filterLoader = new TestFilterLoader();

        List<ModificationSearchResult> results = ModificationSearch.search(List.of(byIdList, byCriteria, byMissingFilter, dispatch, script),
            List.of(SearchCriterion.equipments(IdentifiableType.GENERATOR, "G2")), filterLoader);

        assertEquals(List.of(
                // the filter lists the searched generator
                new ModificationSearchResult(byIdList.getUuid(), ModificationType.MODIFICATION_BY_ASSIGNMENT, ModificationMatchType.DIRECT,
                    Set.of("G2"), Set.of(), Set.of(), Set.of()),
                // the searched generator may match the criteria
                new ModificationSearchResult(byCriteria.getUuid(), ModificationType.MODIFICATION_BY_ASSIGNMENT, ModificationMatchType.POTENTIAL,
                    Set.of(), Set.of(CRITERIA_FILTER), Set.of(IdentifiableType.GENERATOR), Set.of()),
                // nothing is known of a missing filter
                new ModificationSearchResult(byMissingFilter.getUuid(), ModificationType.MODIFICATION_BY_ASSIGNMENT, ModificationMatchType.POTENTIAL,
                    Set.of(), Set.of(MISSING_FILTER), Set.of(IdentifiableType.GENERATOR), Set.of()),
                new ModificationSearchResult(dispatch.getUuid(), ModificationType.GENERATION_DISPATCH, ModificationMatchType.POTENTIAL,
                    Set.of(), Set.of(), Set.of(IdentifiableType.GENERATOR), Set.of()),
                new ModificationSearchResult(script.getUuid(), ModificationType.GROOVY_SCRIPT, ModificationMatchType.NOT_EVALUABLE,
                    Set.of(), Set.of(), Set.of(), Set.of())),
            results);
        // the filters are loaded once, all together
        assertEquals(List.of(List.of(ID_LIST_FILTER, CRITERIA_FILTER, MISSING_FILTER)), filterLoader.calls);

        // a filter on generators cannot select a line, unless it lists its id
        assertTrue(ModificationSearch.search(List.of(byIdList, byCriteria, dispatch),
            List.of(SearchCriterion.equipments(IdentifiableType.LINE, "L1")), filterLoader).isEmpty());
    }

    @Test
    void testSearchAttributes() {
        ModificationInfos lineR = withUuid(LineModificationInfos.builder().equipmentId("L1").r(set(1.)).build());
        ModificationInfos lineX = withUuid(LineModificationInfos.builder().equipmentId("L2").x(set(2.)).build());
        ModificationInfos generatorTargetP = withUuid(GeneratorModificationInfos.builder().equipmentId("G1").targetP(set(100.)).build());
        ModificationInfos generatorTargetV = withUuid(GeneratorModificationInfos.builder().equipmentId("G2").targetV(set(400.)).build());
        ModificationInfos generatorCreation = withUuid(GeneratorCreationInfos.builder().equipmentId("G3").build());
        ModificationInfos assignmentTargetP = generatorAssignment(CRITERIA_FILTER, "ACTIVE_POWER_SET_POINT");
        ModificationInfos assignmentTargetV = generatorAssignment(CRITERIA_FILTER, "VOLTAGE_SET_POINT");
        ModificationInfos assignmentListedTargetP = generatorAssignment(ID_LIST_FILTER, "ACTIVE_POWER_SET_POINT");
        ModificationInfos dispatch = withUuid(GenerationDispatchInfos.builder().build());
        ModificationInfos tabular = withUuid(TabularModificationInfos.builder().modificationType(ModificationType.LINE_MODIFICATION)
            .modifications(List.of(
                LineModificationInfos.builder().equipmentId("L4").r(set(1.)).build(),
                LineModificationInfos.builder().equipmentId("L5").x(set(2.)).build()))
            .build());

        List<ModificationSearchResult> results = ModificationSearch.search(
            List.of(lineR, lineX, generatorTargetP, generatorTargetV, generatorCreation, assignmentTargetP, assignmentTargetV, assignmentListedTargetP, dispatch, tabular),
            // named after the fields of the DTOs: targetP is found in the modifications by filter editing ACTIVE_POWER_SET_POINT too
            List.of(criterion(IdentifiableType.LINE, Set.of("L1", "L2", "L4", "L5"), Set.of(), "x"),
                criterion(IdentifiableType.GENERATOR, Set.of("G1", "G2", "G3"), Set.of(), "targetP")),
            new TestFilterLoader());

        assertEquals(List.of(
                new ModificationSearchResult(lineX.getUuid(), ModificationType.LINE_MODIFICATION, ModificationMatchType.DIRECT,
                    Set.of("L2"), Set.of(), Set.of(), Set.of("x")),
                new ModificationSearchResult(generatorTargetP.getUuid(), ModificationType.GENERATOR_MODIFICATION, ModificationMatchType.DIRECT,
                    Set.of("G1"), Set.of(), Set.of(), Set.of("targetP")),
                // the whole generator is created
                new ModificationSearchResult(generatorCreation.getUuid(), ModificationType.GENERATOR_CREATION, ModificationMatchType.DIRECT,
                    Set.of("G3"), Set.of(), Set.of(), Set.of()),
                new ModificationSearchResult(assignmentTargetP.getUuid(), ModificationType.MODIFICATION_BY_ASSIGNMENT, ModificationMatchType.POTENTIAL,
                    Set.of(), Set.of(CRITERIA_FILTER), Set.of(IdentifiableType.GENERATOR), Set.of("targetP")),
                // the filter lists G1 and G2, both searched
                new ModificationSearchResult(assignmentListedTargetP.getUuid(), ModificationType.MODIFICATION_BY_ASSIGNMENT, ModificationMatchType.DIRECT,
                    Set.of("G1", "G2"), Set.of(), Set.of(), Set.of("targetP")),
                new ModificationSearchResult(dispatch.getUuid(), ModificationType.GENERATION_DISPATCH, ModificationMatchType.POTENTIAL,
                    Set.of(), Set.of(), Set.of(IdentifiableType.GENERATOR), Set.of("targetP")),
                new ModificationSearchResult(tabular.getUuid(), ModificationType.TABULAR_MODIFICATION, ModificationMatchType.DIRECT,
                    Set.of("L5"), Set.of(), Set.of(), Set.of("x"))),
            results);
    }

    @Test
    void testSearchAttributesOnly() {
        ModificationInfos lineX = withUuid(LineModificationInfos.builder().equipmentId("L1").x(set(2.)).build());
        ModificationInfos generatorTargetP = withUuid(GeneratorModificationInfos.builder().equipmentId("G1").targetP(set(100.)).build());
        ModificationInfos generatorTargetV = withUuid(GeneratorModificationInfos.builder().equipmentId("G2").targetV(set(400.)).build());
        ModificationInfos generatorCreation = withUuid(GeneratorCreationInfos.builder().equipmentId("G3").build());
        ModificationInfos assignmentTargetP = generatorAssignment(CRITERIA_FILTER, "ACTIVE_POWER_SET_POINT");
        ModificationInfos assignmentTargetV = generatorAssignment(CRITERIA_FILTER, "VOLTAGE_SET_POINT");
        ModificationInfos assignmentListedTargetP = generatorAssignment(ID_LIST_FILTER, "ACTIVE_POWER_SET_POINT");
        ModificationInfos dispatch = withUuid(GenerationDispatchInfos.builder().build());

        // the active power set point of any generator
        List<ModificationSearchResult> results = ModificationSearch.search(
            List.of(lineX, generatorTargetP, generatorTargetV, generatorCreation, assignmentTargetP, assignmentTargetV, assignmentListedTargetP, dispatch),
            List.of(criterion(IdentifiableType.GENERATOR, Set.of(), Set.of(), "targetP")),
            new TestFilterLoader());

        assertEquals(List.of(
                new ModificationSearchResult(generatorTargetP.getUuid(), ModificationType.GENERATOR_MODIFICATION, ModificationMatchType.DIRECT,
                    Set.of("G1"), Set.of(), Set.of(), Set.of("targetP")),
                // creating a generator sets all its attributes
                new ModificationSearchResult(generatorCreation.getUuid(), ModificationType.GENERATOR_CREATION, ModificationMatchType.DIRECT,
                    Set.of("G3"), Set.of(), Set.of(), Set.of()),
                new ModificationSearchResult(assignmentTargetP.getUuid(), ModificationType.MODIFICATION_BY_ASSIGNMENT, ModificationMatchType.POTENTIAL,
                    Set.of(), Set.of(CRITERIA_FILTER), Set.of(IdentifiableType.GENERATOR), Set.of("targetP")),
                // every generator the filter lists
                new ModificationSearchResult(assignmentListedTargetP.getUuid(), ModificationType.MODIFICATION_BY_ASSIGNMENT, ModificationMatchType.DIRECT,
                    Set.of("G1", "G2"), Set.of(), Set.of(), Set.of("targetP")),
                new ModificationSearchResult(dispatch.getUuid(), ModificationType.GENERATION_DISPATCH, ModificationMatchType.POTENTIAL,
                    Set.of(), Set.of(), Set.of(IdentifiableType.GENERATOR), Set.of("targetP"))),
            results);
    }

    @Test
    void testSearchNamingFilter() {
        ModificationInfos generator1TargetP = withUuid(GeneratorModificationInfos.builder().equipmentId("G1").targetP(set(100.)).build());
        ModificationInfos generator3TargetP = withUuid(GeneratorModificationInfos.builder().equipmentId("G3").targetP(set(100.)).build());
        ModificationInfos assignmentTargetP = generatorAssignment(CRITERIA_FILTER, "ACTIVE_POWER_SET_POINT");
        TestFilterLoader filterLoader = new TestFilterLoader();

        // the active power set point of the generators of a naming filter, G1 and G2
        List<ModificationSearchResult> results = ModificationSearch.search(List.of(generator1TargetP, generator3TargetP, assignmentTargetP),
            List.of(criterion(IdentifiableType.GENERATOR, Set.of(), Set.of(ID_LIST_FILTER), "targetP")), filterLoader);

        assertEquals(List.of(
                new ModificationSearchResult(generator1TargetP.getUuid(), ModificationType.GENERATOR_MODIFICATION, ModificationMatchType.DIRECT,
                    Set.of("G1"), Set.of(), Set.of(), Set.of("targetP")),
                new ModificationSearchResult(assignmentTargetP.getUuid(), ModificationType.MODIFICATION_BY_ASSIGNMENT, ModificationMatchType.POTENTIAL,
                    Set.of(), Set.of(CRITERIA_FILTER), Set.of(IdentifiableType.GENERATOR), Set.of("targetP"))),
            results);
        // the filters of the criteria and of the modifications are loaded once, all together
        assertEquals(List.of(List.of(ID_LIST_FILTER, CRITERIA_FILTER)), filterLoader.calls);

        // a filter on criteria cannot be searched for without a network
        List<ModificationInfos> modifications = List.of(generator1TargetP);
        List<SearchCriterion> byCriteria = List.of(criterion(IdentifiableType.GENERATOR, Set.of(), Set.of(CRITERIA_FILTER)));
        assertThrows(IllegalArgumentException.class, () -> ModificationSearch.search(modifications, byCriteria, filterLoader));
        List<SearchCriterion> byMissingFilter = List.of(criterion(IdentifiableType.GENERATOR, Set.of(), Set.of(MISSING_FILTER)));
        assertThrows(IllegalArgumentException.class, () -> ModificationSearch.search(modifications, byMissingFilter, filterLoader));
    }

    @Test
    void testSearchAnyCriterion() {
        ModificationInfos generator1TargetP = withUuid(GeneratorModificationInfos.builder().equipmentId("G1").targetP(set(100.)).build());
        ModificationInfos generator1TargetV = withUuid(GeneratorModificationInfos.builder().equipmentId("G1").targetV(set(400.)).build());
        ModificationInfos generator2TargetV = withUuid(GeneratorModificationInfos.builder().equipmentId("G2").targetV(set(400.)).build());

        // the active power set point of G1, or any change of G2
        assertEquals(List.of(generator1TargetP.getUuid(), generator2TargetV.getUuid()),
            uuids(ModificationSearch.search(List.of(generator1TargetP, generator1TargetV, generator2TargetV),
                List.of(criterion(IdentifiableType.GENERATOR, Set.of("G1"), Set.of(), "targetP"), SearchCriterion.equipments(IdentifiableType.GENERATOR, "G2")),
                null)));
    }

    @Test
    void testNothingToSearch() {
        assertTrue(ModificationSearch.search(List.of(), List.of(SearchCriterion.equipments(IdentifiableType.GENERATOR, "G1")), null).isEmpty());
        assertTrue(ModificationSearch.search(List.of(lineModification("L1")), List.of(), null).isEmpty());
    }
}
