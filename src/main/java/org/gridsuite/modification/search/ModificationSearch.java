/*
  Copyright (c) 2026, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.search;

import com.powsybl.iidm.network.IdentifiableType;
import org.gridsuite.filter.IdentifierListFilter;
import org.gridsuite.modification.context.FilterLoader;
import org.gridsuite.modification.dto.ModificationInfos;

import java.util.*;
import java.util.stream.Stream;

/**
 * Finds the modifications matching search criteria, from their content only, without network.
 *
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
public final class ModificationSearch {

    private record Criterion(IdentifiableType type, boolean anyEquipment, Set<String> attributes) {
    }

    private final FilterLoader filterLoader;

    private final Map<String, List<Criterion>> criteriaById = new HashMap<>();

    private final Map<IdentifiableType, List<Criterion>> anyEquipmentCriteriaByType = new EnumMap<>(IdentifiableType.class);

    private final Map<IdentifiableType, List<Criterion>> criteriaByType = new EnumMap<>(IdentifiableType.class);

    private final Map<UUID, Optional<Set<String>>> listedIdsByFilter = new HashMap<>();

    private ModificationSearch(FilterLoader filterLoader) {
        this.filterLoader = filterLoader;
    }

    public static List<ModificationSearchResult> search(List<ModificationInfos> modifications,
                                                        Collection<SearchCriterion> criteria,
                                                        FilterLoader filterLoader) {
        return searchTargets(modifications.stream().map(SearchedModification::of).toList(), criteria, filterLoader);
    }

    public static List<ModificationSearchResult> searchTargets(List<SearchedModification> modifications,
                                                               Collection<SearchCriterion> criteria,
                                                               FilterLoader filterLoader) {
        if (modifications.isEmpty() || criteria.isEmpty()) {
            return List.of();
        }
        ModificationSearch search = new ModificationSearch(filterLoader);
        search.loadFilters(modifications, criteria);
        criteria.forEach(search::index);
        return modifications.stream()
            .map(search::match)
            .flatMap(Optional::stream)
            .toList();
    }

    private void loadFilters(List<SearchedModification> modifications, Collection<SearchCriterion> criteria) {
        List<UUID> namingFilterIds = criteria.stream().flatMap(criterion -> criterion.namingFilterIds().stream()).distinct().toList();
        List<UUID> filterIds = Stream.concat(namingFilterIds.stream(), modifications.stream()
                .flatMap(modification -> modification.targets().stream())
                .filter(ModificationTarget.Filter.class::isInstance)
                .map(target -> ((ModificationTarget.Filter) target).filterId()))
            .distinct()
            .toList();
        if (filterIds.isEmpty()) {
            return;
        }
        Map<UUID, org.gridsuite.filter.Filter> filters = filterLoader != null ? filterLoader.load(filterIds) : Map.of();
        filterIds.forEach(filterId -> listedIdsByFilter.put(filterId,
            filters.get(filterId) instanceof IdentifierListFilter identifierListFilter
                ? Optional.of(identifierListFilter.getEquipmentIds())
                : Optional.empty()));
        namingFilterIds.stream().filter(filterId -> listedIdsByFilter.get(filterId).isEmpty()).findFirst().ifPresent(filterId -> {
            throw new IllegalArgumentException("The filter " + filterId + " is missing or does not list equipments: only naming filters can be searched for");
        });
    }

    private void index(SearchCriterion searchCriterion) {
        boolean anyEquipment = searchCriterion.equipmentIds().isEmpty() && searchCriterion.namingFilterIds().isEmpty();
        Criterion criterion = new Criterion(searchCriterion.equipmentType(), anyEquipment, searchCriterion.attributes());
        criteriaByType.computeIfAbsent(criterion.type(), type -> new ArrayList<>()).add(criterion);
        if (anyEquipment) {
            anyEquipmentCriteriaByType.computeIfAbsent(criterion.type(), type -> new ArrayList<>()).add(criterion);
            return;
        }
        Set<String> ids = new HashSet<>(searchCriterion.equipmentIds());
        searchCriterion.namingFilterIds().forEach(filterId -> ids.addAll(listedIdsByFilter.get(filterId).orElseThrow()));
        ids.forEach(id -> criteriaById.computeIfAbsent(id, i -> new ArrayList<>()).add(criterion));
    }

    private Optional<ModificationSearchResult> match(SearchedModification modification) {
        Match match = new Match();
        modification.targets().forEach(target -> {
            switch (target) {
                case ModificationTarget.Equipment equipment -> matchEquipment(equipment.id(), equipment.type(), equipment.attributes(), match);
                case ModificationTarget.Filter filter -> matchFilter(filter, match);
                case ModificationTarget.NotEvaluable _ -> match.notEvaluable = true;
            }
        });
        return match.toResult(modification);
    }

    private void matchEquipment(String id, IdentifiableType type, Set<String> attributes, Match match) {
        List<Criterion> named = criteriaById.getOrDefault(id, List.of());
        List<Criterion> anyEquipment = type == null ? List.of() : anyEquipmentCriteriaByType.getOrDefault(type, List.of());
        boolean matched = false;
        for (List<Criterion> criteria : List.of(named, anyEquipment)) {
            for (Criterion criterion : criteria) {
                if (type == null || criterion.type() == type) {
                    matched |= matchAttributes(attributes, criterion.attributes(), match);
                }
            }
        }
        if (matched) {
            match.equipmentIds.add(id);
        } else if (type == null) {
            anyEquipmentCriteriaByType.forEach((searchedType, criteria) -> {
                boolean typeMatched = false;
                for (Criterion criterion : criteria) {
                    typeMatched |= matchAttributes(attributes, criterion.attributes(), match);
                }
                if (typeMatched) {
                    match.equipmentTypes.add(searchedType);
                }
            });
        }
    }

    private void matchFilter(ModificationTarget.Filter filter, Match match) {
        Optional<Set<String>> listedIds = listedIdsByFilter.getOrDefault(filter.filterId(), Optional.empty());
        if (listedIds.isEmpty()) {
            matchCriteriaBasedFilter(filter, match);
            return;
        }
        Set<String> ids = listedIds.get();
        if (ids.size() < criteriaById.size() || anyEquipmentCriteriaByType.containsKey(filter.type())) {
            ids.forEach(id -> matchEquipment(id, filter.type(), filter.attributes(), match));
        } else {
            criteriaById.keySet().stream().filter(ids::contains).forEach(id -> matchEquipment(id, filter.type(), filter.attributes(), match));
        }
    }

    private void matchCriteriaBasedFilter(ModificationTarget.Filter filter, Match match) {
        if (filter.type() == null) {
            return;
        }
        boolean matched = false;
        for (Criterion criterion : criteriaByType.getOrDefault(filter.type(), List.of())) {
            matched |= matchAttributes(filter.attributes(), criterion.attributes(), match);
        }
        if (matched) {
            match.equipmentTypes.add(filter.type());
            match.criteriaBasedFilterIds.add(filter.filterId());
        }
    }

    private static boolean matchAttributes(Set<String> attributes, Set<String> searched, Match match) {
        if (searched.isEmpty() || attributes.isEmpty()) {
            return true;
        }
        boolean matched = false;
        for (String attribute : attributes) {
            if (AttributeNames.matches(attribute, searched)) {
                match.attributes.add(attribute);
                matched = true;
            }
        }
        return matched;
    }

    private static final class Match {
        private final Set<String> equipmentIds = new LinkedHashSet<>();
        private final Set<UUID> criteriaBasedFilterIds = new LinkedHashSet<>();
        private final Set<IdentifiableType> equipmentTypes = EnumSet.noneOf(IdentifiableType.class);
        private final Set<String> attributes = new LinkedHashSet<>();
        private boolean notEvaluable;

        private Optional<ModificationSearchResult> toResult(SearchedModification modification) {
            ModificationMatchType matchType;
            if (!equipmentIds.isEmpty()) {
                matchType = ModificationMatchType.DIRECT;
            } else if (!equipmentTypes.isEmpty()) {
                matchType = ModificationMatchType.POTENTIAL;
            } else if (notEvaluable) {
                matchType = ModificationMatchType.NOT_EVALUABLE;
            } else {
                return Optional.empty();
            }
            return Optional.of(new ModificationSearchResult(modification.uuid(), modification.type(), matchType,
                equipmentIds, criteriaBasedFilterIds, equipmentTypes, attributes));
        }
    }
}
