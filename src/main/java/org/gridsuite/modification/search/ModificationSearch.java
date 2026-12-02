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
 * Finds, among modifications, the ones matching search criteria, from the content of the modifications only: no
 * network is involved, see {@link ModificationInfos#getTargetsStream()}.
 *
 * <p>A modification matches a {@link SearchCriterion} when it acts on an equipment of its type, among its equipments
 * if it names some, and changes one of its attributes if it names some; it is found when it matches any criterion.
 * Creating or deleting an equipment changes all its attributes. An equipment whose type the modification does not
 * tell (an operating status modification for instance) may be of any type searched for as a whole: a
 * {@link ModificationMatchType#POTENTIAL} match.
 *
 * <p>A filter listing ids is read to know whether it selects a searched equipment. A filter on criteria cannot be
 * evaluated without a network: a modification using one for a searched equipment type is a
 * {@link ModificationMatchType#POTENTIAL} match, as a modification acting on every equipment of that type.
 *
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
public final class ModificationSearch {

    /**
     * A search criterion, the equipments of its filters added to its ones
     *
     * @param anyEquipment whether every equipment of the type is searched for
     */
    private record Criterion(IdentifiableType type, boolean anyEquipment, Set<String> attributes) {
    }

    private final FilterLoader filterLoader;

    /**
     * The criteria naming each equipment
     */
    private final Map<String, List<Criterion>> criteriaById = new HashMap<>();

    /**
     * The criteria searching for every equipment of each type
     */
    private final Map<IdentifiableType, List<Criterion>> anyEquipmentCriteriaByType = new EnumMap<>(IdentifiableType.class);

    /**
     * All the criteria of each type
     */
    private final Map<IdentifiableType, List<Criterion>> criteriaByType = new EnumMap<>(IdentifiableType.class);

    /**
     * The ids listed by each filter listing ids among the loaded ones, an empty optional for any other filter
     */
    private final Map<UUID, Optional<Set<String>>> listedIdsByFilter = new HashMap<>();

    private ModificationSearch(FilterLoader filterLoader) {
        this.filterLoader = filterLoader;
    }

    /**
     * @param modifications the modifications to search in, with their full content
     * @param criteria      the search criteria, any of them to be matched
     * @param filterLoader  loads the filters of the criteria and of the modifications, all at once; null to consider
     *                      the ones of the modifications as filters on criteria
     * @return the modifications matching or possibly matching at least one criterion, in the given order
     * @throws IllegalArgumentException when a filter of a criterion does not list equipments
     */
    public static List<ModificationSearchResult> search(List<ModificationInfos> modifications,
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

    /**
     * Loads at once the filters of the criteria and of the modifications, to know the ones listing ids.
     */
    private void loadFilters(List<ModificationInfos> modifications, Collection<SearchCriterion> criteria) {
        List<UUID> namingFilterIds = criteria.stream().flatMap(criterion -> criterion.namingFilterIds().stream()).distinct().toList();
        List<UUID> filterIds = Stream.concat(namingFilterIds.stream(), modifications.stream()
                .flatMap(ModificationInfos::getTargetsStream)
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

    private Optional<ModificationSearchResult> match(ModificationInfos modification) {
        Match match = new Match();
        modification.getTargetsStream().forEach(target -> {
            switch (target) {
                case ModificationTarget.Equipment equipment -> matchEquipment(equipment.id(), equipment.type(), equipment.attributes(), match);
                case ModificationTarget.Filter filter -> matchFilter(filter, match);
                case ModificationTarget.EquipmentType equipmentType -> matchType(equipmentType.type(), null, equipmentType.attributes(), match);
                case ModificationTarget.NotEvaluable _ -> match.notEvaluable = true;
            }
        });
        return match.toResult(modification);
    }

    /**
     * @param type the type of the equipment, null when the content of the modification does not tell it
     */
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
            // an equipment of unknown type may be of any type searched for as a whole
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
            matchType(filter.type(), filter.filterId(), filter.attributes(), match);
            return;
        }
        // a filter listing ids: as sure as a modification naming them
        Set<String> ids = listedIds.get();
        if (ids.size() < criteriaById.size() || anyEquipmentCriteriaByType.containsKey(filter.type())) {
            ids.forEach(id -> matchEquipment(id, filter.type(), filter.attributes(), match));
        } else {
            criteriaById.keySet().stream().filter(ids::contains).forEach(id -> matchEquipment(id, filter.type(), filter.attributes(), match));
        }
    }

    private void matchType(IdentifiableType type, UUID filterId, Set<String> attributes, Match match) {
        if (type == null) {
            return;
        }
        boolean matched = false;
        for (Criterion criterion : criteriaByType.getOrDefault(type, List.of())) {
            matched |= matchAttributes(attributes, criterion.attributes(), match);
        }
        if (matched) {
            match.equipmentTypes.add(type);
            if (filterId != null) {
                match.criteriaBasedFilterIds.add(filterId);
            }
        }
    }

    /**
     * @param attributes the attributes a target changes, none for the whole equipment
     * @param searched   the searched attributes, none for any change
     * @return whether the target changes a searched attribute, which is then added to the match
     */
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

    /**
     * What makes a modification match, gathered over its targets.
     */
    private static final class Match {
        private final Set<String> equipmentIds = new LinkedHashSet<>();
        private final Set<UUID> criteriaBasedFilterIds = new LinkedHashSet<>();
        private final Set<IdentifiableType> equipmentTypes = EnumSet.noneOf(IdentifiableType.class);
        private final Set<String> attributes = new LinkedHashSet<>();
        private boolean notEvaluable;

        private Optional<ModificationSearchResult> toResult(ModificationInfos modification) {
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
            return Optional.of(new ModificationSearchResult(modification.getUuid(), modification.getType(), matchType,
                equipmentIds, criteriaBasedFilterIds, equipmentTypes, attributes));
        }
    }
}
