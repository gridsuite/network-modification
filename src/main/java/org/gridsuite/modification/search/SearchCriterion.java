/*
  Copyright (c) 2026, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.search;

import com.powsybl.iidm.network.IdentifiableType;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.NonNull;

import java.util.Set;
import java.util.UUID;

/**
 * A search criterion: the modifications changing some attributes of some equipments of a type.
 *
 * <p>Its fields are all required together: a modification matches when it acts on an equipment of the type, among
 * the given ones if some are given, and changes one of the given attributes if some are given. A modification
 * matching any criterion of a search is found.
 *
 * @param equipmentIds the equipments to search for; none, without filter either, for every equipment of the type
 * @param namingFilterIds naming filters, adding the equipments they list to the searched ones
 * @param attributes   the attributes to search for, named after the fields of the modification DTOs (see
 *                     {@link AttributeNames}); none for any change
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
@Schema(description = "Search criterion: modifications changing some attributes of some equipments of a type")
public record SearchCriterion(
    @Schema(description = "Equipment type") @NonNull IdentifiableType equipmentType,
    @Schema(description = "Equipment ids; with no filter either, every equipment of the type") Set<String> equipmentIds,
    @Schema(description = "Naming filters, whose equipments are searched for too") Set<UUID> namingFilterIds,
    @Schema(description = "Attributes, named after the fields of the modifications (targetP, r, ratioTapChanger.targetV...), " +
        "a nested object (ratioTapChanger) standing for all its fields; none for any change") Set<String> attributes) {

    public SearchCriterion {
        equipmentIds = equipmentIds == null ? Set.of() : equipmentIds;
        namingFilterIds = namingFilterIds == null ? Set.of() : namingFilterIds;
        attributes = attributes == null ? Set.of() : attributes;
    }

    /**
     * @return a criterion on the given equipments, any of their attributes
     */
    public static SearchCriterion equipments(IdentifiableType equipmentType, String... equipmentIds) {
        return new SearchCriterion(equipmentType, Set.of(equipmentIds), Set.of(), Set.of());
    }
}
