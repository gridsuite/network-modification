/*
  Copyright (c) 2026, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.search;

import com.powsybl.iidm.network.IdentifiableType;
import io.swagger.v3.oas.annotations.media.Schema;
import org.gridsuite.modification.ModificationType;

import java.util.Set;
import java.util.UUID;

/**
 * A modification found by a search, with what makes it match.
 *
 * @param equipmentIds   the searched equipments the modification names, the reason of a {@link ModificationMatchType#DIRECT} match
 * @param criteriaBasedFilterIds the filters on criteria through which the modification may act on searched equipments
 * @param equipmentTypes the searched types the modification acts on, through those filters or on every equipment of the type
 * @param attributes     the searched attributes the modification changes, none when no attribute is searched or when
 *                       it creates or deletes the whole equipment, see {@link AttributeNames}
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
@Schema(description = "Modification search result")
public record ModificationSearchResult(
    @Schema(description = "Modification id, as given to the search") UUID modificationUuid,
    @Schema(description = "Modification type") ModificationType modificationType,
    @Schema(description = "Most certain match") ModificationMatchType matchType,
    @Schema(description = "Searched equipments the modification names") Set<String> equipmentIds,
    @Schema(description = "Filters on criteria the modification may select searched equipments with") Set<UUID> criteriaBasedFilterIds,
    @Schema(description = "Searched equipment types the modification may act on") Set<IdentifiableType> equipmentTypes,
    @Schema(description = "Searched attributes the modification changes") Set<String> attributes) {

    public ModificationSearchResult {
        equipmentIds = equipmentIds == null ? Set.of() : equipmentIds;
        criteriaBasedFilterIds = criteriaBasedFilterIds == null ? Set.of() : criteriaBasedFilterIds;
        equipmentTypes = equipmentTypes == null ? Set.of() : equipmentTypes;
        attributes = attributes == null ? Set.of() : attributes;
    }
}
