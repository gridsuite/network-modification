/*
 * Copyright (c) 2023-2026, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 * SPDX-License-Identifier: MPL-2.0
 */
package org.gridsuite.modification.dto;

import com.powsybl.iidm.network.IdentifiableType;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Getter;
import lombok.NoArgsConstructor;
import lombok.Setter;
import lombok.ToString;
import lombok.experimental.SuperBuilder;
import org.gridsuite.modification.ModificationType;
import org.gridsuite.modification.ReactiveVariationMode;
import org.gridsuite.modification.VariationType;
import org.gridsuite.modification.context.ModificationContext;
import org.gridsuite.modification.context.dto.FilterWithDistributionKeys;
import org.gridsuite.modification.search.ModificationTarget;

import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.UUID;
import java.util.stream.Stream;

import static org.gridsuite.modification.error.NetworkModificationException.createModificationAttributeMissing;

/**
 * @author bendaamerahm <ahmed.bendaamer at rte-france.com>
 */
@SuperBuilder
@NoArgsConstructor
@Getter
@Setter
@Schema(description = "Scaling infos")
@ToString(callSuper = true)
public class ScalingInfos extends ModificationInfos {
    @Schema(description = "scaling variations")
    private List<ScalingVariationInfos> variations;

    @Schema(description = "variation type")
    private VariationType variationType;

    /**
     * Resolves, in one call, every filter referenced by the variations of this scaling, with its
     * distribution keys.
     *
     * <p>Identifiers are deduplicated, so that a filter shared by several variations is only asked for
     * once. The result is the union of what every variation needs: a variation keeps only the filters it
     * references.
     */
    protected Map<UUID, FilterWithDistributionKeys> resolveFilters(ModificationContext modificationContext) {
        List<UUID> allFilterUuids = getVariations().stream()
                .flatMap(variation -> variation.getFilters().stream())
                .map(FilterInfos::getId)
                .distinct()
                .toList();
        return modificationContext.filterWithDistributionKeysLoader().load(allFilterUuids);
    }

    @Override
    public void check() {
        super.check();

        for (ScalingVariationInfos variation : getVariations()) {
            if (variation.getVariationMode() == null) {
                createModificationAttributeMissing("variationMode");
            }
            if (variation.getVariationValue() == null) {
                createModificationAttributeMissing("variationValue");
            }
        }
    }

    @Override
    public Stream<FilterInfos> getFiltersStream() {
        return Stream.ofNullable(variations)
                .flatMap(List::stream)
                .flatMap(variation -> Stream.ofNullable(variation.getFilters()).flatMap(List::stream));
    }

    @Override
    public Stream<ModificationTarget> getTargetsStream() {
        boolean loadScaling = getType() == ModificationType.LOAD_SCALING;
        IdentifiableType scaledType = loadScaling ? IdentifiableType.LOAD : IdentifiableType.GENERATOR;
        return Stream.ofNullable(variations)
            .flatMap(List::stream)
            .flatMap(variation -> ModificationTarget.filters(variation.getFilters(), scaledType, scaledAttributes(loadScaling, variation)));
    }

    /**
     * @return the active power set point, and the reactive one of the loads unless it is kept
     */
    private static Set<String> scaledAttributes(boolean loadScaling, ScalingVariationInfos variation) {
        if (!loadScaling) {
            return Set.of("targetP");
        }
        return variation.getReactiveVariationMode() == ReactiveVariationMode.CONSTANT_Q ? Set.of("p0") : Set.of("p0", "q0");
    }
}
