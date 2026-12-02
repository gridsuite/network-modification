/*
  Copyright (c) 2026, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.search;

import com.powsybl.iidm.network.IdentifiableType;
import lombok.NonNull;
import org.gridsuite.modification.dto.FilterInfos;
import org.gridsuite.modification.dto.ModificationInfos;

import java.util.Arrays;
import java.util.Collection;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;
import java.util.stream.Stream;

/**
 * What a modification declares it acts on, read from its content only: no network is involved.
 *
 * <p>A modification either names its equipments, selects them with filters, acts on every equipment of a type, or
 * holds a content that cannot tell what it acts on (a script for instance).
 *
 * <p>Each target tells the attributes the modification changes, named after the fields of the modification DTOs
 * ({@code targetP}, {@code r}, {@code ratioTapChanger.targetV}...): see {@link AttributeNames}. No attribute means the
 * whole equipment: it is created or deleted, or the content does not tell which attributes change.
 *
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
public sealed interface ModificationTarget {

    /**
     * The attributes the modification changes on its target, empty for the whole equipment
     */
    Set<String> attributes();

    /**
     * An equipment the modification names, and creates, modifies or deletes.
     *
     * @param type the type of the equipment, null when the content does not tell it
     */
    record Equipment(@NonNull String id, IdentifiableType type, Set<String> attributes) implements ModificationTarget {
        public Equipment {
            attributes = attributes == null ? Set.of() : attributes;
        }
    }

    /**
     * The equipments a filter selects: which ones depends on the filter content.
     *
     * @param type the type of the equipments the modification acts on through that filter
     */
    record Filter(@NonNull UUID filterId, IdentifiableType type, Set<String> attributes) implements ModificationTarget {
        public Filter {
            attributes = attributes == null ? Set.of() : attributes;
        }
    }

    /**
     * Every equipment of a type, the modification not naming them (a generation dispatch for instance).
     */
    record EquipmentType(@NonNull IdentifiableType type, Set<String> attributes) implements ModificationTarget {
        public EquipmentType {
            attributes = attributes == null ? Set.of() : attributes;
        }
    }

    /**
     * The content of the modification cannot tell what it acts on.
     */
    record NotEvaluable() implements ModificationTarget {
        @Override
        public Set<String> attributes() {
            return Set.of();
        }
    }

    NotEvaluable NOT_EVALUABLE = new NotEvaluable();

    /**
     * @return the whole equipment
     */
    static ModificationTarget equipment(String id, IdentifiableType type) {
        return new Equipment(id, type, Set.of());
    }

    static ModificationTarget equipment(String id, IdentifiableType type, Set<String> attributes) {
        return new Equipment(id, type, attributes);
    }

    /**
     * @return the whole equipments the filter selects
     */
    static ModificationTarget filter(UUID filterId, IdentifiableType type) {
        return new Filter(filterId, type, Set.of());
    }

    static ModificationTarget filter(UUID filterId, IdentifiableType type, Set<String> attributes) {
        return new Filter(filterId, type, attributes);
    }

    /**
     * @return the whole equipments with the given ids, the null ones being left out
     */
    static Stream<ModificationTarget> equipments(IdentifiableType type, String... ids) {
        return Arrays.stream(ids).filter(Objects::nonNull).map(id -> equipment(id, type));
    }

    /**
     * @return the given filters, the null ones being left out
     */
    static Stream<ModificationTarget> filters(Collection<FilterInfos> filters, IdentifiableType type, Set<String> attributes) {
        return Stream.ofNullable(filters).flatMap(Collection::stream)
            .filter(filter -> filter != null && filter.getId() != null)
            .map(filter -> filter(filter.getId(), type, attributes));
    }

    /**
     * @return the targets of the given modifications, the null ones being left out
     */
    static Stream<ModificationTarget> of(Collection<? extends ModificationInfos> modifications) {
        return Stream.ofNullable(modifications).flatMap(Collection::stream)
            .filter(Objects::nonNull)
            .flatMap(ModificationInfos::getTargetsStream);
    }

    /**
     * @return the targets of the given modification, none when it is null
     */
    static Stream<ModificationTarget> of(ModificationInfos modification) {
        return modification == null ? Stream.empty() : modification.getTargetsStream();
    }
}
