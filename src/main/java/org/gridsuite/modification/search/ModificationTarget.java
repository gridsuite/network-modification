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

import java.util.Collection;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;
import java.util.stream.Stream;

/**
 * What a modification acts on, read from its content. No attribute means the whole equipment.
 *
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
public sealed interface ModificationTarget {

    Set<String> attributes();

    record Equipment(@NonNull String id, IdentifiableType type, Set<String> attributes) implements ModificationTarget {
        public Equipment {
            attributes = attributes == null ? Set.of() : attributes;
        }
    }

    record Filter(@NonNull UUID filterId, IdentifiableType type, Set<String> attributes) implements ModificationTarget {
        public Filter {
            attributes = attributes == null ? Set.of() : attributes;
        }
    }

    record NotEvaluable() implements ModificationTarget {
        @Override
        public Set<String> attributes() {
            return Set.of();
        }
    }

    NotEvaluable NOT_EVALUABLE = new NotEvaluable();

    static Stream<ModificationTarget> filters(Collection<FilterInfos> filters, IdentifiableType type, Set<String> attributes) {
        return Stream.ofNullable(filters).flatMap(Collection::stream)
            .filter(filter -> filter != null && filter.getId() != null)
            .map(filter -> new Filter(filter.getId(), type, attributes));
    }

    static Stream<ModificationTarget> of(Collection<? extends ModificationInfos> modifications) {
        return Stream.ofNullable(modifications).flatMap(Collection::stream)
            .filter(Objects::nonNull)
            .flatMap(ModificationInfos::getTargetsStream);
    }
}
