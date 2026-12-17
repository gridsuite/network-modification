/*
  Copyright (c) 2026, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.search;

import lombok.NonNull;
import org.gridsuite.modification.ModificationType;
import org.gridsuite.modification.dto.ModificationInfos;

import java.util.List;
import java.util.UUID;

/**
 * A modification given by its targets.
 *
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
public record SearchedModification(@NonNull UUID uuid, ModificationType type, @NonNull List<ModificationTarget> targets) {

    public static SearchedModification of(ModificationInfos modification) {
        return new SearchedModification(modification.getUuid(), modification.getType(), modification.getTargetsStream().toList());
    }
}
