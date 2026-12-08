/**
 * Copyright (c) 2026, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.modifications.utils.factories;

import com.powsybl.iidm.network.IdentifiableType;
import org.gridsuite.modification.dto.ByFilterDeletionInfos;
import org.gridsuite.modification.dto.FilterInfos;

import java.util.List;

import static org.gridsuite.modification.modifications.utils.factories.FactoriesConstants.FILTER_ID_1;
import static org.gridsuite.modification.modifications.utils.factories.FactoriesConstants.FILTER_ID_2;

/**
 * @author Bassel El Cheikh <bassel.el-cheikh_externe at rte-france.com>
 */
public final class ByFilterDeletionInfosFactory {

    private ByFilterDeletionInfosFactory() {

    }

    public static ByFilterDeletionInfos buildByFilterDeletionInfos(IdentifiableType identifiableType) {
        var filter1 = FilterInfos.builder()
                .id(FILTER_ID_1)
                .name("filter1")
                .build();

        var filter2 = FilterInfos.builder()
                .id(FILTER_ID_2)
                .name("filter2")
                .build();

        return ByFilterDeletionInfos.builder()
                .stashed(false)
                .equipmentType(identifiableType)
                .filters(List.of(filter1, filter2))
                .build();
    }
}
