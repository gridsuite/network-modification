/**
 * Copyright (c) 2026, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.modifications.utils.factories;

import com.powsybl.iidm.network.IdentifiableType;
import org.gridsuite.modification.dto.*;

/**
 * @author Bassel El Cheikh <bassel.el-cheikh_externe at rte-france.com>
 */
public final class EquipmentDeletionInfosFactory {

    private EquipmentDeletionInfosFactory() {
    }

    public static EquipmentDeletionInfos buildEquipmentDeletion() {
        return EquipmentDeletionInfos.builder()
                .stashed(false)
                .equipmentType(IdentifiableType.LOAD)
                .equipmentId("v1load")
                .build();
    }

    public static DeleteAttachingLineInfos buildDeleteAttachingLine() {
        return DeleteAttachingLineInfos.builder()
                .stashed(false)
                .lineToAttachTo1Id("l1")
                .lineToAttachTo2Id("l2")
                .attachedLineId("l3")
                .replacingLine1Id("replacingLineId")
                .replacingLine1Name("replacingLine")
                .build();
    }

    public static DeleteVoltageLevelOnLineInfos buildDeleteVoltageLevelOnLine() {
        return DeleteVoltageLevelOnLineInfos.builder()
               .stashed(false)
               .lineToAttachTo1Id("l1")
               .lineToAttachTo2Id("l2")
               .replacingLine1Id("replacementLineId")
               .replacingLine1Name("replacementLine")
               .build();
    }

    public static EquipmentDeletionInfos buildSubstationDeletion() {
        return EquipmentDeletionInfos.builder()
                .stashed(false)
                .equipmentType(IdentifiableType.SUBSTATION)
                .equipmentId("s1")
                .build();
    }

    public static EquipmentDeletionInfos buildVoltageLevelDeletion() {
        return EquipmentDeletionInfos.builder()
                .stashed(false)
                .equipmentType(IdentifiableType.VOLTAGE_LEVEL)
                .equipmentId("v1")
                .build();
    }
}
