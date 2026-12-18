/**
 * Copyright (c) 2026, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package org.gridsuite.modification.modifications.utils.factories;

import com.powsybl.iidm.network.LoadType;
import org.gridsuite.modification.dto.CompositeModificationInfos;
import org.gridsuite.modification.dto.GeneratorCreationInfos;
import org.gridsuite.modification.dto.ModificationInfos;
import org.gridsuite.modification.dto.ModificationReferenceInfos;
import org.gridsuite.modification.utils.ModificationCreation;

import java.util.List;
import java.util.UUID;

/**
 * @author Bassel El Cheikh <bassel.el-cheikh_externe at rte-france.com>
 */

public final class CompositeModificationInfosFactory {

    private CompositeModificationInfosFactory() {
    }

    public static ModificationInfos buildCompositeModification() {
        List<ModificationInfos> modifications = List.of(
                CompositeModificationInfos.builder()
                        .activated(true)
                        .name("sub composite 1")
                        .modificationsInfos(
                                List.of(
                                        ModificationCreation.getModificationGenerator("idGenerator", "other idGenerator name"),
                                        // this should throw an error but not stop the execution of the composite modification and all the other content
                                        buildThrowingModification()
                                )
                        ).build(),
                ModificationCreation.getModificationGenerator("idGenerator", "new idGenerator name"),
                ModificationCreation.getCreationLoad("v1", "idLoad", "nameLoad", "1.1", LoadType.UNDEFINED),
                ModificationCreation.getCreationBattery("v1", "idBattery", "nameBattery", "1.1"),
                // test of a composite modification inside a composite modification inside a composite modification
                CompositeModificationInfos.builder()
                        .activated(true)
                        .name("sub composite 2")
                        .modificationsInfos(
                                List.of(
                                        CompositeModificationInfos.builder()
                                                .activated(true)
                                                .name("sub sub composite")
                                                .modificationsInfos(
                                                        List.of(ModificationCreation.getModificationGenerator("idGenerator", "other idGenerator name again"))
                                                ).build(),
                                        ModificationCreation.getModificationGenerator("idGenerator", "even newer idGenerator name")
                                )
                        ).build()
        );
        return CompositeModificationInfos.builder()
                .name("main composite")
                .modificationsInfos(modifications)
                .stashed(false)
                .build();
    }

    public static GeneratorCreationInfos buildThrowingModification() {
        return ModificationCreation.getCreationGenerator(
                "v1", "idGenerator", "nameGenerator", "1B", "v2load", "LOAD", "v1"
        );
    }

    public static ModificationInfos buildModificationReference() {
        ModificationInfos compositeInfo = buildCompositeModification();
        return ModificationReferenceInfos.builder()
                .referenceType(ModificationReferenceInfos.Type.COMPOSITE)
                .referencedId(UUID.randomUUID())
                .referencedInfos(compositeInfo)
                .stashed(false)
                .build();
    }
}
