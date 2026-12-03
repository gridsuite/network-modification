/**
 * Copyright (c) 2024, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.modifications;

import com.fasterxml.jackson.core.type.TypeReference;
import com.powsybl.iidm.network.Network;
import org.gridsuite.modification.dto.LccCreationInfos;
import org.gridsuite.modification.dto.ModificationInfos;
import org.gridsuite.modification.error.NetworkModificationException;
import org.gridsuite.modification.modifications.utils.factories.ModificationInfosFactory;
import org.gridsuite.modification.utils.NetworkCreation;

import java.util.Map;
import java.util.UUID;

import static org.gridsuite.modification.error.NetworkModificationExceptionType.BUS_NOT_FOUND;
import static org.gridsuite.modification.modifications.utils.factories.ModificationInfosFactory.PROPERTY_NAME;
import static org.gridsuite.modification.modifications.utils.factories.ModificationInfosFactory.PROPERTY_VALUE;
import static org.junit.jupiter.api.Assertions.*;

/**
 * @author Ghazwa REHILI <ghazwa.rehili at rte-france.com>
 */
class LccCreationInBusBreakerTest extends AbstractNetworkModificationTest {

    @Override
    protected Network createNetwork(UUID networkUuid) {
        return NetworkCreation.createBusBreaker(networkUuid);
    }

    @Override
    protected ModificationInfos buildModification() {
        return ModificationInfosFactory.buildLccCreationInBusBreaker();
    }

    @Override
    protected void assertAfterNetworkModificationApplication() {
        assertNotNull(getNetwork().getHvdcLine("lcc1"));
        assertEquals(PROPERTY_VALUE, getNetwork().getHvdcLine("lcc1").getProperty(PROPERTY_NAME));

    }

    @Override
    protected void testCreationModificationMessage(ModificationInfos modificationInfos) throws Exception {
        assertEquals("LCC_CREATION", modificationInfos.getMessageType());
        Map<String, String> createdValues = mapper.readValue(modificationInfos.getMessageValues(), new TypeReference<>() { });
        assertEquals("lcc1", createdValues.get("equipmentId"));
    }

    @Override
    protected void checkModification() {
        LccCreationInfos lccCreationInfos = (LccCreationInfos) buildModification();
        lccCreationInfos.getConverterStation1().setBusOrBusbarSectionId("notFoundBus");
        LccCreation lccCreation = (LccCreation) lccCreationInfos.toModification();
        Network network = getNetwork();
        NetworkModificationException exception = assertThrows(NetworkModificationException.class, () -> lccCreation.check(network));
        assertEquals(BUS_NOT_FOUND.getMessage() + " : notFoundBus", exception.getMessage());
    }
}
