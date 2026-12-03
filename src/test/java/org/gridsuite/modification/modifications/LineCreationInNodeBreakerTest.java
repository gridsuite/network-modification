/**
 * Copyright (c) 2024, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.modifications;

import com.fasterxml.jackson.core.type.TypeReference;
import com.powsybl.iidm.network.Network;
import com.powsybl.iidm.network.ValidationException;
import org.gridsuite.modification.dto.LineCreationInfos;
import org.gridsuite.modification.dto.ModificationInfos;
import org.gridsuite.modification.error.NetworkModificationException;
import org.gridsuite.modification.modifications.utils.factories.ModificationInfosFactory;
import org.gridsuite.modification.utils.NetworkCreation;

import java.util.Map;
import java.util.UUID;

import static org.gridsuite.modification.error.NetworkModificationExceptionType.*;
import static org.gridsuite.modification.modifications.utils.factories.ModificationInfosFactory.PROPERTY_NAME;
import static org.gridsuite.modification.modifications.utils.factories.ModificationInfosFactory.PROPERTY_VALUE;
import static org.junit.jupiter.api.Assertions.*;

/**
 * @author Ayoub LABIDI <ayoub.labidi at rte-france.com>
 */
class LineCreationInNodeBreakerTest extends AbstractNetworkModificationTest {

    @Override
    protected void checkModification() {
        Network network = getNetwork();
        LineCreationInfos lineCreationInfos = (LineCreationInfos) buildModification();
        lineCreationInfos.setEquipmentId("idLine4");
        lineCreationInfos.setVoltageLevelId1("notFoundVoltageLevelId1");
        LineCreation lineCreation = (LineCreation) lineCreationInfos.toModification();
        Exception exception = assertThrows(NetworkModificationException.class, () -> lineCreation.check(network));
        assertEquals(new NetworkModificationException(VOLTAGE_LEVEL_NOT_FOUND, "notFoundVoltageLevelId1").getMessage(),
                exception.getMessage());

        lineCreationInfos.setVoltageLevelId1("v1");
        lineCreationInfos.setBusOrBusbarSectionId1("notFoundBusbarSection1");
        LineCreation lineCreation1 = (LineCreation) lineCreationInfos.toModification();
        exception = assertThrows(NetworkModificationException.class, () -> lineCreation1.check(network));
        assertEquals(new NetworkModificationException(BUSBAR_SECTION_NOT_FOUND, "notFoundBusbarSection1").getMessage(),
                exception.getMessage());

        lineCreationInfos.setVoltageLevelId1("v1");
        lineCreationInfos.setBusOrBusbarSectionId1("1.1");
        lineCreationInfos.setR(Double.NaN);
        LineCreation lineCreation2 = (LineCreation) lineCreationInfos.toModification();
        exception = assertThrows(ValidationException.class, () -> lineCreation2.apply(network));
        assertEquals("AC Line 'idLine4': r is invalid", exception.getMessage());

        lineCreationInfos.setR(100.0);
        lineCreationInfos.setX(Double.NaN);
        LineCreation lineCreation3 = (LineCreation) lineCreationInfos.toModification();
        exception = assertThrows(ValidationException.class, () -> lineCreation3.apply(network));
        assertEquals("AC Line 'idLine4': x is invalid", exception.getMessage());

        // try to create an existing line
        lineCreationInfos.setEquipmentId("line2");
        LineCreation lineCreation4 = (LineCreation) lineCreationInfos.toModification();
        exception = assertThrows(NetworkModificationException.class, () -> lineCreation4.check(network));
        assertEquals(new NetworkModificationException(LINE_ALREADY_EXISTS, "line2").getMessage(),
                exception.getMessage());

        LineCreationInfos lineCreationInfos1 = LineCreationInfos.builder()
            .equipmentId("line8")
            .voltageLevelId1("v1")
            .busOrBusbarSectionId1("1.1")
            .voltageLevelId2("v2")
            .busOrBusbarSectionId2("1A")
            .r(-1d)
            .build();
        LineCreation lineCreation5 = (LineCreation) lineCreationInfos1.toModification();
        String message = assertThrows(NetworkModificationException.class,
            () -> lineCreation5.check(network)).getMessage();
        assertEquals(CREATE_LINE_ERROR.getMessage() + " : Line 'line8' : can not have a negative value for Resistance R", message);

        LineCreationInfos lineCreationInfos2 = LineCreationInfos.builder()
            .equipmentId("line8")
            .voltageLevelId1("v1")
            .busOrBusbarSectionId1("1.1")
            .voltageLevelId2("v2")
            .busOrBusbarSectionId2("1A")
            .g1(-2d)
            .build();
        LineCreation lineCreation6 = (LineCreation) lineCreationInfos2.toModification();
        message = assertThrows(NetworkModificationException.class,
            () -> lineCreation6.check(network)).getMessage();
        assertEquals(CREATE_LINE_ERROR.getMessage() + " : Line 'line8' : can not have a negative value for Conductance on side 1 G1", message);

        LineCreationInfos lineCreationInfos3 = LineCreationInfos.builder()
            .equipmentId("line8")
            .voltageLevelId1("v1")
            .busOrBusbarSectionId1("1.1")
            .voltageLevelId2("v2")
            .busOrBusbarSectionId2("1A")
            .g2(-100d)
            .build();
        LineCreation lineCreation7 = (LineCreation) lineCreationInfos3.toModification();
        message = assertThrows(NetworkModificationException.class,
            () -> lineCreation7.check(network)).getMessage();
        assertEquals(CREATE_LINE_ERROR.getMessage() + " : Line 'line8' : can not have a negative value for Conductance on side 2 G2", message);
    }

    @Override
    protected Network createNetwork(UUID networkUuid) {
        return NetworkCreation.create(networkUuid, true);
    }

    @Override
    protected ModificationInfos buildModification() {
        return ModificationInfosFactory.buildLineCreationInNodeBreaker();
    }

    @Override
    protected void assertAfterNetworkModificationApplication() {
        assertNotNull(getNetwork().getLine("idLine"));
        assertEquals(PROPERTY_VALUE, getNetwork().getLine("idLine").getProperty(PROPERTY_NAME));
    }

    @Override
    protected void testCreationModificationMessage(ModificationInfos modificationInfos) throws Exception {
        assertEquals("LINE_CREATION", modificationInfos.getMessageType());
        Map<String, String> createdValues = mapper.readValue(modificationInfos.getMessageValues(), new TypeReference<>() { });
        assertEquals("idLine", createdValues.get("equipmentId"));
    }
}
