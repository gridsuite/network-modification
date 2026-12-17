/**
 * Copyright (c) 2024, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.modifications;

import com.fasterxml.jackson.core.type.TypeReference;
import com.powsybl.iidm.network.Network;
import org.gridsuite.modification.dto.GeneratorCreationInfos;
import org.gridsuite.modification.dto.ModificationInfos;
import org.gridsuite.modification.error.NetworkModificationException;
import org.gridsuite.modification.modifications.utils.factories.EquipmentCreationInfosFactory;
import org.gridsuite.modification.utils.NetworkCreation;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.Map;
import java.util.UUID;

import static org.gridsuite.modification.error.NetworkModificationExceptionType.BUS_NOT_FOUND;
import static org.gridsuite.modification.error.NetworkModificationExceptionType.EQUIPMENT_NOT_FOUND;
import static org.gridsuite.modification.modifications.utils.factories.FactoriesConstants.PROPERTY_NAME;
import static org.gridsuite.modification.modifications.utils.factories.FactoriesConstants.PROPERTY_VALUE;
import static org.junit.jupiter.api.Assertions.*;

/**
 * @author Ayoub LABIDI <ayoub.labidi at rte-france.com>
 */
class GeneratorCreationInBusBreakerTest extends AbstractNetworkModificationTest {

    @Override
    protected Network createNetwork(UUID networkUuid) {
        return NetworkCreation.createBusBreaker(networkUuid);
    }

    @Override
    protected void checkModification() {
        GeneratorCreationInfos generatorCreationInfos = (GeneratorCreationInfos) buildModification();
        generatorCreationInfos.setBusOrBusbarSectionId("notFoundBus");
        NetworkModificationException exception = assertThrows(NetworkModificationException.class,
                () -> generatorCreationInfos.toModification().check(getNetwork()));
        assertEquals(BUS_NOT_FOUND.getMessage() + " : notFoundBus", exception.getMessage());
    }

    @Override
    protected ModificationInfos buildModification() {
        return EquipmentCreationInfosFactory.buildGeneratorCreationInBusBreaker();
    }

    @Override
    protected void assertAfterNetworkModificationApplication() {
        assertNotNull(getNetwork().getGenerator("idGenerator2"));
        assertEquals(1, getNetwork().getVoltageLevel("v1").getGeneratorStream()
                .filter(transformer -> transformer.getId().equals("idGenerator2")).count());
        assertEquals(PROPERTY_VALUE, getNetwork().getGenerator("idGenerator2").getProperty(PROPERTY_NAME));
    }

    @Test
    void testCreateWithBusbarSectionErrors() throws Exception {
        GeneratorCreationInfos generatorCreationInfos = (GeneratorCreationInfos) buildModification();
        generatorCreationInfos.setBusOrBusbarSectionId("notFoundBus");
        NetworkModificationException exception = assertThrows(NetworkModificationException.class,
                () -> generatorCreationInfos.toModification().check(getNetwork()));
        assertEquals(BUS_NOT_FOUND.getMessage() + " : notFoundBus", exception.getMessage());
    }

    @Test
    void testCreateWithRegulatedTerminalError() throws Exception {
        // invalid regulating terminal id <---> regulation terminal type
        GeneratorCreationInfos generatorCreationInfos = (GeneratorCreationInfos) buildModification();
        generatorCreationInfos.setRegulatingTerminalType("LINE");
        generatorCreationInfos.setRegulatingTerminalId("titi");

        NetworkModificationException exception = assertThrows(NetworkModificationException.class,
                () -> generatorCreationInfos.toModification().check(getNetwork()));
        assertEquals(EQUIPMENT_NOT_FOUND.getMessage() + " : Equipment with id=titi not found with type LINE", exception.getMessage());
    }

    @Test
    void testCreateWithReactiveCapabilityCurveNullPoints() {
        GeneratorCreationInfos generatorCreationInfos = (GeneratorCreationInfos) buildModification();
        generatorCreationInfos.setEquipmentId("idGeneratorNullPoints");
        generatorCreationInfos.setReactiveCapabilityCurve(true);
        generatorCreationInfos.setReactiveCapabilityCurvePoints(null);

        AbstractModification modification = generatorCreationInfos.toModification();
        Network network = getNetwork();
        NetworkModificationException exception = assertThrows(NetworkModificationException.class, () -> modification.check(network));
        assertEquals("An error occurred while creating the generator : Generator 'idGeneratorNullPoints' : reactive capability curve points are not set", exception.getMessage());
    }

    @Test
    void testCreateWithReactiveCapabilityCurveEmptyPoints() {
        GeneratorCreationInfos generatorCreationInfos = (GeneratorCreationInfos) buildModification();
        generatorCreationInfos.setEquipmentId("idGeneratorEmptyPoints");
        generatorCreationInfos.setReactiveCapabilityCurve(true);
        generatorCreationInfos.setReactiveCapabilityCurvePoints(List.of());

        AbstractModification modification = generatorCreationInfos.toModification();
        Network network = getNetwork();
        NetworkModificationException exception = assertThrows(NetworkModificationException.class, () -> modification.check(network));
        assertEquals("An error occurred while creating the generator : Generator 'idGeneratorEmptyPoints' : reactive capability curve points are not set", exception.getMessage());
    }

    @Override
    protected void testCreationModificationMessage(ModificationInfos modificationInfos) throws Exception {
        assertEquals("GENERATOR_CREATION", modificationInfos.getMessageType());
        Map<String, String> createdValues = mapper.readValue(modificationInfos.getMessageValues(), new TypeReference<>() { });
        assertEquals("idGenerator2", createdValues.get("equipmentId"));
    }
}
