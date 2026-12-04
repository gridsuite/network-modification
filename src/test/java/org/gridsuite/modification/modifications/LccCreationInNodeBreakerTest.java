/**
 * Copyright (c) 2024, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.modifications;

import com.fasterxml.jackson.core.type.TypeReference;
import com.powsybl.iidm.network.HvdcLine;
import com.powsybl.iidm.network.LccConverterStation;
import com.powsybl.iidm.network.Network;
import org.gridsuite.modification.dto.LccConverterStationCreationInfos;
import org.gridsuite.modification.dto.LccCreationInfos;
import org.gridsuite.modification.dto.ModificationInfos;
import org.gridsuite.modification.error.NetworkModificationException;
import org.gridsuite.modification.modifications.utils.factories.EquipmentCreationInfosFactory;
import org.gridsuite.modification.utils.NetworkCreation;

import java.util.Map;
import java.util.UUID;

import static org.gridsuite.modification.error.NetworkModificationExceptionType.VOLTAGE_LEVEL_NOT_FOUND;
import static org.gridsuite.modification.modifications.utils.factories.FactoriesConstants.PROPERTY_NAME;
import static org.gridsuite.modification.modifications.utils.factories.FactoriesConstants.PROPERTY_VALUE;
import static org.junit.jupiter.api.Assertions.*;

/**
 * @author Ghazwa Rehili <ghazwa.rehili at rte-france.com>
 */
class LccCreationInNodeBreakerTest extends AbstractNetworkModificationTest {

    @Override
    protected Network createNetwork(UUID networkUuid) {
        return NetworkCreation.create(networkUuid, true);
    }

    @Override
    protected ModificationInfos buildModification() {
        return EquipmentCreationInfosFactory.buildLccCreationInNodeBreaker();
    }

    @Override
    protected void assertAfterNetworkModificationApplication() {
        assertNotNull(getNetwork().getHvdcLine("lcc1"));
        assertEquals(1, getNetwork().getVoltageLevel("v1").getLccConverterStationStream()
                .filter(converterStation -> converterStation.getId().equals("lcc1Station1Id")).count());
        assertEquals(1, getNetwork().getVoltageLevel("v2").getLccConverterStationStream()
                .filter(converterStation -> converterStation.getId().equals("lcc2Station2Id")).count());
        HvdcLine hvdcLine = getNetwork().getHvdcLine("lcc1");
        assertEquals(HvdcLine.ConvertersMode.SIDE_1_INVERTER_SIDE_2_RECTIFIER, hvdcLine.getConvertersMode());
        assertEquals(39, hvdcLine.getNominalV(), 0);
        assertEquals(4, hvdcLine.getR(), 0);
        assertEquals(5, hvdcLine.getActivePowerSetpoint(), 0);
        assertEquals(56, hvdcLine.getMaxP(), 0);
        assertEquals(PROPERTY_VALUE, hvdcLine.getProperty(PROPERTY_NAME));
        LccConverterStation lccConverterStation1 = (LccConverterStation) hvdcLine.getConverterStation1();
        assertNotNull(lccConverterStation1);
        assertEquals(40, lccConverterStation1.getLossFactor(), 0);
        assertEquals(1, lccConverterStation1.getPowerFactor(), 0);
        assertEquals("v1", lccConverterStation1.getTerminal().getVoltageLevel().getId());
        LccConverterStation lccConverterStation2 = (LccConverterStation) hvdcLine.getConverterStation2();
        assertNotNull(lccConverterStation2);
        assertEquals(40, lccConverterStation2.getLossFactor(), 0);
        assertEquals(1, lccConverterStation2.getPowerFactor(), 0);
        assertEquals("v2", lccConverterStation2.getTerminal().getVoltageLevel().getId());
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
        // not found voltage level
        lccCreationInfos.setEquipmentId("lccId");
        LccConverterStationCreationInfos converterStationCreationInfos = EquipmentCreationInfosFactory.buildConverterStation1WithShuntCompensatorsOnSideNodeBreaker();
        converterStationCreationInfos.setVoltageLevelId("notFoundVoltageLevelId");
        lccCreationInfos.setConverterStation2(converterStationCreationInfos);
        LccCreation lccCreation = (LccCreation) lccCreationInfos.toModification();
        Network network = getNetwork();
        NetworkModificationException exception = assertThrows(NetworkModificationException.class, () -> lccCreation.check(network));
        assertEquals(new NetworkModificationException(VOLTAGE_LEVEL_NOT_FOUND, "notFoundVoltageLevelId").getMessage(), exception.getMessage());
    }

}
