/**
 * Copyright (c) 2024, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.modifications;

import com.fasterxml.jackson.core.type.TypeReference;
import com.powsybl.commons.PowsyblException;
import com.powsybl.commons.report.ReportNode;
import com.powsybl.iidm.network.Generator;
import com.powsybl.iidm.network.Network;
import com.powsybl.iidm.network.ValidationException;
import org.gridsuite.modification.dto.GeneratorCreationInfos;
import org.gridsuite.modification.dto.ModificationInfos;
import org.gridsuite.modification.error.NetworkModificationException;
import org.gridsuite.modification.modifications.utils.factories.EquipmentCreationInfosFactory;
import org.gridsuite.modification.report.NetworkModificationReportResourceBundle;
import org.gridsuite.modification.utils.NetworkCreation;
import org.junit.jupiter.api.Test;

import java.util.Map;
import java.util.UUID;

import static org.gridsuite.modification.error.NetworkModificationExceptionType.*;
import static org.gridsuite.modification.modifications.utils.factories.FactoriesConstants.PROPERTY_NAME;
import static org.gridsuite.modification.modifications.utils.factories.FactoriesConstants.PROPERTY_VALUE;
import static org.gridsuite.modification.utils.TestUtils.assertLogMessage;
import static org.junit.jupiter.api.Assertions.*;

/**
 * @author Ayoub LABIDI <ayoub.labidi at rte-france.com>
 */
class GeneratorCreationInNodeBreakerTest extends AbstractNetworkModificationTest {

    @Override
    protected Network createNetwork(UUID networkUuid) {
        return NetworkCreation.createWithSingleVariant(networkUuid, true);
    }

    @Override
    protected ModificationInfos buildModification() {
        return EquipmentCreationInfosFactory.buildGeneratorCreationInNodeBreaker();
    }

    @Override
    protected void assertAfterNetworkModificationApplication() {
        assertNotNull(getNetwork().getGenerator("idGenerator1"));
        assertEquals(1, getNetwork().getVoltageLevel("v2").getGeneratorStream()
                .filter(transformer -> transformer.getId().equals("idGenerator1")).count());
        assertEquals(PROPERTY_VALUE, getNetwork().getGenerator("idGenerator1").getProperty(PROPERTY_NAME));
        Generator generator = getNetwork().getGenerator("idGenerator1");
        assertEquals(225.0, generator.getRegulatingTargetV());
        assertTrue(Double.isNaN(generator.getLocalTargetV()));
    }

    @Override
    protected void checkModification() {
        Network network = getNetwork();
        // invalid Generator id
        GeneratorCreationInfos generatorCreationInfos = (GeneratorCreationInfos) buildModification();
        generatorCreationInfos.setEquipmentId("");
        GeneratorCreation generatorCreation = (GeneratorCreation) generatorCreationInfos.toModification();
        PowsyblException exception = assertThrows(PowsyblException.class, () -> generatorCreation.apply(network));
        assertEquals("Invalid id ''", exception.getMessage());

        // not found voltage level
        generatorCreationInfos.setEquipmentId("idGenerator1");
        generatorCreationInfos.setVoltageLevelId("notFoundVoltageLevelId");
        GeneratorCreation generatorCreation1 = (GeneratorCreation) generatorCreationInfos.toModification();
        exception = assertThrows(NetworkModificationException.class, () -> generatorCreation1.check(network));
        assertEquals(VOLTAGE_LEVEL_NOT_FOUND.getMessage() + " : notFoundVoltageLevelId", exception.getMessage());

        // not found busbar section
        generatorCreationInfos.setVoltageLevelId("v2");
        generatorCreationInfos.setBusOrBusbarSectionId("notFoundBusbarSection");
        GeneratorCreation generatorCreation2 = (GeneratorCreation) generatorCreationInfos.toModification();
        exception = assertThrows(NetworkModificationException.class, () -> generatorCreation2.check(network));
        assertEquals(BUSBAR_SECTION_NOT_FOUND.getMessage() + " : notFoundBusbarSection", exception.getMessage());

        // invalid min active power
        generatorCreationInfos.setVoltageLevelId("v2");

        generatorCreationInfos.setBusOrBusbarSectionId("1B");
        generatorCreationInfos.setMinP(Double.NaN);
        GeneratorCreation generatorCreation3 = (GeneratorCreation) generatorCreationInfos.toModification();
        exception = assertThrows(ValidationException.class, () -> generatorCreation3.apply(network));
        assertEquals("Generator 'idGenerator1': invalid value (NaN) for minimum P", exception.getMessage());

        // invalid min max reactive limit
        generatorCreationInfos.setMinP(0.0);
        generatorCreationInfos.setReactiveCapabilityCurve(false);
        generatorCreationInfos.setMinQ(Double.NaN);
        GeneratorCreation generatorCreation4 = (GeneratorCreation) generatorCreationInfos.toModification();

        exception = assertThrows(NetworkModificationException.class, () -> generatorCreation4.check(network));
        assertEquals(CREATE_GENERATOR_ERROR.getMessage() + " : Generator 'idGenerator1' : minimum reactive power is not set", exception.getMessage());

        generatorCreationInfos.setMinQ(0.0);
        generatorCreationInfos.setReactiveCapabilityCurve(false);
        generatorCreationInfos.setMaxQ(Double.NaN);
        GeneratorCreation generatorCreation5 = (GeneratorCreation) generatorCreationInfos.toModification();

        exception = assertThrows(NetworkModificationException.class, () -> generatorCreation5.check(network));
        assertEquals(CREATE_GENERATOR_ERROR.getMessage() + " : Generator 'idGenerator1' : maximum reactive power is not set", exception.getMessage());

        generatorCreationInfos.setReactiveCapabilityCurve(false);
        generatorCreationInfos.setMinQ(200.);
        generatorCreationInfos.setMaxQ(100.);
        GeneratorCreation generatorCreation6 = (GeneratorCreation) generatorCreationInfos.toModification();

        exception = assertThrows(NetworkModificationException.class, () -> generatorCreation6.check(network));
        assertEquals(CREATE_GENERATOR_ERROR.getMessage() + " : Generator 'idGenerator1' : maximum reactive power is expected to be greater than "
                + "or equal to minimum reactive power", exception.getMessage());

        // invalid reactive capability curve limit
        generatorCreationInfos.setMinQ(20.0);
        generatorCreationInfos.setReactiveCapabilityCurve(true);
        generatorCreationInfos.getReactiveCapabilityCurvePoints().getFirst().setP(Double.NaN);
        GeneratorCreation generatorCreation7 = (GeneratorCreation) generatorCreationInfos.toModification();

        exception = assertThrows(NetworkModificationException.class, () -> generatorCreation7.check(network));
        assertEquals(CREATE_GENERATOR_ERROR.getMessage() + " : Generator 'idGenerator1' : P is not set in a reactive capability curve limits point", exception.getMessage());

        // // try to create an existing generator
        generatorCreationInfos.setEquipmentId("v5generator");
        GeneratorCreation generatorCreation8 = (GeneratorCreation) generatorCreationInfos.toModification();
        exception = assertThrows(NetworkModificationException.class, () -> generatorCreation8.check(network));
        assertEquals(GENERATOR_ALREADY_EXISTS.getMessage() + " : v5generator", exception.getMessage());

        GeneratorCreationInfos generatorCreationInfos1 = GeneratorCreationInfos.builder()
            .equipmentId("v4Generator")
            .voltageLevelId("v2")
            .busOrBusbarSectionId("1B")
            .reactiveCapabilityCurve(false)
            .minQ(0.0)
            .maxQ(20.0)
            .droop(101f)
            .build();
        GeneratorCreation generatorCreation9 = (GeneratorCreation) generatorCreationInfos1.toModification();
        String message = assertThrows(NetworkModificationException.class,
            () -> generatorCreation9.check(network)).getMessage();
        assertEquals(CREATE_GENERATOR_ERROR.getMessage() + " : Generator 'v4Generator' : must have Droop between 0 and 100", message);

        GeneratorCreationInfos generatorCreationInfos2 = GeneratorCreationInfos.builder()
            .equipmentId("v4Generator")
            .voltageLevelId("v2")
            .busOrBusbarSectionId("1B")
            .reactiveCapabilityCurve(false)
            .minQ(0.0)
            .maxQ(20.0)
            .droop(-1f)
            .build();
        GeneratorCreation generatorCreation10 = (GeneratorCreation) generatorCreationInfos2.toModification();
        message = assertThrows(NetworkModificationException.class,
            () -> generatorCreation10.check(network)).getMessage();
        assertEquals(CREATE_GENERATOR_ERROR.getMessage() + " : Generator 'v4Generator' : must have Droop between 0 and 100", message);

        GeneratorCreationInfos generatorCreationInfos3 = GeneratorCreationInfos.builder()
            .equipmentId("v4Generator")
            .voltageLevelId("v2")
            .busOrBusbarSectionId("1B")
            .reactiveCapabilityCurve(false)
            .minQ(0.0)
            .maxQ(20.0)
            .targetV(-100d)
            .build();
        GeneratorCreation generatorCreation11 = (GeneratorCreation) generatorCreationInfos3.toModification();
        message = assertThrows(NetworkModificationException.class,
            () -> generatorCreation11.check(network)).getMessage();
        assertEquals(CREATE_GENERATOR_ERROR.getMessage() + " : Generator 'v4Generator' : can not have a negative value for Target Voltage", message);

        GeneratorCreationInfos generatorCreationInfos4 = GeneratorCreationInfos.builder()
            .equipmentId("v4Generator")
            .voltageLevelId("v2")
            .busOrBusbarSectionId("1B")
            .reactiveCapabilityCurve(false)
            .minQ(0.0)
            .maxQ(20.0)
            .ratedS(-100d)
            .build();
        GeneratorCreation generatorCreation12 = (GeneratorCreation) generatorCreationInfos4.toModification();
        message = assertThrows(NetworkModificationException.class,
            () -> generatorCreation12.check(network)).getMessage();
        assertEquals(CREATE_GENERATOR_ERROR.getMessage() + " : Generator 'v4Generator' : can not have a negative value for Rated apparent power", message);
    }

    @Test
    void testCreateWithShortCircuitErrors() {
        // invalid short circuit transient reactance
        GeneratorCreationInfos generatorCreationInfos = (GeneratorCreationInfos) buildModification();
        generatorCreationInfos.setDirectTransX(Double.NaN);

        ReportNode report = generatorCreationInfos.createSubReportNode(ReportNode.newRootReportNode()
                .withResourceBundles(NetworkModificationReportResourceBundle.BASE_NAME)
                .withMessageTemplate("test").build());
        generatorCreationInfos.toModification().apply(getNetwork(), report);
        assertLogMessage("cannot add short-circuit extension on generator with id=idGenerator1 : Undefined directTransX", "network.modification.ShortCircuitExtensionAddError", report);
    }

    @Override
    protected void testCreationModificationMessage(ModificationInfos modificationInfos) throws Exception {
        assertEquals("GENERATOR_CREATION", modificationInfos.getMessageType());
        Map<String, String> updatedValues = mapper.readValue(modificationInfos.getMessageValues(), new TypeReference<>() { });
        assertEquals("idGenerator1", updatedValues.get("equipmentId"));
    }
}
