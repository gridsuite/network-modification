/**
 * Copyright (c) 2025, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.modifications.tabularcreations;

import com.fasterxml.jackson.core.type.TypeReference;
import com.powsybl.commons.report.ReportNode;
import com.powsybl.iidm.network.Network;
import com.powsybl.iidm.network.extensions.ConnectablePosition;
import org.gridsuite.modification.ModificationType;
import org.gridsuite.modification.dto.*;
import org.gridsuite.modification.dto.tabular.TabularCreationInfos;
import org.gridsuite.modification.modifications.AbstractNetworkModificationTest;
import org.gridsuite.modification.modifications.utils.factories.TabularModificationInfosFactory;
import org.gridsuite.modification.report.NetworkModificationReportResourceBundle;
import org.gridsuite.modification.utils.NetworkCreation;
import org.junit.jupiter.api.Test;

import java.time.Instant;
import java.util.List;
import java.util.Map;
import java.util.UUID;

import static org.gridsuite.modification.utils.TestUtils.assertLogMessage;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;

/**
 * @author Hugo Marcellin <hugo.marcelin at rte-france.com>
 */
class ShuntCompensatorCreationsTest extends AbstractNetworkModificationTest {
    @Override
    protected Network createNetwork(UUID networkUuid) {
        return NetworkCreation.create(networkUuid, true);
    }

    @Override
    protected ModificationInfos buildModification() {
        return TabularModificationInfosFactory.buildShuntCompensatorCreations();
    }

    @Test
    void testAllModificationsHaveSucceeded() {
        List<ModificationInfos> creations = List.of(
                ShuntCompensatorCreationInfos.builder()
                        .equipmentId("id1").equipmentName("name1").voltageLevelId("v1").busOrBusbarSectionId("1.1")
                        .connectionName("feederId1").connectionDirection(ConnectablePosition.Direction.TOP).connectionPosition(100).terminalConnected(true)
                        .sectionCount(1).maximumSectionCount(1)
                        .shuntCompensatorType(ShuntCompensatorType.CAPACITOR).maxSusceptance(2.)
                        .date(Instant.now())
                        .build()
        );

        ModificationInfos creationInfos = TabularCreationInfos.builder()
                .modificationType(ModificationType.SHUNT_COMPENSATOR_CREATION)
                .modifications(creations)
                .date(Instant.now())
                .build();
        ReportNode reportNode = creationInfos.createSubReportNode(ReportNode.newRootReportNode()
                .withResourceBundles(NetworkModificationReportResourceBundle.BASE_NAME)
                .withMessageTemplate("test").build());
        creationInfos.toModification().apply(getNetwork(), reportNode);
        assertLogMessage("Tabular creation: 1 shunt compensator have been created", "network.modification.tabular.creation", reportNode);
        assertLogMessage("Creation of id1", "network.modification.tabular.creation.equipmentId", reportNode);
    }

    @Test
    void testAllModificationsHaveFailed() {
        List<ModificationInfos> creations = List.of(
                ShuntCompensatorCreationInfos.builder()
                        .equipmentId("id1").equipmentName("name1").voltageLevelId("v1").busOrBusbarSectionId("1.1")
                        .connectionName("feederId1").connectionDirection(ConnectablePosition.Direction.TOP).connectionPosition(100).terminalConnected(true)
                        .sectionCount(15).maximumSectionCount(1)
                        .shuntCompensatorType(ShuntCompensatorType.CAPACITOR).maxSusceptance(2.)
                        .build()
        );
        ModificationInfos creationInfos = TabularCreationInfos.builder()
                .modificationType(ModificationType.SHUNT_COMPENSATOR_CREATION)
                .modifications(creations)
                .build();
        ReportNode reportNode = creationInfos.createSubReportNode(ReportNode.newRootReportNode()
                .withResourceBundles(NetworkModificationReportResourceBundle.BASE_NAME)
                .withMessageTemplate("test").build());
        creationInfos.toModification().apply(getNetwork(), reportNode);
        assertLogMessage("Tabular creation: No shunt compensator have been created", "network.modification.tabular.creation.error", reportNode);
        assertLogMessage("Creation errors", "network.modification.tabular.creation.error.equipmentError", reportNode);
    }

    @Override
    protected void assertAfterNetworkModificationApplication() {
        assertNotNull(getNetwork().getShuntCompensator("id1"));
        assertNotNull(getNetwork().getShuntCompensator("id2"));
        assertNotNull(getNetwork().getShuntCompensator("id3"));
        assertNotNull(getNetwork().getShuntCompensator("id4"));
        assertNotNull(getNetwork().getShuntCompensator("id5"));
    }

    @Override
    protected void checkModification() {
    }

    @Override
    protected void testCreationModificationMessage(ModificationInfos modificationInfos) throws Exception {
        assertEquals(ModificationType.TABULAR_CREATION.name(), modificationInfos.getMessageType());
        Map<String, String> createdValues = mapper.readValue(modificationInfos.getMessageValues(), new TypeReference<>() {
        });
        assertEquals(ModificationType.SHUNT_COMPENSATOR_CREATION.name(), createdValues.get("tabularCreationType"));
    }

    @Test
    void testCheckCreationConflict() {
        var shuntCreation = ShuntCompensatorCreationInfos
                .builder()
                .equipmentId("id1").equipmentName("name1").voltageLevelId("v1").busOrBusbarSectionId("1.1")
                .connectionName("feederId1").connectionDirection(ConnectablePosition.Direction.TOP).connectionPosition(100).terminalConnected(true)
                .sectionCount(1).maximumSectionCount(1)
                .shuntCompensatorType(ShuntCompensatorType.REACTOR)
                .maxQAtNominalV(1.0)
                .maxSusceptance(10.0)
                .build();

        var shuntCreation2 = ShuntCompensatorCreationInfos
                .builder()
                .equipmentId("id2").equipmentName("name2").voltageLevelId("v1").busOrBusbarSectionId("1.1")
                .connectionName("feederId2").connectionDirection(ConnectablePosition.Direction.TOP).connectionPosition(101).terminalConnected(true)
                .sectionCount(1).maximumSectionCount(1)
                .shuntCompensatorType(ShuntCompensatorType.REACTOR)
                .maxSusceptance(20.0)
                .build();

        var shuntCreation3 = ShuntCompensatorCreationInfos
                .builder()
                .equipmentId("id3").equipmentName("name3").voltageLevelId("v1").busOrBusbarSectionId("1.1")
                .connectionName("feederId3").connectionDirection(ConnectablePosition.Direction.TOP).connectionPosition(103).terminalConnected(true)
                .sectionCount(1).maximumSectionCount(1)
                .maxQAtNominalV(1.0)
                .maxSusceptance(20.0)
                .build();

        var tabularCreationInfos = TabularCreationInfos
                .builder()
                .modificationType(ModificationType.SHUNT_COMPENSATOR_CREATION)
                .modifications(List.of(shuntCreation, shuntCreation2, shuntCreation3))
                .build();

        ReportNode reportNode = tabularCreationInfos.createSubReportNode(ReportNode.newRootReportNode()
                .withResourceBundles(NetworkModificationReportResourceBundle.BASE_NAME)
                .withMessageTemplate("test").build());
        tabularCreationInfos.toModification().apply(getNetwork(), reportNode);

        assertLogMessage("Tabular creation: Input for maximum susceptance has been ignored since it is not possible to simultaneously set type, maximum reactive power and maximum susceptance for "
                + "shunt compensator with id id1",
                "network.modification.tabular.creation.shuntCompensator.maxSusceptanceIgnored.1", reportNode);
        assertLogMessage("Tabular creation: Input for maximum susceptance has been ignored since it is not possible to simultaneously set type and maximum susceptance for shunt compensator with "
                + "id id2",
                "network.modification.tabular.creation.shuntCompensator.maxSusceptanceIgnored.2", reportNode);
        assertLogMessage("Tabular creation: Input for maximum susceptance has been ignored since it is not possible to simultaneously set maximum reactive power and maximum susceptance for shunt "
                + "compensator with id id3",
                "network.modification.tabular.creation.shuntCompensator.maxSusceptanceIgnored.3", reportNode);

    }

}
