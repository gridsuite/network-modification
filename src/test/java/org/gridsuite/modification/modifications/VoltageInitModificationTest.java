/**
 * Copyright (c) 2024, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.modifications;

import com.powsybl.commons.report.ReportNode;
import com.powsybl.iidm.network.*;
import com.powsybl.iidm.network.extensions.ConnectablePosition;
import com.powsybl.iidm.network.regulation.RegulationMode;
import org.gridsuite.modification.dto.*;
import org.gridsuite.modification.modifications.utils.factories.EquipmentModificatonInfosFactory;
import org.gridsuite.modification.report.NetworkModificationReportResourceBundle;
import org.gridsuite.modification.utils.NetworkCreation;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.Map;
import java.util.UUID;

import static org.gridsuite.modification.utils.NetworkUtil.createGenerator;
import static org.gridsuite.modification.utils.NetworkUtil.createSwitch;
import static org.gridsuite.modification.utils.TestUtils.assertLogMessage;
import static org.gridsuite.modification.utils.TestUtils.testReportNode;
import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * @author Franck Lecuyer <franck.lecuyer at rte-france.com>
 * @author Ayoub LABIDI <ayoub.labidi at rte-france.com>
 */
class VoltageInitModificationTest extends AbstractNetworkModificationTest {
    @Override
    protected Network createNetwork(UUID networkUuid) {
        Network network = NetworkCreation.create(networkUuid, true);

        VoltageLevel v2 = network.getVoltageLevel("v2");
        createGenerator(v2, "newGen", 18, 45., 1.0, "feederNewGen", 50, ConnectablePosition.Direction.TOP);
        createSwitch(v2, "dNewGen", null, SwitchKind.DISCONNECTOR, true, false, false, 0, 19);
        createSwitch(v2, "brNewGen", null, SwitchKind.BREAKER, true, false, false, 18, 19);

        Generator newGen = network.getGenerator("newGen");
        newGen.setLocalTargetV(224.)
            .newVoltageRegulation()
            .withMode(RegulationMode.VOLTAGE)
            .withRegulating(true)
            .build();

        ThreeWindingsTransformer transformer = network.getThreeWindingsTransformer("trf6");
        transformer.getLeg2().newRatioTapChanger()
            .setLowTapPosition(0)
            .setTapPosition(1)
            .setLoadTapChangingCapabilities(false)
            .newVoltageRegulation()
                .withMode(RegulationMode.VOLTAGE)
                .withRegulating(false)
                .withTargetDeadband(1.0)
                .withTargetValue(220.0)
                .add()
            .beginStep()
            .setR(39.78473)
            .setX(39.784725)
            .setG(0.0)
            .setB(0.0)
            .setRho(1.0)
            .endStep()
            .beginStep()
            .setR(39.78474)
            .setX(39.784726)
            .setG(0.0)
            .setB(0.0)
            .setRho(1.0)
            .endStep()
            .beginStep()
            .setR(39.78475)
            .setX(39.784727)
            .setG(0.0)
            .setB(0.0)
            .setRho(1.0)
            .endStep()
            .add();

        network.getShuntCompensator("v2shunt").setSectionCount(1);
        network.getShuntCompensator("v5shunt").setSectionCount(0);
        network.getShuntCompensator("v6shunt").setSectionCount(0);

        return network;
    }

    @Override
    protected ModificationInfos buildModification() {
        return EquipmentModificatonInfosFactory.buildVoltageInitModification();
    }

    private ReportNode testVoltageInitShunt(String shuntCompensatorId, int currentSectionCount, Integer sectionCount, Boolean connect) {
        setNetwork(createNetwork(getNetworkId()));
        getNetwork().getShuntCompensator(shuntCompensatorId).setSectionCount(currentSectionCount);

        VoltageInitModificationInfos modification = VoltageInitModificationInfos.builder()
            .stashed(false)
            .generators(List.of())
            .batteries(List.of())
            .transformers(List.of())
            .staticVarCompensators(List.of())
            .vscConverterStations(List.of())
            .buses(List.of())
            .shuntCompensators(List.of(
                VoltageInitShuntCompensatorModificationInfos.builder()
                    .shuntCompensatorId(shuntCompensatorId)
                    .sectionCount(sectionCount)
                    .connect(connect)
                    .build()))
            .build();
        ReportNode report = modification.createSubReportNode(ReportNode.newRootReportNode()
                .withResourceBundles(NetworkModificationReportResourceBundle.BASE_NAME)
                .withMessageTemplate("test").build());
        modification.toModification().apply(getNetwork(), report);
        return report;
    }

    @Test
    void testVoltageInitConnectedSectionCountNull() {
        ReportNode report = testVoltageInitShunt("v2shunt", 0, null, false);
        assertLogMessage("Section count value is undefined", "network.modification.shuntCompensatorSectionCountUndefined", report);
    }

    @Test
    void testVoltageInitConnectedCurrentSection0Section0() throws Exception {
        ReportNode report = testVoltageInitShunt("v2shunt", 1, 0, false);
        testReportNode(report, "/report/voltage-init-modification-0-section-count-for-shunt.txt");
    }

    @Test
    void testVoltageInitDisconnectedConnectNull() {
        ReportNode report = testVoltageInitShunt("v5shunt", 0, 0, null);
        assertLogMessage("Connect value is undefined", "network.modification.shuntCompensatorConnectUndefined", report);
    }

    @Test
    void testVoltageInitDisconnectedCurrentSection0Section2() {
        ReportNode report = testVoltageInitShunt("v5shunt", 0, 2, true);
        assertLogMessage("Shunt compensator reconnected", "network.modification.shuntCompensatorReconnected", report);
        assertLogMessage("Section count : 0 → 2", "network.modification.fieldModification", report);
        assertEquals(2, getNetwork().getShuntCompensator("v5shunt").getSectionCount());
    }

    @Test
    void testVoltageInitDisconnectedCurrentSection1Section1() {
        ReportNode report = testVoltageInitShunt("v5shunt", 1, 1, true);
        assertLogMessage("Shunt compensator reconnected", "network.modification.shuntCompensatorReconnected", report);
        assertEquals(1, getNetwork().getShuntCompensator("v5shunt").getSectionCount());
    }

    @Test
    void testMapMessageValues() {
        ModificationInfos modifications = buildModification();
        Map<String, String> values = modifications.getMapMessageValues();
        assertEquals("rootNetwork1", values.get("rootNetworkName"));
        assertEquals("node1", values.get("nodeName"));
    }

    @Override
    protected void assertAfterNetworkModificationApplication() {
        assertEquals(10., getNetwork().getGenerator("idGenerator").getLocalTargetQ(), 0.001);
        assertEquals(226., getNetwork().getGenerator("newGen").getRegulatingTargetV(), 0.001);
        assertEquals(225., getNetwork().getBattery("v1Battery").getLocalTargetQ(), 0.001);
        assertEquals(226., getNetwork().getBattery("v2Battery").getRegulatingTargetV(), 0.001);
        assertEquals(2, getNetwork().getTwoWindingsTransformer("trf1").getRatioTapChanger().getTapPosition());
        assertEquals(223, getNetwork().getTwoWindingsTransformer("trf1").getRatioTapChanger().getVoltageRegulation().getTargetValue(), 0.001);
        assertEquals(2, getNetwork().getThreeWindingsTransformer("trf6").getLeg2().getRatioTapChanger().getTapPosition());
        assertEquals(220., getNetwork().getThreeWindingsTransformer("trf6").getLeg2().getRatioTapChanger().getVoltageRegulation().getTargetValue(), 0.001);
        assertEquals(50., getNetwork().getStaticVarCompensator("v5Compensator").getRegulatingTargetQ(), 0.001);
        assertEquals(372., getNetwork().getStaticVarCompensator("v6Compensator").getRegulatingTargetV(), 0.001);
        assertEquals(23., getNetwork().getVscConverterStation("v2vsc").getRegulatingTargetQ(), 0.001);
        assertEquals(560., getNetwork().getVscConverterStation("v2vsc").getRegulatingTargetV(), 0.001);
        assertEquals(1, getNetwork().getShuntCompensator("v2shunt").getSectionCount());
        assertEquals(230., getNetwork().getShuntCompensator("v2shunt").getRegulatingTargetV(), 0.001);
        assertEquals(0, getNetwork().getShuntCompensator("v5shunt").getSectionCount());
        assertEquals(221., getNetwork().getShuntCompensator("v5shunt").getRegulatingTargetV(), 0.001);
        assertEquals(1, getNetwork().getShuntCompensator("v6shunt").getSectionCount());
        assertEquals(230., getNetwork().getBusView().getBus("v1_0").getV(), 0.001);
        assertEquals(0.5, getNetwork().getBusView().getBus("v1_0").getAngle(), 0.001);
    }

    @Override
    protected void checkModification() {
    }
}
