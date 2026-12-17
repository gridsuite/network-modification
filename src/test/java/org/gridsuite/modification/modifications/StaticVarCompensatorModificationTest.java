/**
 * Copyright (c) 2026, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.modifications;

import com.powsybl.commons.report.PowsyblCoreReportResourceBundle;
import com.powsybl.commons.report.ReportConstants;
import com.powsybl.commons.report.ReportNode;
import com.powsybl.commons.report.TypedValue;
import com.powsybl.iidm.network.Network;
import com.powsybl.iidm.network.StaticVarCompensator;
import com.powsybl.iidm.network.extensions.StandbyAutomaton;
import com.powsybl.iidm.network.extensions.StandbyAutomatonAdder;
import org.gridsuite.modification.dto.*;
import org.gridsuite.modification.error.NetworkModificationException;
import org.gridsuite.modification.report.NetworkModificationReportResourceBundle;
import org.gridsuite.modification.utils.NetworkCreation;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.UUID;

import static org.gridsuite.modification.error.NetworkModificationExceptionType.STATIC_VAR_COMPENSATOR_NOT_FOUND;
import static org.junit.jupiter.api.Assertions.*;

/**
 * @author Ghazwa Rehili <ghazwa.rehili at rte-france.com>
 */
class StaticVarCompensatorModificationTest extends AbstractInjectionModificationTest {
    private static final String SVC_ID = "v3Compensator";
    private static final String PROPERTY_NAME = "property-name";
    private static final String PROPERTY_VALUE = "property-value";

    @Override
    protected Network createNetwork(UUID networkUuid) {
        return NetworkCreation.create(networkUuid, true);
    }

    @Override
    protected ModificationInfos buildModification() {
        return StaticVarCompensatorModificationInfos.builder()
                .equipmentId(SVC_ID)
                .equipmentName(new AttributeModification<>("newName", OperationType.SET))
                .minSusceptance(new AttributeModification<>(1., OperationType.SET))
                .maxSusceptance(new AttributeModification<>(40., OperationType.SET))
                .regulationMode(new AttributeModification<>(StaticVarCompensator.RegulationMode.REACTIVE_POWER, OperationType.SET))
                .regulating(new AttributeModification<>(true, OperationType.SET))
                .voltageSetpoint(new AttributeModification<>(390., OperationType.SET))
                .reactivePowerSetpoint(new AttributeModification<>(50., OperationType.SET))
                .voltageRegulationType(new AttributeModification<>(VoltageRegulationType.DISTANT, OperationType.SET))
                .regulatingTerminalId(new AttributeModification<>("v3load", OperationType.SET))
                .regulatingTerminalType(new AttributeModification<>("LOAD", OperationType.SET))
                .regulatingTerminalVlId(new AttributeModification<>("v3", OperationType.SET))
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
                .build();
    }

    @Override
    protected void assertAfterNetworkModificationApplication() {
        StaticVarCompensator svc = getSvc();
        assertEquals("newName", svc.getOptionalName().orElseThrow());
        assertEquals(1., svc.getBmin());
        assertEquals(40., svc.getBmax());
        assertEquals(StaticVarCompensator.RegulationMode.REACTIVE_POWER, svc.getRegulationMode());
        assertTrue(svc.isRegulating());
        assertEquals(390., svc.getVoltageSetpoint());
        assertEquals(50., svc.getReactivePowerSetpoint());
        assertEquals("v3load", svc.getRegulatingTerminal().getConnectable().getId());
        assertEquals(PROPERTY_VALUE, svc.getProperty(PROPERTY_NAME));
    }

    @Override
    protected void checkModification() {
        assertCheckFails(StaticVarCompensatorModificationInfos.builder().equipmentId("unknown").build(), STATIC_VAR_COMPENSATOR_NOT_FOUND.getMessage());
        assertCheckFails(builder().maxSusceptance(set(0.)).build(), "maximum susceptance is expected to be greater than or equal to minimum susceptance");
        assertCheckFails(builder().minSusceptance(unset()).build(), "minimum susceptance is not set");
        assertCheckFails(builder().maxSusceptance(unset()).build(), "maximum susceptance is not set");
        assertCheckFails(builder().voltageSetpoint(set(-1.)).build(), "voltage set point");
        assertCheckFails(builder().voltageSetpoint(unset()).build(), "Voltage setpoint is not set");
        assertCheckFails(builder().regulationMode(new AttributeModification<>(null, OperationType.UNSET)).build(), "Regulation mode can not be unset");
        assertCheckFails(builder().regulationMode(new AttributeModification<>(StaticVarCompensator.RegulationMode.REACTIVE_POWER, OperationType.SET))
                .reactivePowerSetpoint(unset()).build(), "Reactive power setpoint is not set");
        assertCheckFails(builder().voltageRegulationType(new AttributeModification<>(VoltageRegulationType.DISTANT, OperationType.SET)).build(),
                "Regulation is set to Distant but regulating terminal is local");
        assertCheckFails(builder().minSusceptance(set(30.)).maxQAtNominalV(set(3800000.)).build(), "maximum susceptance is expected to be greater than or equal to minimum susceptance");
        assertCheckFails(builder().minQAtNominalV(set(20.)).maxQAtNominalV(set(10.)).build(), "maximum Q at nominal voltage is expected to be greater than or equal to minimum Q");
    }

    @Test
    void testQAtNominalVIsConvertedToSusceptance() {
        double nominalV = getSvc().getTerminal().getVoltageLevel().getNominalV();
        builder().minQAtNominalV(set(nominalV * nominalV)).maxQAtNominalV(set(5 * nominalV * nominalV)).build().toModification().apply(getNetwork());
        assertEquals(1., getSvc().getBmin(), 1e-9);
        assertEquals(5., getSvc().getBmax(), 1e-9);
    }

    @Test
    void testSusceptanceTakesPrecedenceOverQAtNominalV() {
        builder().minSusceptance(set(3.)).minQAtNominalV(set(1.)).build().toModification().apply(getNetwork());
        assertEquals(3., getSvc().getBmin());
    }

    @Test
    void testPartialModificationKeepsOtherValues() {
        builder().maxSusceptance(set(35.)).build().toModification().apply(getNetwork());
        StaticVarCompensator svc = getSvc();
        assertEquals(2., svc.getBmin());
        assertEquals(35., svc.getBmax());
        assertEquals(StaticVarCompensator.RegulationMode.VOLTAGE, svc.getRegulationMode());
        assertTrue(svc.isRegulating());
        assertEquals(380., svc.getVoltageSetpoint());
        assertEquals(100., svc.getReactivePowerSetpoint());
        assertEquals(SVC_ID, svc.getRegulatingTerminal().getConnectable().getId());
    }

    @Test
    void testRegulationOff() {
        StaticVarCompensatorModificationInfos infos = builder().regulating(new AttributeModification<>(false, OperationType.SET)).voltageSetpoint(unset()).build();
        infos.toModification().check(getNetwork());
        infos.toModification().apply(getNetwork());
        StaticVarCompensator svc = getSvc();
        assertFalse(svc.isRegulating());
        assertEquals(StaticVarCompensator.RegulationMode.VOLTAGE, svc.getRegulationMode());
        assertTrue(Double.isNaN(svc.getVoltageSetpoint()));
    }

    @Test
    void testRegulationOnFromOff() {
        getSvc().setRegulating(false);
        builder().regulating(new AttributeModification<>(true, OperationType.SET))
                .regulationMode(new AttributeModification<>(StaticVarCompensator.RegulationMode.REACTIVE_POWER, OperationType.SET))
                .reactivePowerSetpoint(set(12.))
                .build().toModification().apply(getNetwork());
        StaticVarCompensator svc = getSvc();
        assertTrue(svc.isRegulating());
        assertEquals(StaticVarCompensator.RegulationMode.REACTIVE_POWER, svc.getRegulationMode());
        assertEquals(12., svc.getReactivePowerSetpoint());
    }

    @Test
    void testDistantThenLocalRegulation() {
        buildModification().toModification().apply(getNetwork());
        assertEquals("v3load", getSvc().getRegulatingTerminal().getConnectable().getId());

        StaticVarCompensatorModificationInfos keepDistant = builder().voltageRegulationType(new AttributeModification<>(VoltageRegulationType.DISTANT, OperationType.SET)).build();
        keepDistant.toModification().check(getNetwork());
        keepDistant.toModification().apply(getNetwork());
        assertEquals("v3load", getSvc().getRegulatingTerminal().getConnectable().getId());

        builder().voltageRegulationType(new AttributeModification<>(VoltageRegulationType.LOCAL, OperationType.SET)).build().toModification().apply(getNetwork());
        assertEquals(SVC_ID, getSvc().getRegulatingTerminal().getConnectable().getId());
    }

    @Test
    void testDistantRegulationWithIncompleteTerminal() {
        assertCheckFails(builder().voltageRegulationType(new AttributeModification<>(VoltageRegulationType.DISTANT, OperationType.SET))
                .regulatingTerminalId(new AttributeModification<>("v3load", OperationType.SET)).build(),
                "Regulation is set to Distant but regulating terminal information are incomplete");
    }

    @Test
    void testRegulationModeWithStandbyAutomaton() {
        getSvc().newExtension(StandbyAutomatonAdder.class)
                .withB0(5.)
                .withStandbyStatus(true)
                .withLowVoltageSetpoint(370.)
                .withHighVoltageSetpoint(390.)
                .withLowVoltageThreshold(360.)
                .withHighVoltageThreshold(400.)
                .add();
        assertCheckFails(builder().regulationMode(new AttributeModification<>(StaticVarCompensator.RegulationMode.REACTIVE_POWER, OperationType.SET)).build(),
                "Standby is only supported in Voltage Regulation mode");
    }

    @Test
    void testAddStandbyAutomaton() {
        StaticVarCompensatorModificationInfos infos = builder()
                .standbyAutomatonOn(new AttributeModification<>(true, OperationType.SET))
                .standby(new AttributeModification<>(true, OperationType.SET))
                .b0(set(5.))
                .lowVoltageSetpoint(set(370.))
                .highVoltageSetpoint(set(390.))
                .lowVoltageThreshold(set(360.))
                .highVoltageThreshold(set(400.))
                .build();
        infos.toModification().check(getNetwork());
        infos.toModification().apply(getNetwork());
        StandbyAutomaton standbyAutomaton = getSvc().getExtension(StandbyAutomaton.class);
        assertNotNull(standbyAutomaton);
        assertTrue(standbyAutomaton.isStandby());
        assertEquals(5., standbyAutomaton.getB0());
        assertEquals(370., standbyAutomaton.getLowVoltageSetpoint());
        assertEquals(390., standbyAutomaton.getHighVoltageSetpoint());
        assertEquals(360., standbyAutomaton.getLowVoltageThreshold());
        assertEquals(400., standbyAutomaton.getHighVoltageThreshold());
    }

    @Test
    void testAddStandbyAutomatonWithQ0() {
        double nominalV = getSvc().getTerminal().getVoltageLevel().getNominalV();
        builder().standbyAutomatonOn(new AttributeModification<>(true, OperationType.SET))
                .standby(new AttributeModification<>(false, OperationType.SET))
                .q0(set(3 * nominalV * nominalV))
                .lowVoltageSetpoint(set(370.))
                .highVoltageSetpoint(set(390.))
                .lowVoltageThreshold(set(360.))
                .highVoltageThreshold(set(400.))
                .build().toModification().apply(getNetwork());
        StandbyAutomaton standbyAutomaton = getSvc().getExtension(StandbyAutomaton.class);
        assertFalse(standbyAutomaton.isStandby());
        assertEquals(3., standbyAutomaton.getB0(), 1e-9);
    }

    @Test
    void testAddStandbyAutomatonWithMissingFields() {
        assertStandbyAutomatonNotCreated(completeStandbyAutomaton().highVoltageThreshold(null).build(),
                "High voltage threshold");
        assertStandbyAutomatonNotCreated(completeStandbyAutomaton().b0(null).build(),
                "Fixed part of susceptance");
        assertStandbyAutomatonNotCreated(completeStandbyAutomaton().standby(null).build(),
                "Standby");
        assertStandbyAutomatonNotCreated(builder().standbyAutomatonOn(new AttributeModification<>(true, OperationType.SET)).build(),
                "Standby, Fixed part of susceptance, Low voltage set point, High voltage set point, Low voltage threshold, High voltage threshold");
    }

    @Test
    void testModifyStandbyAutomatonFieldsWithoutExtension() {
        assertStandbyAutomatonNotCreated(builder().lowVoltageSetpoint(set(370.)).build(),
                "Standby, Fixed part of susceptance, High voltage set point, Low voltage threshold, High voltage threshold");
        assertStandbyAutomatonNotCreated(builder().standbyAutomatonOn(new AttributeModification<>(true, OperationType.SET)).lowVoltageSetpoint(set(370.)).build(),
                "Standby, Fixed part of susceptance, High voltage set point, Low voltage threshold, High voltage threshold");
    }

    @Test
    void testAddStandbyAutomatonWithMissingFieldsAfterRemoval() {
        addStandbyAutomatonExtension(false);
        builder().standbyAutomatonOn(new AttributeModification<>(false, OperationType.SET))
                .build().toModification().apply(getNetwork());
        assertNull(getSvc().getExtension(StandbyAutomaton.class));

        assertStandbyAutomatonNotCreated(builder().standbyAutomatonOn(new AttributeModification<>(true, OperationType.SET))
                        .highVoltageThreshold(set(400.)).build(),
                "Standby, Fixed part of susceptance, Low voltage set point, High voltage set point, Low voltage threshold");
    }

    @Test
    void testAddStandbyAutomatonChecks() {
        // b0 outside [bmin = 2, bmax = 30]
        assertCheckFails(completeStandbyAutomaton().b0(set(50.)).build(), "b0 must be within the range of minimum susceptance and maximum susceptance");
        // standby on with inconsistent thresholds
        assertCheckFails(completeStandbyAutomaton().standby(new AttributeModification<>(true, OperationType.SET))
                .lowVoltageThreshold(set(410.)).build(), "Low voltage threshold is expected to be lower than high voltage threshold when standby is on");
        // standby on with reactive power regulation
        assertCheckFails(completeStandbyAutomaton().standby(new AttributeModification<>(true, OperationType.SET))
                .regulationMode(new AttributeModification<>(StaticVarCompensator.RegulationMode.REACTIVE_POWER, OperationType.SET)).build(),
                "Standby is only supported in Voltage Regulation mode");
        assertCheckFails(completeStandbyAutomaton().lowVoltageSetpoint(set(-1.)).build(), "low voltage set point");
    }

    @Test
    void testModifyExistingStandbyAutomaton() {
        addStandbyAutomatonExtension(true);
        StaticVarCompensatorModificationInfos infos = builder()
                .b0(set(10.))
                .lowVoltageSetpoint(set(371.))
                .build();
        infos.toModification().check(getNetwork());
        infos.toModification().apply(getNetwork());
        StandbyAutomaton standbyAutomaton = getSvc().getExtension(StandbyAutomaton.class);
        assertTrue(standbyAutomaton.isStandby());
        assertEquals(10., standbyAutomaton.getB0());
        assertEquals(371., standbyAutomaton.getLowVoltageSetpoint());
        assertEquals(390., standbyAutomaton.getHighVoltageSetpoint());
        assertEquals(360., standbyAutomaton.getLowVoltageThreshold());
        assertEquals(400., standbyAutomaton.getHighVoltageThreshold());
    }

    @Test
    void testShiftThresholdsWithStandbyOn() {
        // with standby on, setting the low threshold first (420 >= current high threshold 400) would be rejected by powsybl
        addStandbyAutomatonExtension(true);
        StaticVarCompensatorModificationInfos infos = builder()
                .lowVoltageThreshold(set(420.))
                .highVoltageThreshold(set(450.))
                .lowVoltageSetpoint(set(425.))
                .highVoltageSetpoint(set(445.))
                .build();
        infos.toModification().check(getNetwork());
        infos.toModification().apply(getNetwork());
        StandbyAutomaton standbyAutomaton = getSvc().getExtension(StandbyAutomaton.class);
        assertTrue(standbyAutomaton.isStandby());
        assertEquals(420., standbyAutomaton.getLowVoltageThreshold());
        assertEquals(450., standbyAutomaton.getHighVoltageThreshold());
    }

    @Test
    void testModifyExistingStandbyAutomatonChecks() {
        addStandbyAutomatonExtension(true);
        assertCheckFails(builder().highVoltageThreshold(set(350.)).build(),
                "Low voltage threshold is expected to be lower than high voltage threshold when standby is on");
        assertCheckFails(builder().lowVoltageSetpoint(unset()).build(), "Standby automaton low voltage set point is not set");
        // reducing bmax under the existing b0
        assertCheckFails(builder().maxSusceptance(set(4.)).build(), "b0 must be within the range of minimum susceptance and maximum susceptance");
        // standby off : thresholds can be inconsistent
        builder().standby(new AttributeModification<>(false, OperationType.SET)).highVoltageThreshold(set(350.)).build().toModification().check(getNetwork());
    }

    @Test
    void testStandbyOffAllowsReactivePowerMode() {
        addStandbyAutomatonExtension(true);
        StaticVarCompensatorModificationInfos infos = builder()
                .standby(new AttributeModification<>(false, OperationType.SET))
                .regulationMode(new AttributeModification<>(StaticVarCompensator.RegulationMode.REACTIVE_POWER, OperationType.SET))
                .build();
        infos.toModification().check(getNetwork());
        infos.toModification().apply(getNetwork());
        assertFalse(getSvc().getExtension(StandbyAutomaton.class).isStandby());
        assertEquals(StaticVarCompensator.RegulationMode.REACTIVE_POWER, getSvc().getRegulationMode());
    }

    @Test
    void testRemoveStandbyAutomaton() {
        addStandbyAutomatonExtension(true);
        // the other automaton fields are ignored, and the regulation mode is no longer constrained
        StaticVarCompensatorModificationInfos infos = builder()
                .standbyAutomatonOn(new AttributeModification<>(false, OperationType.SET))
                .lowVoltageSetpoint(unset())
                .regulationMode(new AttributeModification<>(StaticVarCompensator.RegulationMode.REACTIVE_POWER, OperationType.SET))
                .build();
        infos.toModification().check(getNetwork());
        infos.toModification().apply(getNetwork());
        assertNull(getSvc().getExtension(StandbyAutomaton.class));

        // removing a non existing automaton does nothing
        infos.toModification().check(getNetwork());
        infos.toModification().apply(getNetwork());
        assertNull(getSvc().getExtension(StandbyAutomaton.class));
    }

    @Test
    void testModifyQ0OnExistingStandbyAutomaton() {
        addStandbyAutomatonExtension(false);
        double nominalV = getSvc().getTerminal().getVoltageLevel().getNominalV();
        builder().q0(set(4 * nominalV * nominalV)).build().toModification().apply(getNetwork());
        assertEquals(4., getSvc().getExtension(StandbyAutomaton.class).getB0(), 1e-9);
    }

    @Test
    void testUnsetStandbyFails() {
        addStandbyAutomatonExtension(true);
        assertCheckFails(builder().standby(new AttributeModification<>(null, OperationType.UNSET)).build(),
                "Standby automaton standby can not be unset");
    }

    @Test
    void testAddStandbyAutomatonWithQ0AfterVoltageLevelMove() {
        getNetwork().getVoltageLevel("v1").setNominalV(225.);
        double targetNominalV = getNetwork().getVoltageLevel("v1").getNominalV();
        StaticVarCompensatorModificationInfos infos = builder()
                .voltageLevelId(new AttributeModification<>("v1", OperationType.SET))
                .busOrBusbarSectionId(new AttributeModification<>("1.1", OperationType.SET))
                .standbyAutomatonOn(new AttributeModification<>(true, OperationType.SET))
                .standby(new AttributeModification<>(false, OperationType.SET))
                .q0(set(3 * targetNominalV * targetNominalV))
                .lowVoltageSetpoint(set(370.))
                .highVoltageSetpoint(set(390.))
                .lowVoltageThreshold(set(360.))
                .highVoltageThreshold(set(400.))
                .build();
        infos.toModification().check(getNetwork());
        infos.toModification().apply(getNetwork());
        assertEquals(3., getSvc().getExtension(StandbyAutomaton.class).getB0(), 1e-9);
    }

    @Test
    void testModifyQ0AfterVoltageLevelMoveReportsPreviousQ0WithPreviousNominalV() {
        addStandbyAutomatonExtension(false);
        getNetwork().getVoltageLevel("v1").setNominalV(225.);
        double oldNominalV = getSvc().getTerminal().getVoltageLevel().getNominalV();
        double targetNominalV = getNetwork().getVoltageLevel("v1").getNominalV();
        assertNotEquals(oldNominalV, targetNominalV);
        ReportNode rootReportNode = ReportNode.newRootReportNode()
                .withResourceBundles(NetworkModificationReportResourceBundle.BASE_NAME, PowsyblCoreReportResourceBundle.BASE_NAME)
                .withMessageTemplate("test")
                .build();
        StaticVarCompensatorModificationInfos infos = builder()
                .voltageLevelId(new AttributeModification<>("v1", OperationType.SET))
                .busOrBusbarSectionId(new AttributeModification<>("1.1", OperationType.SET))
                .q0(set(4 * targetNominalV * targetNominalV))
                .build();
        infos.toModification().apply(getNetwork(), infos.createSubReportNode(rootReportNode));

        assertEquals(4., getSvc().getExtension(StandbyAutomaton.class).getB0(), 1e-9);
        ReportNode standbyAutomatonReport = null;
        for (ReportNode child : rootReportNode.getChildren().getFirst().getChildren()) {
            if ("network.modification.StandbyAutomatonModification".equals(child.getMessageKey())) {
                standbyAutomatonReport = child;
            }
        }
        assertNotNull(standbyAutomatonReport);
        ReportNode q0Report = standbyAutomatonReport.getChildren().getFirst();
        assertEquals(String.valueOf(5. * oldNominalV * oldNominalV), q0Report.getValue("oldValue").orElseThrow().getValue());
    }

    @Test
    void testChangeConnectionState() throws Exception {
        assertChangeConnectionState(getSvc(), false);
        assertChangeConnectionState(getSvc(), true);
    }

    @Test
    void testMoveToAnotherVoltageLevelUsesItsNominalVoltage() {
        double targetNominalV = getNetwork().getVoltageLevel("v1").getNominalV();
        builder().voltageLevelId(new AttributeModification<>("v1", OperationType.SET))
                .busOrBusbarSectionId(new AttributeModification<>("1.1", OperationType.SET))
                .maxQAtNominalV(set(5 * targetNominalV * targetNominalV))
                .build().toModification().apply(getNetwork());
        assertEquals("v1", getSvc().getTerminal().getVoltageLevel().getId());
        assertEquals(5., getSvc().getBmax(), 1e-9);
    }

    @Test
    void testConnectivityAndLimitsAndSetpointsReports() {
        ReportNode rootReportNode = ReportNode.newRootReportNode()
                .withResourceBundles(NetworkModificationReportResourceBundle.BASE_NAME, PowsyblCoreReportResourceBundle.BASE_NAME)
                .withMessageTemplate("test")
                .build();
        StaticVarCompensatorModificationInfos infos = builder()
                .voltageLevelId(new AttributeModification<>("v1", OperationType.SET))
                .busOrBusbarSectionId(new AttributeModification<>("1.1", OperationType.SET))
                .connectionName(new AttributeModification<>("newConnection", OperationType.SET))
                .maxQAtNominalV(set(10.))
                .voltageSetpoint(set(385.))
                .regulating(new AttributeModification<>(true, OperationType.SET))
                .build();
        infos.toModification().apply(getNetwork(), infos.createSubReportNode(rootReportNode));

        List<ReportNode> children = rootReportNode.getChildren().getFirst().getChildren();
        assertEquals(List.of("network.modification.ConnectivityModified", "network.modification.LimitsAndSetpoints"),
                children.stream().map(ReportNode::getMessageKey).toList());
        List<String> connectivityKeys = children.getFirst().getChildren().stream().map(ReportNode::getMessageKey).toList();
        assertTrue(connectivityKeys.contains("core.iidm.modification.newConnectableAdded"), connectivityKeys.toString());
        List<String> limitsAndSetpoints = children.get(1).getChildren().stream().map(ReportNode::getMessage).toList();
        assertEquals(2, limitsAndSetpoints.size(), limitsAndSetpoints.toString());
        assertTrue(limitsAndSetpoints.get(0).startsWith("Q max at nominal voltage"), limitsAndSetpoints.toString());
        assertTrue(limitsAndSetpoints.get(1).startsWith("Voltage set point"), limitsAndSetpoints.toString());
    }

    private void addStandbyAutomatonExtension(boolean standby) {
        getSvc().newExtension(StandbyAutomatonAdder.class)
                .withB0(5.)
                .withStandbyStatus(standby)
                .withLowVoltageSetpoint(370.)
                .withHighVoltageSetpoint(390.)
                .withLowVoltageThreshold(360.)
                .withHighVoltageThreshold(400.)
                .add();
    }

    private static StaticVarCompensatorModificationInfos.StaticVarCompensatorModificationInfosBuilder<?, ?> completeStandbyAutomaton() {
        return builder().standbyAutomatonOn(new AttributeModification<>(true, OperationType.SET))
                .standby(new AttributeModification<>(false, OperationType.SET))
                .b0(set(5.))
                .lowVoltageSetpoint(set(370.))
                .highVoltageSetpoint(set(390.))
                .lowVoltageThreshold(set(360.))
                .highVoltageThreshold(set(400.));
    }

    private StaticVarCompensator getSvc() {
        return getNetwork().getStaticVarCompensator(SVC_ID);
    }

    private static StaticVarCompensatorModificationInfos.StaticVarCompensatorModificationInfosBuilder<?, ?> builder() {
        return StaticVarCompensatorModificationInfos.builder().equipmentId(SVC_ID);
    }

    private static AttributeModification<Double> set(double value) {
        return new AttributeModification<>(value, OperationType.SET);
    }

    private static AttributeModification<Double> unset() {
        return new AttributeModification<>(null, OperationType.UNSET);
    }

    private void assertStandbyAutomatonNotCreated(StaticVarCompensatorModificationInfos infos, String expectedMissingFields) {
        infos.setEquipmentName(new AttributeModification<>("newName", OperationType.SET));
        AbstractModification modification = infos.toModification();
        assertDoesNotThrow(() -> modification.check(getNetwork()));
        ReportNode rootReportNode = ReportNode.newRootReportNode()
                .withResourceBundles(NetworkModificationReportResourceBundle.BASE_NAME, PowsyblCoreReportResourceBundle.BASE_NAME)
                .withMessageTemplate("test")
                .build();
        modification.apply(getNetwork(), infos.createSubReportNode(rootReportNode));

        // no automaton is created, but the rest of the modification is applied
        assertNull(getSvc().getExtension(StandbyAutomaton.class));
        assertEquals("newName", getSvc().getOptionalName().orElseThrow());

        ReportNode errorReport = null;
        for (ReportNode child : rootReportNode.getChildren().getFirst().getChildren()) {
            if ("network.modification.StandbyAutomatonModification".equals(child.getMessageKey())) {
                for (ReportNode automatonChild : child.getChildren()) {
                    if ("network.modification.StandbyAutomatonCreationMissingFields".equals(automatonChild.getMessageKey())) {
                        errorReport = automatonChild;
                    }
                }
            }
        }
        assertNotNull(errorReport);
        assertEquals(TypedValue.ERROR_SEVERITY, errorReport.getValue(ReportConstants.SEVERITY_KEY).orElseThrow());
        assertEquals("Empty mandatory fields for automaton creation : no automaton created (" + expectedMissingFields + ")",
                errorReport.getMessage());
    }

    private void assertCheckFails(StaticVarCompensatorModificationInfos infos, String expectedMessagePart) {
        AbstractModification modification = infos.toModification();
        Network network = getNetwork();
        NetworkModificationException exception = assertThrows(NetworkModificationException.class, () -> modification.check(network));
        assertTrue(exception.getMessage().contains(expectedMessagePart), exception.getMessage());
    }
}
