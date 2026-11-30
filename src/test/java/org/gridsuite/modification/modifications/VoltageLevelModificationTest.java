/**
 * Copyright (c) 2024, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.modifications;

import com.fasterxml.jackson.core.type.TypeReference;
import com.powsybl.commons.PowsyblException;
import com.powsybl.commons.report.ReportConstants;
import com.powsybl.commons.report.ReportNode;
import com.powsybl.commons.report.TypedValue;
import com.powsybl.iidm.network.BusbarSection;
import com.powsybl.iidm.network.Network;
import com.powsybl.iidm.network.VoltageLevel;
import com.powsybl.iidm.network.extensions.IdentifiableShortCircuit;
import com.powsybl.iidm.network.extensions.IdentifiableShortCircuitAdder;
import com.powsybl.iidm.network.extensions.Measurement;
import com.powsybl.iidm.network.extensions.Measurements;
import com.rte_france.powsybl.iidm.network.extensions.api.VoltageLevelInvalidity;
import com.rte_france.powsybl.iidm.network.extensions.api.VoltageLevelInvalidity.InvalidityType;
import com.rte_france.powsybl.iidm.network.extensions.api.VoltageLevelInvalidityAdder;
import org.gridsuite.modification.dto.*;
import org.gridsuite.modification.error.NetworkModificationException;
import org.gridsuite.modification.report.NetworkModificationReportResourceBundle;
import org.gridsuite.modification.utils.NetworkCreation;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.EnumSource;

import java.util.Arrays;
import java.util.Collection;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.UUID;

import static org.assertj.core.api.Assertions.assertThat;
import static org.gridsuite.modification.error.NetworkModificationExceptionType.MODIFY_VOLTAGE_LEVEL_ERROR;
import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.Mockito.RETURNS_SELF;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * @author Seddik Yengui <Seddik.yengui at rte-france.com>
 * @author Ayoub LABIDI <ayoub.labidi at rte-france.com>
 */
class VoltageLevelModificationTest extends AbstractNetworkModificationTest {
    private static final String PROPERTY_NAME = "property-name";
    private static final String PROPERTY_VALUE = "property-value";
    private static final Double MEASUREMENT_V_VALUE = 400.0;
    private static final Boolean MEASUREMENT_V_VALID = true;

    private Network mockedNetwork;
    private VoltageLevel mockedVoltageLevel;
    private VoltageLevelInvalidityAdder invalidityAdder;

    @Override
    protected Network createNetwork(UUID networkUuid) {
        return NetworkCreation.create(networkUuid, true);
    }

    @Override
    protected ModificationInfos buildModification() {
        return VoltageLevelModificationInfos.builder()
                .stashed(false)
                .equipmentId("v1")
                .equipmentName(new AttributeModification<>("test 1", OperationType.SET))
                .nominalV(new AttributeModification<>(420D, OperationType.SET))
                .lowVoltageLimit(new AttributeModification<>(30D, OperationType.SET))
                .highVoltageLimit(new AttributeModification<>(50D, OperationType.SET))
                .ipMax(new AttributeModification<>(0.8, OperationType.SET))
                .ipMin(new AttributeModification<>(0.7, OperationType.SET))
                .properties(List.of(FreePropertyInfos.builder().name(PROPERTY_NAME).value(PROPERTY_VALUE).build()))
                .busbarSectionVMeasurements(List.of(
                    BusbarSectionVMeasurementInfos.builder()
                        .busbarSectionId("1.1")
                        .vMeasurementValue(new AttributeModification<>(MEASUREMENT_V_VALUE, OperationType.SET))
                        .vMeasurementValidity(new AttributeModification<>(MEASUREMENT_V_VALID, OperationType.SET))
                        .build()))
                .build();
    }

    @Override
    protected void assertAfterNetworkModificationApplication() {
        VoltageLevel voltageLevel = getNetwork().getVoltageLevel("v1");
        IdentifiableShortCircuit<VoltageLevel> identifiableShortCircuit = voltageLevel.getExtension(IdentifiableShortCircuit.class);
        assertNotNull(identifiableShortCircuit);
        assertNotNull(voltageLevel);
        assertEquals("test 1", voltageLevel.getNameOrId());
        assertEquals(420D, voltageLevel.getNominalV(), 0);
        assertEquals(30D, voltageLevel.getLowVoltageLimit(), 0);
        assertEquals(50D, voltageLevel.getHighVoltageLimit(), 0);
        assertEquals(0.8, identifiableShortCircuit.getIpMax(), 0);
        assertEquals(0.7, identifiableShortCircuit.getIpMin(), 0);
        assertEquals(PROPERTY_VALUE, getNetwork().getVoltageLevel("v1").getProperty(PROPERTY_NAME));
        assertBusbarSectionMeasurement(getNetwork().getBusbarSection("1.1"), MEASUREMENT_V_VALUE, MEASUREMENT_V_VALID);
    }

    private void assertBusbarSectionMeasurement(BusbarSection bbs, double expectedValue, boolean expectedValid) {
        assertNotNull(bbs);
        Measurements<?> measurements = (Measurements<?>) bbs.getExtension(Measurements.class);
        assertNotNull(measurements);
        Collection<Measurement> voltageMeasurements = measurements.getMeasurements(Measurement.Type.VOLTAGE).stream().toList();
        assertThat(voltageMeasurements).isNotEmpty().allSatisfy(m -> {
            assertThat(m.getValue()).isEqualTo(expectedValue);
            assertThat(m.isValid()).isEqualTo(expectedValid);
        });
    }

    @Test
    void testModifyShortCircuitExtension() {
        VoltageLevelModificationInfos infos = (VoltageLevelModificationInfos) buildModification();
        applyModification(infos);

        VoltageLevelModificationInfos updatedInfos = VoltageLevelModificationInfos.builder()
                .stashed(false)
                .equipmentId("v1")
                .ipMax(new AttributeModification<>(0.9, OperationType.SET))
                .build();
        applyModification(updatedInfos);
        VoltageLevel voltageLevel = getNetwork().getVoltageLevel("v1");
        assertNotNull(voltageLevel);

        IdentifiableShortCircuit<VoltageLevel> identifiableShortCircuit1 = voltageLevel.getExtension(IdentifiableShortCircuit.class);
        assertNotNull(identifiableShortCircuit1);
        assertEquals(0.9, identifiableShortCircuit1.getIpMax(), 0);
        assertEquals(0.7, identifiableShortCircuit1.getIpMin(), 0);

        VoltageLevelModificationInfos updatedInfos2 = VoltageLevelModificationInfos.builder()
                .equipmentId("v1")
                .ipMin(new AttributeModification<>(0.2, OperationType.SET))
                .build();
        applyModification(updatedInfos2);
        IdentifiableShortCircuit<VoltageLevel> identifiableShortCircuit2 = voltageLevel.getExtension(IdentifiableShortCircuit.class);
        assertEquals(0.9, identifiableShortCircuit2.getIpMax(), 0);
        assertEquals(0.2, identifiableShortCircuit2.getIpMin(), 0);
    }

    private void testIpMinIpMaxNotChanged(Double ipMin, Double ipMax, String reportError) {
        final String vlWithBothIcc = "v3";

        VoltageLevelModificationInfos vli = VoltageLevelModificationInfos.builder()
                .stashed(false)
                .equipmentId(vlWithBothIcc)
                .build();
        if (ipMin != null) {
            vli.setIpMin(new AttributeModification<>(ipMin, OperationType.SET));
        }
        if (ipMax != null) {
            vli.setIpMax(new AttributeModification<>(ipMax, OperationType.SET));
        }
        Network network = getNetwork();
        VoltageLevelModification voltageLevelModification = (VoltageLevelModification) vli.toModification();
        NetworkModificationException exception = assertThrows(NetworkModificationException.class, () -> voltageLevelModification.check(network));
        assertEquals(new NetworkModificationException(MODIFY_VOLTAGE_LEVEL_ERROR, reportError).getMessage(), exception.getMessage());
    }

    private void testIpMinGreaterThanIpMax() {
        // check only modification inputs
        testIpMinIpMaxNotChanged(30.0, 29.0, "IpMin cannot be greater than IpMax");
    }

    private void testIpMinNegative() {
        // check only modification inputs
        testIpMinIpMaxNotChanged(-30.0, 0.0, "IpMin must be positive");
    }

    private void testIpMaxNegative() {
        // check only modification inputs
        testIpMinIpMaxNotChanged(0.0, -12.0, "IpMax must be positive");
    }

    private void testIpMinGreaterThanEquipmentIpMax() {
        // check ipMin modification input against equipement ipMax real value (25.0)
        testIpMinIpMaxNotChanged(30.0, null, "IpMin cannot be greater than IpMax");
    }

    private void testEquipmentIpMinGreaterThanIpMax() {
        // check ipMax modification input against equipement ipMin real value (15.0)
        testIpMinIpMaxNotChanged(null, 14.9, "IpMin cannot be greater than IpMax");
    }

    @Test
    void testIpMinEqualsIpMax() {
        final String vlWithBothIcc = "v3";
        final double iccValue = 29.0;
        VoltageLevelModificationInfos vli = (VoltageLevelModificationInfos) buildModification();
        vli.setIpMin(new AttributeModification<>(iccValue, OperationType.SET));
        vli.setIpMax(new AttributeModification<>(iccValue, OperationType.SET));
        vli.setEquipmentId(vlWithBothIcc);
        applyModification(vli);

        // check the update has been made
        VoltageLevel voltageLevelUpdated = getNetwork().getVoltageLevel(vlWithBothIcc);
        assertNotNull(voltageLevelUpdated);
        IdentifiableShortCircuit<VoltageLevel> identifiableShortCircuit1 = voltageLevelUpdated.getExtension(IdentifiableShortCircuit.class);
        assertNotNull(identifiableShortCircuit1);
        assertEquals(iccValue, identifiableShortCircuit1.getIpMin(), 0);
        assertEquals(iccValue, identifiableShortCircuit1.getIpMax(), 0);
    }

    private void testSetIpMinOnEquipmentWithoutExtension() {
        final String vlWithNoIcc = "v2";
        VoltageLevelModificationInfos vli = VoltageLevelModificationInfos.builder()
                .stashed(false)
                .equipmentId(vlWithNoIcc)
                .ipMin(new AttributeModification<>(10.0, OperationType.SET))
                .build();
        Network network = getNetwork();
        VoltageLevelModification voltageLevelModification = (VoltageLevelModification) vli.toModification();
        NetworkModificationException exception = assertThrows(NetworkModificationException.class, () -> voltageLevelModification.check(network));
        assertEquals(new NetworkModificationException(MODIFY_VOLTAGE_LEVEL_ERROR, "IpMax is required").getMessage(), exception.getMessage());
    }

    private void testSetNominalVoltage() {
        final String vlWithNoIcc = "v2";
        VoltageLevelModificationInfos vli = VoltageLevelModificationInfos.builder()
            .stashed(false)
            .equipmentId(vlWithNoIcc)
            .nominalV(new AttributeModification<>(-10.0, OperationType.SET))
            .build();
        Network network = getNetwork();
        VoltageLevelModification voltageLevelModification = (VoltageLevelModification) vli.toModification();
        NetworkModificationException exception = assertThrows(NetworkModificationException.class, () -> voltageLevelModification.check(network));
        assertEquals(new NetworkModificationException(MODIFY_VOLTAGE_LEVEL_ERROR, "Voltage level 'v2' : can not have a negative value for Nominal Voltage").getMessage(), exception.getMessage());
    }

    private void testSetLowVoltageLimit() {
        final String vlWithNoIcc = "v2";
        VoltageLevelModificationInfos vli = VoltageLevelModificationInfos.builder()
            .stashed(false)
            .equipmentId(vlWithNoIcc)
            .lowVoltageLimit(new AttributeModification<>(-11.0, OperationType.SET))
            .build();
        Network network = getNetwork();
        VoltageLevelModification voltageLevelModification = (VoltageLevelModification) vli.toModification();
        NetworkModificationException exception = assertThrows(NetworkModificationException.class, () -> voltageLevelModification.check(network));
        assertEquals(new NetworkModificationException(MODIFY_VOLTAGE_LEVEL_ERROR, "Voltage level 'v2' : can not have a negative value for Low voltage limit").getMessage(), exception.getMessage());
    }

    private void testSetHighVoltageLimit() {
        final String vlWithNoIcc = "v2";
        VoltageLevelModificationInfos vli = VoltageLevelModificationInfos.builder()
            .stashed(false)
            .equipmentId(vlWithNoIcc)
            .highVoltageLimit(new AttributeModification<>(-12.0, OperationType.SET))
            .build();
        Network network = getNetwork();
        VoltageLevelModification voltageLevelModification = (VoltageLevelModification) vli.toModification();
        NetworkModificationException exception = assertThrows(NetworkModificationException.class, () -> voltageLevelModification.check(network));
        assertEquals(new NetworkModificationException(MODIFY_VOLTAGE_LEVEL_ERROR, "Voltage level 'v2' : can not have a negative value for High voltage limit").getMessage(), exception.getMessage());
    }

    @Test
    void testSetIpMaxOnEquipmentWitOnlyIpMaxExtension() {
        final String vlName = "v2"; // has no ICC
        getNetwork().getVoltageLevel(vlName)
                .newExtension(IdentifiableShortCircuitAdder.class).withIpMax(30.0).add();

        final double targetIpMax = 29.0;
        VoltageLevelModificationInfos vli = VoltageLevelModificationInfos.builder()
                .stashed(false)
                .equipmentId(vlName)
                .ipMax(new AttributeModification<>(targetIpMax, OperationType.SET))
                .build();
        applyModification(vli);
        // check the update has been made
        VoltageLevel voltageLevelUpdated = getNetwork().getVoltageLevel(vlName);
        assertNotNull(voltageLevelUpdated);
        IdentifiableShortCircuit<VoltageLevel> identifiableShortCircuit1 = voltageLevelUpdated.getExtension(IdentifiableShortCircuit.class);
        assertNotNull(identifiableShortCircuit1);
        assertEquals(Double.NaN, identifiableShortCircuit1.getIpMin(), 0);
        assertEquals(targetIpMax, identifiableShortCircuit1.getIpMax(), 0);
    }

    @Test
    void testBusbarSectionMeasurementUpdateExistingPath() {
        // Apply first modification: adds a new voltage measurement to the BBS (add path)
        applyModification((VoltageLevelModificationInfos) buildModification());
        assertBusbarSectionMeasurement(getNetwork().getBusbarSection("1.1"), MEASUREMENT_V_VALUE, MEASUREMENT_V_VALID);

        // Apply second modification: updates the existing voltage measurement (update/upsert path)
        final double updatedValue = 380.0;
        final boolean updatedValidity = false;
        ReportNode rootNode = ReportNode.newRootReportNode()
                .withMessageTemplate("test")
                .build();
        VoltageLevelModificationInfos updateModif = VoltageLevelModificationInfos.builder()
                .stashed(false)
                .equipmentId("v1")
                .busbarSectionVMeasurements(List.of(
                    BusbarSectionVMeasurementInfos.builder()
                        .busbarSectionId("1.1")
                        .vMeasurementValue(new AttributeModification<>(updatedValue, OperationType.SET))
                        .vMeasurementValidity(new AttributeModification<>(updatedValidity, OperationType.SET))
                        .build()))
                .build();
        updateModif.toModification().apply(getNetwork(), rootNode);

        assertBusbarSectionMeasurement(getNetwork().getBusbarSection("1.1"), updatedValue, updatedValidity);
        assertVoltageMeasurementReportNodes(rootNode, MEASUREMENT_V_VALUE, updatedValue, MEASUREMENT_V_VALID, updatedValidity);
    }

    @ParameterizedTest
    @EnumSource(InvalidityType.class)
    void testAddInvalidity(InvalidityType invalidityType) {
        mockVoltageLevel(null);

        ReportNode reportNode = applyInvalidityModification(true, invalidityType);

        verify(invalidityAdder).withInvalidityType(invalidityType);
        verify(invalidityAdder).add();
        assertInvalidityReportNodes(reportNode,
                "Voltage level invalidity : false → true",
                "Voltage level invalidity type : No value → " + invalidityType);
    }

    @Test
    void testUpdateInvalidity() {
        mockVoltageLevel(InvalidityType.ERRONEOUS_TOPOLOGY_PV);

        ReportNode reportNode = applyInvalidityModification(true, InvalidityType.NOT_FULLY_DESCRIBED);

        verify(invalidityAdder).withInvalidityType(InvalidityType.NOT_FULLY_DESCRIBED);
        verify(invalidityAdder).add();
        assertInvalidityReportNodes(reportNode,
                "Voltage level invalidity : true → true",
                "Voltage level invalidity type : ERRONEOUS_TOPOLOGY_PV → NOT_FULLY_DESCRIBED");
    }

    @Test
    void testRemoveInvalidity() {
        mockVoltageLevel(InvalidityType.ERRONEOUS_TOPOLOGY_PQ);

        ReportNode reportNode = applyInvalidityModification(false, null);

        verify(mockedVoltageLevel).removeExtension(VoltageLevelInvalidity.class);
        assertInvalidityReportNodes(reportNode, "Voltage level invalidity : true → false");
    }

    @Test
    void testRemoveInvalidityIgnoresInvalidityType() {
        mockVoltageLevel(InvalidityType.ERRONEOUS_TOPOLOGY_PQ);

        applyInvalidityModification(false, InvalidityType.ERRONEOUS_TOPOLOGY_PV);

        verify(mockedVoltageLevel).removeExtension(VoltageLevelInvalidity.class);
        verify(mockedVoltageLevel, never()).newExtension(VoltageLevelInvalidityAdder.class);
    }

    @Test
    void testRemoveMissingInvalidity() {
        mockVoltageLevel(null);

        ReportNode reportNode = applyInvalidityModification(false, null);

        verify(mockedVoltageLevel, never()).removeExtension(VoltageLevelInvalidity.class);
        assertInvalidityReportNodes(reportNode, "Voltage level invalidity : false → false");
    }

    @ParameterizedTest
    @EnumSource(InvalidityType.class)
    void testUpdateOnlyInvalidityType(InvalidityType invalidityType) {
        mockVoltageLevel(InvalidityType.ERRONEOUS_TOPOLOGY_PV);

        AbstractModification modification = buildInvalidityModification(null, invalidityType);
        assertDoesNotThrow(() -> modification.check(mockedNetwork));
        ReportNode reportNode = applyInvalidityModification(null, invalidityType);

        verify(invalidityAdder).withInvalidityType(invalidityType);
        verify(invalidityAdder).add();
        assertInvalidityReportNodes(reportNode, "Voltage level invalidity type : ERRONEOUS_TOPOLOGY_PV → " + invalidityType);
    }

    @Test
    void testInvalidityNotModified() {
        mockVoltageLevel(InvalidityType.ERRONEOUS_TOPOLOGY_PV);

        ReportNode reportNode = applyInvalidityModification(null, null);

        verify(mockedVoltageLevel, never()).newExtension(VoltageLevelInvalidityAdder.class);
        verify(mockedVoltageLevel, never()).removeExtension(VoltageLevelInvalidity.class);
        assertThat(reportNode.getChildren()).noneMatch(node -> node.getMessageKey().equals("network.modification.stateEstimationData"));
    }

    @Test
    void testInvalidityExtensionNotAvailable() {
        mockVoltageLevel(null);
        when(mockedVoltageLevel.newExtension(VoltageLevelInvalidityAdder.class)).thenThrow(new PowsyblException("ExtensionAdderProvider not found"));

        ReportNode reportNode = applyInvalidityModification(true, InvalidityType.ERRONEOUS_TOPOLOGY_PV);

        assertThat(getStateEstimationReportNode(reportNode).getChildren()).singleElement().satisfies(node -> {
            assertThat(node.getMessage()).isEqualTo("Cannot add voltage level invalidity extension on voltage level with id=v1 : ExtensionAdderProvider not found");
            assertThat(node.getValue(ReportConstants.SEVERITY_KEY)).contains(TypedValue.ERROR_SEVERITY);
        });
    }

    private void testInvalidityTypeRequired() {
        Network network = getNetwork();
        List<AttributeModification<InvalidityType>> missingInvalidityTypes = Arrays.asList(null, new AttributeModification<>(null, OperationType.UNSET));
        missingInvalidityTypes.forEach(missingInvalidityType -> {
            VoltageLevelModificationInfos infos = VoltageLevelModificationInfos.builder()
                    .equipmentId("v1")
                    .invalidityOn(new AttributeModification<>(true, OperationType.SET))
                    .invalidityType(missingInvalidityType)
                    .build();
            VoltageLevelModification modification = (VoltageLevelModification) infos.toModification();
            NetworkModificationException exception = assertThrows(NetworkModificationException.class, () -> modification.check(network));
            assertEquals(new NetworkModificationException(MODIFY_VOLTAGE_LEVEL_ERROR, "Voltage level 'v1' : Invalidity type is required when invalidity is on").getMessage(),
                    exception.getMessage());
        });
    }

    private void testUpdateOnlyInvalidityTypeOfMissingInvalidity() {
        Network network = getNetwork();
        AbstractModification modification = buildInvalidityModification(null, InvalidityType.ERRONEOUS_TOPOLOGY_PQ);
        NetworkModificationException exception = assertThrows(NetworkModificationException.class, () -> modification.check(network));
        assertEquals(new NetworkModificationException(MODIFY_VOLTAGE_LEVEL_ERROR,
                "Voltage level 'v1' : Invalidity does not exist : it must be activated to modify its type").getMessage(), exception.getMessage());
    }

    private void testInvalidityTypeNotRequired() {
        Network network = getNetwork();
        assertDoesNotThrow(() -> buildInvalidityModification(false, null).check(network));
        assertDoesNotThrow(() -> buildInvalidityModification(false, InvalidityType.ERRONEOUS_TOPOLOGY_PQ).check(network));
        assertDoesNotThrow(() -> buildInvalidityModification(null, null).check(network));
    }

    /** Only the API of the voltage level invalidity extension is available in this project: the voltage level is mocked */
    private void mockVoltageLevel(InvalidityType existingInvalidityType) {
        mockedNetwork = mock(Network.class);
        mockedVoltageLevel = mock(VoltageLevel.class);
        invalidityAdder = mock(VoltageLevelInvalidityAdder.class, RETURNS_SELF);
        when(mockedNetwork.getVoltageLevel("v1")).thenReturn(mockedVoltageLevel);
        when(mockedVoltageLevel.newExtension(VoltageLevelInvalidityAdder.class)).thenReturn(invalidityAdder);
        if (existingInvalidityType != null) {
            VoltageLevelInvalidity invalidity = mock(VoltageLevelInvalidity.class);
            when(invalidity.getInvalidityType()).thenReturn(existingInvalidityType);
            when(mockedVoltageLevel.getExtension(VoltageLevelInvalidity.class)).thenReturn(invalidity);
        }
    }

    private AbstractModification buildInvalidityModification(Boolean invalidityOn, InvalidityType invalidityType) {
        return VoltageLevelModificationInfos.builder()
                .equipmentId("v1")
                .invalidityOn(invalidityOn != null ? new AttributeModification<>(invalidityOn, OperationType.SET) : null)
                .invalidityType(invalidityType != null ? new AttributeModification<>(invalidityType, OperationType.SET) : null)
                .build()
                .toModification();
    }

    private ReportNode applyInvalidityModification(Boolean invalidityOn, InvalidityType invalidityType) {
        ReportNode reportNode = ReportNode.newRootReportNode()
                .withResourceBundles(NetworkModificationReportResourceBundle.BASE_NAME)
                .withMessageTemplate("test")
                .build();
        buildInvalidityModification(invalidityOn, invalidityType).apply(mockedNetwork, reportNode);
        return reportNode;
    }

    private void assertInvalidityReportNodes(ReportNode rootNode, String... expectedMessages) {
        assertThat(getStateEstimationReportNode(rootNode).getChildren())
                .extracting(node -> node.getMessage().trim())
                .containsExactly(expectedMessages);
    }

    private ReportNode getStateEstimationReportNode(ReportNode rootNode) {
        return rootNode.getChildren().stream()
                .filter(node -> node.getMessageKey().equals("network.modification.stateEstimationData"))
                .findFirst()
                .orElseThrow();
    }

    private void assertVoltageMeasurementReportNodes(ReportNode rootNode, Double oldValue, Double newValue, Boolean oldValidity, Boolean newValidity) {
        Optional<ReportNode> stateEstimationDataNode = rootNode.getChildren().stream()
                .filter(node -> node.getMessageKey().equals("network.modification.stateEstimationData"))
                .findFirst();
        assertThat(stateEstimationDataNode).isPresent();
        Optional<ReportNode> measurementsNodeOpt = stateEstimationDataNode.get().getChildren().stream()
                .filter(node -> node.getMessageKey().equals("network.modification.voltageLevel.busbarSection.measurements"))
                .findFirst();
        assertThat(measurementsNodeOpt).isPresent();
        ReportNode measurementsNode = measurementsNodeOpt.get();
        assertThat(measurementsNode.getChildren()).hasSize(2);
        assertMeasurementReportNode(measurementsNode, oldValue, newValue);
        assertMeasurementReportNode(measurementsNode, oldValidity, newValidity);
    }

    private void assertMeasurementReportNode(ReportNode rootNode, Object expectedOldValue, Object expectedNewValue) {
        assertThat(rootNode.getChildren()).anySatisfy(node -> {
            assertThat(node.getMessageKey()).isEqualTo("network.modification.fieldModification");
            assertThat(node.getValues().get("oldValue")).hasToString(expectedOldValue.toString());
            assertThat(node.getValues().get("newValue")).hasToString(expectedNewValue.toString());
        });
    }

    private void applyModification(VoltageLevelModificationInfos infos) {
        infos.toModification().apply(getNetwork());
    }

    @Override
    protected void testCreationModificationMessage(ModificationInfos modificationInfos) throws Exception {
        assertEquals("VOLTAGE_LEVEL_MODIFICATION", modificationInfos.getMessageType());
        Map<String, String> createdValues = mapper.readValue(modificationInfos.getMessageValues(), new TypeReference<>() { });
        assertEquals("v1", createdValues.get("equipmentId"));
    }

    @Override
    protected void checkModification() {
        testIpMinGreaterThanIpMax();
        testIpMinNegative();
        testIpMaxNegative();
        testIpMinGreaterThanEquipmentIpMax();
        testEquipmentIpMinGreaterThanIpMax();
        testSetIpMinOnEquipmentWithoutExtension();
        testSetNominalVoltage();
        testSetLowVoltageLimit();
        testSetHighVoltageLimit();
        testInvalidityTypeRequired();
        testUpdateOnlyInvalidityTypeOfMissingInvalidity();
        testInvalidityTypeNotRequired();
    }
}
