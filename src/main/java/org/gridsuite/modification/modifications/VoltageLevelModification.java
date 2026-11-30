/**
 * Copyright (c) 2023, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package org.gridsuite.modification.modifications;

import com.powsybl.commons.PowsyblException;
import com.powsybl.commons.report.ReportNode;
import com.powsybl.commons.report.TypedValue;
import com.powsybl.iidm.network.BusbarSection;
import com.powsybl.iidm.network.Network;
import com.powsybl.iidm.network.VoltageLevel;
import com.powsybl.iidm.network.extensions.*;
import com.rte_france.powsybl.iidm.network.extensions.api.VoltageLevelInvalidity;
import com.rte_france.powsybl.iidm.network.extensions.api.VoltageLevelInvalidityAdder;
import lombok.*;
import org.apache.commons.collections4.CollectionUtils;
import org.gridsuite.modification.ModificationType;
import org.gridsuite.modification.dto.AttributeModification;
import org.gridsuite.modification.dto.BusbarSectionVMeasurementInfos;
import org.gridsuite.modification.dto.FreePropertyInfos;
import org.gridsuite.modification.error.NetworkModificationException;
import org.gridsuite.modification.utils.ModificationUtils;
import org.gridsuite.modification.utils.PropertiesUtils;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import static org.gridsuite.modification.error.NetworkModificationExceptionType.MODIFY_VOLTAGE_LEVEL_ERROR;
import static org.gridsuite.modification.utils.MeasurementUtils.upsertMeasurement;
import static org.gridsuite.modification.utils.ModificationUtils.checkIsNotNegativeValue;
import static org.gridsuite.modification.utils.ModificationUtils.insertReportNode;

/**
 * @author Seddik Yengui <Seddik.yengui at rte-france.com>
 */

@Getter
@Setter
@EqualsAndHashCode(callSuper = true)
@NoArgsConstructor(access = AccessLevel.PRIVATE)
public class VoltageLevelModification extends AbstractEquipmentModification {

    public static final String ERROR_MESSAGE = "Voltage level '%s' : ";
    private static final String INVALIDITY = "Voltage level invalidity";
    private static final String INVALIDITY_TYPE = "Voltage level invalidity type";

    private AttributeModification<Double> nominalV;
    private AttributeModification<Double> lowVoltageLimit;
    private AttributeModification<Double> highVoltageLimit;
    private AttributeModification<Double> ipMin;
    private AttributeModification<Double> ipMax;
    private List<BusbarSectionVMeasurementInfos> busbarSectionVMeasurements;
    private AttributeModification<Boolean> invalidityOn;
    private AttributeModification<VoltageLevelInvalidity.InvalidityType> invalidityType;

    @Builder
    public VoltageLevelModification(String equipmentId, List<FreePropertyInfos> properties,
                                    AttributeModification<String> equipmentName, AttributeModification<Double> nominalV,
                                    AttributeModification<Double> lowVoltageLimit,
                                    AttributeModification<Double> highVoltageLimit, AttributeModification<Double> ipMin,
                                    AttributeModification<Double> ipMax,
                                    List<BusbarSectionVMeasurementInfos> busbarSectionVMeasurements,
                                    AttributeModification<Boolean> invalidityOn,
                                    AttributeModification<VoltageLevelInvalidity.InvalidityType> invalidityType) {
        super(equipmentId, properties, equipmentName);
        this.nominalV = nominalV;
        this.lowVoltageLimit = lowVoltageLimit;
        this.highVoltageLimit = highVoltageLimit;
        this.ipMin = ipMin;
        this.ipMax = ipMax;
        this.busbarSectionVMeasurements = busbarSectionVMeasurements;
        this.invalidityOn = invalidityOn;
        this.invalidityType = invalidityType;
    }

    @Override
    public void check(Network network) throws NetworkModificationException {
        boolean ipMinSet = false;
        boolean ipMaxSet = false;
        String errorMessage = String.format(ERROR_MESSAGE, equipmentId);
        if (Objects.nonNull(ipMin)) {
            ipMinSet = true;
            if (ipMin.getValue() < 0) {
                throw new NetworkModificationException(MODIFY_VOLTAGE_LEVEL_ERROR, "IpMin must be positive");
            }
        }
        if (Objects.nonNull(ipMax)) {
            ipMaxSet = true;
            if (ipMax.getValue() < 0) {
                throw new NetworkModificationException(MODIFY_VOLTAGE_LEVEL_ERROR, "IpMax must be positive");
            }
        }
        if (ipMinSet && ipMaxSet) {
            if (ipMin.getValue() > ipMax.getValue()) {
                throw new NetworkModificationException(MODIFY_VOLTAGE_LEVEL_ERROR, "IpMin cannot be greater than IpMax");
            }
        } else if (ipMinSet || ipMaxSet) {
            // only one Icc set: check with existing VL attributes
            checkIccValuesAgainstEquipmentInNetwork(network, ipMinSet, ipMaxSet);
        }
        if (nominalV != null) {
            checkIsNotNegativeValue(errorMessage, nominalV.getValue(), MODIFY_VOLTAGE_LEVEL_ERROR, "Nominal Voltage");
        }
        if (lowVoltageLimit != null) {
            checkIsNotNegativeValue(errorMessage, lowVoltageLimit.getValue(), MODIFY_VOLTAGE_LEVEL_ERROR, "Low voltage limit");
        }
        if (highVoltageLimit != null) {
            checkIsNotNegativeValue(errorMessage, highVoltageLimit.getValue(), MODIFY_VOLTAGE_LEVEL_ERROR, "High voltage limit");
        }
        checkInvalidity(network, errorMessage);
    }

    private void checkInvalidity(Network network, String errorMessage) {
        if (isInvalidityOn() && !isInvalidityTypeSet()) {
            throw new NetworkModificationException(MODIFY_VOLTAGE_LEVEL_ERROR, errorMessage + "Invalidity type is required when invalidity is on");
        }
        if (isOnlyInvalidityTypeModified()
                && ModificationUtils.getInstance().getVoltageLevel(network, equipmentId).getExtension(VoltageLevelInvalidity.class) == null) {
            throw new NetworkModificationException(MODIFY_VOLTAGE_LEVEL_ERROR,
                    errorMessage + "Invalidity does not exist : it must be activated to modify its type");
        }
    }

    private void checkIccValuesAgainstEquipmentInNetwork(Network network, boolean ipMinSet, boolean ipMaxSet) {
        VoltageLevel existingVoltageLevel = ModificationUtils.getInstance().getVoltageLevel(network, equipmentId);
        IdentifiableShortCircuit<VoltageLevel> identifiableShortCircuit = existingVoltageLevel.getExtension(IdentifiableShortCircuit.class);
        if (Objects.isNull(identifiableShortCircuit)) {
            if (ipMinSet) {
                throw new NetworkModificationException(MODIFY_VOLTAGE_LEVEL_ERROR, "IpMax is required");
            }
        } else {
            if (ipMinSet && ipMin.getValue() > identifiableShortCircuit.getIpMax() ||
                    ipMaxSet && identifiableShortCircuit.getIpMin() > ipMax.getValue()) {
                throw new NetworkModificationException(MODIFY_VOLTAGE_LEVEL_ERROR, "IpMin cannot be greater than IpMax");
            }
        }
    }

    @Override
    public void apply(Network network, ReportNode subReportNode) {
        VoltageLevel voltageLevel = ModificationUtils.getInstance().getVoltageLevel(network, equipmentId);

        subReportNode.newReportNode()
                .withMessageTemplate("network.modification.voltageLevelModification")
                .withUntypedValue("id", equipmentId)
                .withSeverity(TypedValue.INFO_SEVERITY)
                .add();

        ModificationUtils.getInstance().applyElementaryModifications(voltageLevel::setName, () -> voltageLevel.getOptionalName().orElse("No value"), equipmentName,
                subReportNode, "Name");
        modifyNominalV(voltageLevel, nominalV, subReportNode);
        modifLowVoltageLimit(voltageLevel, lowVoltageLimit, subReportNode);
        modifyHighVoltageLimit(voltageLevel, highVoltageLimit, subReportNode);

        modifyVoltageLevelShortCircuit(ipMin, ipMax, subReportNode, voltageLevel);
        PropertiesUtils.applyProperties(voltageLevel, subReportNode, properties, "network.modification.VlProperties");
        modifyStateEstimationData(network, voltageLevel, subReportNode);
    }

    private void modifyStateEstimationData(Network network, VoltageLevel voltageLevel, ReportNode subReportNode) {
        if (CollectionUtils.isEmpty(busbarSectionVMeasurements) && !isInvalidityModified()) {
            return;
        }
        ReportNode stateEstimationReportNode = subReportNode.newReportNode()
                .withMessageTemplate("network.modification.stateEstimationData")
                .add();
        modifyBusbarSectionVMeasurements(network, stateEstimationReportNode);
        modifyInvalidity(voltageLevel, stateEstimationReportNode);
    }

    private void modifyBusbarSectionVMeasurements(Network network, ReportNode stateEstimationReportNode) {
        if (CollectionUtils.isEmpty(busbarSectionVMeasurements)) {
            return;
        }
        busbarSectionVMeasurements.forEach(vMeas -> {
            BusbarSection bbs = network.getBusbarSection(vMeas.getBusbarSectionId());
            if (bbs != null) {
                List<ReportNode> measurementReports = new ArrayList<>();
                applyBusbarSectionVoltageMeasurement(bbs, vMeas, measurementReports);
                if (!measurementReports.isEmpty()) {
                    ModificationUtils.getInstance().reportModifications(stateEstimationReportNode, measurementReports,
                            "network.modification.voltageLevel.busbarSection.measurements", Map.of("id", bbs.getId()));
                }
            }
        });
    }

    private void applyBusbarSectionVoltageMeasurement(BusbarSection bbs, BusbarSectionVMeasurementInfos vMeasInfo, List<ReportNode> reports) {
        Double vValue = vMeasInfo.getVMeasurementValue() != null ? vMeasInfo.getVMeasurementValue().getValue() : null;
        Boolean vValidity = vMeasInfo.getVMeasurementValidity() != null ? vMeasInfo.getVMeasurementValidity().getValue() : null;
        if (vValue == null && vValidity == null) {
            return;
        }
        Measurements<?> measurements = (Measurements<?>) bbs.getExtension(Measurements.class);
        if (measurements == null) {
            measurements = (Measurements<?>) bbs.newExtension(MeasurementsAdder.class).add();
        }
        upsertMeasurement(measurements, Measurement.Type.VOLTAGE, vValue, vValidity, reports);
    }

    private boolean isInvalidityOn() {
        return invalidityOn != null && Boolean.TRUE.equals(invalidityOn.getValue());
    }

    private boolean isInvalidityRemoved() {
        return invalidityOn != null && Boolean.FALSE.equals(invalidityOn.getValue());
    }

    private boolean isInvalidityTypeSet() {
        return invalidityType != null && invalidityType.getValue() != null;
    }

    private boolean isOnlyInvalidityTypeModified() {
        return isInvalidityTypeSet() && !isInvalidityOn() && !isInvalidityRemoved();
    }

    private boolean isInvalidityModified() {
        return isInvalidityOn() || isInvalidityRemoved() || isInvalidityTypeSet();
    }

    private void modifyInvalidity(VoltageLevel voltageLevel, ReportNode stateEstimationReportNode) {
        VoltageLevelInvalidity invalidity = voltageLevel.getExtension(VoltageLevelInvalidity.class);
        if (isInvalidityRemoved()) {
            removeInvalidity(voltageLevel, invalidity, stateEstimationReportNode);
        } else if (isInvalidityTypeSet() && (isInvalidityOn() || invalidity != null)) {
            addOrUpdateInvalidity(voltageLevel, invalidity, stateEstimationReportNode);
        }
    }

    private void addOrUpdateInvalidity(VoltageLevel voltageLevel, VoltageLevelInvalidity invalidity, ReportNode stateEstimationReportNode) {
        VoltageLevelInvalidity.InvalidityType oldInvalidityType = invalidity != null ? invalidity.getInvalidityType() : null;
        VoltageLevelInvalidity.InvalidityType newInvalidityType = invalidityType.getValue();
        try {
            voltageLevel.newExtension(VoltageLevelInvalidityAdder.class)
                    .withInvalidityType(newInvalidityType)
                    .add();
            if (isInvalidityOn()) {
                insertReportNode(stateEstimationReportNode,
                        ModificationUtils.getInstance().buildModificationReport(invalidity != null, true, INVALIDITY));
            }
            insertReportNode(stateEstimationReportNode,
                    ModificationUtils.getInstance().buildModificationReport(oldInvalidityType, newInvalidityType, INVALIDITY_TYPE));
        } catch (PowsyblException e) {
            stateEstimationReportNode.newReportNode()
                    .withMessageTemplate("network.modification.voltageLevel.invalidityExtensionAddError")
                    .withUntypedValue("id", equipmentId)
                    .withUntypedValue("message", e.getMessage())
                    .withSeverity(TypedValue.ERROR_SEVERITY)
                    .add();
        }
    }

    private void removeInvalidity(VoltageLevel voltageLevel, VoltageLevelInvalidity invalidity, ReportNode stateEstimationReportNode) {
        if (invalidity != null) {
            voltageLevel.removeExtension(VoltageLevelInvalidity.class);
        }
        insertReportNode(stateEstimationReportNode,
                ModificationUtils.getInstance().buildModificationReport(invalidity != null, false, INVALIDITY));
    }

    @Override
    public String getName() {
        return ModificationType.VOLTAGE_LEVEL_MODIFICATION.name();
    }

    public static void modifyHighVoltageLimit(VoltageLevel voltageLevel, AttributeModification<Double> highVoltageLimit, ReportNode subReportNode) {
        ModificationUtils.getInstance().applyElementaryModifications(voltageLevel::setHighVoltageLimit, voltageLevel::getHighVoltageLimit, highVoltageLimit, subReportNode, "High voltage limit");
    }

    public static void modifLowVoltageLimit(VoltageLevel voltageLevel, AttributeModification<Double> lowVoltageLimit, ReportNode subReportNode) {
        ModificationUtils.getInstance().applyElementaryModifications(voltageLevel::setLowVoltageLimit, voltageLevel::getLowVoltageLimit, lowVoltageLimit, subReportNode, "Low voltage limit");
    }

    public static void modifyNominalV(VoltageLevel voltageLevel, AttributeModification<Double> modifNominalV, ReportNode subReportNode) {
        ModificationUtils.getInstance().applyElementaryModifications(voltageLevel::setNominalV, voltageLevel::getNominalV, modifNominalV, subReportNode, "Nominal voltage");
    }

    public static void modifyVoltageLevelShortCircuit(AttributeModification<Double> ipMin,
                                                      AttributeModification<Double> ipMax,
                                                      ReportNode subReportNode,
                                                      VoltageLevel voltageLevel) {
        if (ipMin == null && ipMax == null) {
            return;
        }

        List<ReportNode> reports = new ArrayList<>();
        IdentifiableShortCircuitAdder<VoltageLevel> identifiableShortCircuitAdder = voltageLevel.newExtension(IdentifiableShortCircuitAdder.class);
        Double oldIpMin = null;
        Double oldIpMax = null;
        IdentifiableShortCircuit<VoltageLevel> identifiableShortCircuit = voltageLevel.getExtension(IdentifiableShortCircuit.class);
        if (identifiableShortCircuit != null) {
            oldIpMin = identifiableShortCircuit.getIpMin();
            oldIpMax = identifiableShortCircuit.getIpMax();
        }

        if (ipMin != null) {
            var newIpMin = ipMin.getValue();

            identifiableShortCircuitAdder.withIpMin(newIpMin);

            //convert to kA to report it like the user set it.
            var oldIpMinToReport = convertToKiloAmps(oldIpMin);
            var newIpMinToReport = convertToKiloAmps(newIpMin);
            reports.add(ModificationUtils.getInstance()
                    .buildModificationReport(oldIpMinToReport, newIpMinToReport, "Low short circuit current limit"));
        } else if (oldIpMin != null) {
            identifiableShortCircuitAdder.withIpMin(oldIpMin);
        }

        if (ipMax != null) {
            var newIpMax = ipMax.getValue();
            identifiableShortCircuitAdder.withIpMax(newIpMax);

            //Convert to kA to report it like the user set it.
            var oldIpMaxToReport = convertToKiloAmps(oldIpMax);
            var newIpMaxToReport = convertToKiloAmps(newIpMax);
            reports.add(ModificationUtils.getInstance()
                    .buildModificationReport(oldIpMaxToReport, newIpMaxToReport, "High short circuit current limit"));
        } else if (oldIpMax != null) {
            identifiableShortCircuitAdder.withIpMax(oldIpMax);
        }

        identifiableShortCircuitAdder.add();
        if (subReportNode != null) {
            reports.forEach(report -> insertReportNode(subReportNode, report));
        }
    }

    private static Double convertToKiloAmps(Double value) {
        return (value != null) ? value * 0.001 : null;
    }
}
