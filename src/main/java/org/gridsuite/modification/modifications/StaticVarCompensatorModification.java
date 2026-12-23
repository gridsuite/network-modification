/**
 * Copyright (c) 2026, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.modifications;

import com.powsybl.commons.report.ReportNode;
import com.powsybl.commons.report.TypedValue;
import com.powsybl.iidm.network.Network;
import com.powsybl.iidm.network.StaticVarCompensator;
import com.powsybl.iidm.network.Terminal;
import com.powsybl.iidm.network.extensions.ConnectablePosition;
import com.powsybl.iidm.network.extensions.ConnectablePositionAdder;
import com.powsybl.iidm.network.extensions.StandbyAutomaton;
import com.powsybl.iidm.network.extensions.StandbyAutomatonAdder;
import com.powsybl.iidm.network.regulation.RegulationMode;
import com.powsybl.iidm.network.regulation.VoltageRegulation;
import lombok.AccessLevel;
import lombok.Builder;
import lombok.EqualsAndHashCode;
import lombok.Getter;
import lombok.NoArgsConstructor;
import lombok.Setter;
import org.gridsuite.modification.ModificationType;
import org.gridsuite.modification.dto.AttributeModification;
import org.gridsuite.modification.dto.FreePropertyInfos;
import org.gridsuite.modification.dto.OperationType;
import org.gridsuite.modification.dto.VoltageRegulationType;
import org.gridsuite.modification.error.NetworkModificationException;
import org.gridsuite.modification.report.NetworkModificationReportResourceBundle;
import org.gridsuite.modification.utils.ModificationUtils;
import org.gridsuite.modification.utils.PropertiesUtils;

import java.util.ArrayList;
import java.util.List;

import static org.gridsuite.modification.error.NetworkModificationExceptionType.MODIFY_STATIC_VAR_COMPENSATOR_ERROR;
import static org.gridsuite.modification.error.NetworkModificationExceptionType.STATIC_VAR_COMPENSATOR_NOT_FOUND;
import static org.gridsuite.modification.utils.ModificationUtils.checkIsNotNegativeValue;
import static org.gridsuite.modification.utils.ModificationUtils.getFinalValue;
import static org.gridsuite.modification.utils.ModificationUtils.hasValue;
import static org.gridsuite.modification.utils.ModificationUtils.isRegulatingTerminalModified;
import static org.gridsuite.modification.utils.ModificationUtils.setRegulatingTargetQ;
import static org.gridsuite.modification.utils.ModificationUtils.setRegulatingTargetV;

/**
 * @author Ghazwa Rehili <ghazwa.rehili at rte-france.com>
 */
@Getter
@Setter
@EqualsAndHashCode(callSuper = true)
@NoArgsConstructor(access = AccessLevel.PRIVATE)
public class StaticVarCompensatorModification extends AbstractInjectionModification {

    public static final java.lang.String STANDBY_FIELD = "Standby";
    public static final java.lang.String FIXED_PART_OF_SUSCEPTANCE_FIELD = "Fixed part of susceptance";
    public static final java.lang.String LOW_VOLTAGE_SET_POINT_FIELD = "Low voltage set point";
    public static final java.lang.String HIGH_VOLTAGE_SET_POINT_FIELD = "High voltage set point";
    public static final java.lang.String LOW_VOLTAGE_THRESHOLD_FIELD = "Low voltage threshold";
    public static final java.lang.String HIGH_VOLTAGE_THRESHOLD_FIELD = "High voltage threshold";
    private AttributeModification<Double> maxSusceptance;
    private AttributeModification<Double> minSusceptance;
    private AttributeModification<Double> maxQAtNominalV;
    private AttributeModification<Double> minQAtNominalV;
    private AttributeModification<RegulationMode> regulationMode;
    private AttributeModification<Boolean> regulating;
    private AttributeModification<Double> voltageSetpoint;
    private AttributeModification<Double> reactivePowerSetpoint;
    private AttributeModification<VoltageRegulationType> voltageRegulationType;
    private AttributeModification<String> regulatingTerminalId;
    private AttributeModification<String> regulatingTerminalType;
    private AttributeModification<String> regulatingTerminalVlId;
    private AttributeModification<Boolean> standbyAutomatonOn;
    private AttributeModification<Boolean> standby;
    private AttributeModification<Double> b0;
    private AttributeModification<Double> q0;
    private AttributeModification<Double> lowVoltageSetpoint;
    private AttributeModification<Double> highVoltageSetpoint;
    private AttributeModification<Double> lowVoltageThreshold;
    private AttributeModification<Double> highVoltageThreshold;

    @Builder
    public StaticVarCompensatorModification(String equipmentId, List<FreePropertyInfos> properties,
                                            AttributeModification<String> equipmentName,
                                            AttributeModification<String> voltageLevelId,
                                            AttributeModification<String> busOrBusbarSectionId,
                                            AttributeModification<String> connectionName,
                                            AttributeModification<ConnectablePosition.Direction> connectionDirection,
                                            AttributeModification<Integer> connectionPosition,
                                            AttributeModification<Boolean> terminalConnected,
                                            AttributeModification<Double> pMeasurementValue,
                                            AttributeModification<Boolean> pMeasurementValidity,
                                            AttributeModification<Double> qMeasurementValue,
                                            AttributeModification<Boolean> qMeasurementValidity,
                                            AttributeModification<Double> maxSusceptance,
                                            AttributeModification<Double> minSusceptance,
                                            AttributeModification<Double> maxQAtNominalV,
                                            AttributeModification<Double> minQAtNominalV,
                                            AttributeModification<RegulationMode> regulationMode,
                                            AttributeModification<Boolean> regulating,
                                            AttributeModification<Double> voltageSetpoint,
                                            AttributeModification<Double> reactivePowerSetpoint,
                                            AttributeModification<VoltageRegulationType> voltageRegulationType,
                                            AttributeModification<String> regulatingTerminalId,
                                            AttributeModification<String> regulatingTerminalType,
                                            AttributeModification<String> regulatingTerminalVlId,
                                            AttributeModification<Boolean> standbyAutomatonOn,
                                            AttributeModification<Boolean> standby,
                                            AttributeModification<Double> b0,
                                            AttributeModification<Double> q0,
                                            AttributeModification<Double> lowVoltageSetpoint,
                                            AttributeModification<Double> highVoltageSetpoint,
                                            AttributeModification<Double> lowVoltageThreshold,
                                            AttributeModification<Double> highVoltageThreshold) {
        super(equipmentId, properties, equipmentName, voltageLevelId, busOrBusbarSectionId, connectionName,
            connectionDirection, connectionPosition, terminalConnected, pMeasurementValue, pMeasurementValidity,
            qMeasurementValue, qMeasurementValidity);
        this.maxSusceptance = maxSusceptance;
        this.minSusceptance = minSusceptance;
        this.maxQAtNominalV = maxQAtNominalV;
        this.minQAtNominalV = minQAtNominalV;
        this.regulationMode = regulationMode;
        this.regulating = regulating;
        this.voltageSetpoint = voltageSetpoint;
        this.reactivePowerSetpoint = reactivePowerSetpoint;
        this.voltageRegulationType = voltageRegulationType;
        this.regulatingTerminalId = regulatingTerminalId;
        this.regulatingTerminalType = regulatingTerminalType;
        this.regulatingTerminalVlId = regulatingTerminalVlId;
        this.standbyAutomatonOn = standbyAutomatonOn;
        this.standby = standby;
        this.b0 = b0;
        this.q0 = q0;
        this.lowVoltageSetpoint = lowVoltageSetpoint;
        this.highVoltageSetpoint = highVoltageSetpoint;
        this.lowVoltageThreshold = lowVoltageThreshold;
        this.highVoltageThreshold = highVoltageThreshold;
    }

    @Override
    public void check(Network network) throws NetworkModificationException {
        StaticVarCompensator staticVarCompensator = network.getStaticVarCompensator(equipmentId);
        if (staticVarCompensator == null) {
            throw new NetworkModificationException(STATIC_VAR_COMPENSATOR_NOT_FOUND,
                    "Static var compensator " + equipmentId + " does not exist in network");
        }
        String errorMessage = "Static var compensator '" + equipmentId + "' : ";

        ModificationUtils.getInstance().checkVoltageLevelModification(network, voltageLevelId, busOrBusbarSectionId, staticVarCompensator.getTerminal());
        if (voltageSetpoint != null) {
            checkIsNotNegativeValue(errorMessage, voltageSetpoint.getValue(), MODIFY_STATIC_VAR_COMPENSATOR_ERROR, "voltage set point");
        }
        if (regulationMode != null && regulationMode.getValue() == null) {
            throw new NetworkModificationException(MODIFY_STATIC_VAR_COMPENSATOR_ERROR, errorMessage + "Regulation mode can not be unset");
        }
        checkLimitsAndSetpoints(network, staticVarCompensator);
        checkStandbyAutomaton(network, staticVarCompensator, errorMessage);
        ModificationUtils.getInstance().checkEnableRegulation(
                voltageRegulationType,
                regulatingTerminalId,
                regulatingTerminalType,
                regulatingTerminalVlId,
                staticVarCompensator.getTerminal(),
                staticVarCompensator.getRegulatingTerminal(),
                network,
                MODIFY_STATIC_VAR_COMPENSATOR_ERROR,
                errorMessage);
    }

    private void checkLimitsAndSetpoints(Network network, StaticVarCompensator staticVarCompensator) {
        double nominalV = getFinalNominalV(network, staticVarCompensator);
        Double finalMinSusceptance = null;
        Double finalMaxSusceptance = null;
        Double finalMinQAtNominalV = null;
        Double finalMaxQAtNominalV = null;
        if (isQAtNominalVModification()) {
            // limits are checked in Q so that the error message matches the values entered by the user
            finalMinQAtNominalV = hasValue(minQAtNominalV) ? minQAtNominalV.getValue() : toQAtNominalV(staticVarCompensator.getBmin(), nominalV);
            finalMaxQAtNominalV = hasValue(maxQAtNominalV) ? maxQAtNominalV.getValue() : toQAtNominalV(staticVarCompensator.getBmax(), nominalV);
        } else {
            finalMinSusceptance = getFinalValue(toSusceptanceModification(minSusceptance, minQAtNominalV, nominalV), staticVarCompensator.getBmin());
            finalMaxSusceptance = getFinalValue(toSusceptanceModification(maxSusceptance, maxQAtNominalV, nominalV), staticVarCompensator.getBmax());
        }
        RegulationMode regulationModeToCheck = null;
        if (getFinalRegulating(staticVarCompensator)) {
            regulationModeToCheck = getFinalRegulationMode(staticVarCompensator);
        }
        // the network values can be NaN : they are considered as not set
        ModificationUtils.getInstance().checkStaticVarCompensatorLimits(equipmentId, MODIFY_STATIC_VAR_COMPENSATOR_ERROR,
                finalMinSusceptance, finalMaxSusceptance, finalMinQAtNominalV, finalMaxQAtNominalV);
        ModificationUtils.getInstance().checkStaticVarCompensatorSetPoints(equipmentId, MODIFY_STATIC_VAR_COMPENSATOR_ERROR,
                regulationModeToCheck,
                nanToNull(getFinalValue(voltageSetpoint, staticVarCompensator.getRegulatingTargetV())),
                nanToNull(getFinalValue(reactivePowerSetpoint, staticVarCompensator.getRegulatingTargetQ())));
    }

    private void checkStandbyAutomaton(Network network, StaticVarCompensator staticVarCompensator, String errorMessage) {
        if (isStandbyAutomatonRemoved()) {
            return;
        }
        StandbyAutomaton standbyAutomaton = staticVarCompensator.getExtension(StandbyAutomaton.class);
        boolean isStandbyAutomatonAdded = standbyAutomaton == null && isStandbyAutomatonAddRequested();
        if (standbyAutomaton == null && !isStandbyAutomatonAdded) {
            return;
        }
        if (isStandbyAutomatonAdded && !getStandbyAutomatonCreationMissingFields().isEmpty()) {
            // the automaton is not created : the error is reported when applying the modification
            return;
        }
        if (standby != null && standby.getValue() == null) {
            throw new NetworkModificationException(MODIFY_STATIC_VAR_COMPENSATOR_ERROR, errorMessage + "Standby automaton standby can not be unset");
        }

        double previousB0 = Double.NaN;
        double previousLowVoltageSetpoint = Double.NaN;
        double previousHighVoltageSetpoint = Double.NaN;
        double previousLowVoltageThreshold = Double.NaN;
        double previousHighVoltageThreshold = Double.NaN;
        if (standbyAutomaton != null) {
            previousB0 = standbyAutomaton.getB0();
            previousLowVoltageSetpoint = standbyAutomaton.getLowVoltageSetpoint();
            previousHighVoltageSetpoint = standbyAutomaton.getHighVoltageSetpoint();
            previousLowVoltageThreshold = standbyAutomaton.getLowVoltageThreshold();
            previousHighVoltageThreshold = standbyAutomaton.getHighVoltageThreshold();
        }

        double nominalV = getFinalNominalV(network, staticVarCompensator);
        Double finalB0 = getFinalValue(toSusceptanceModification(b0, q0, nominalV), previousB0);
        Double finalLowVoltageSetpoint = getFinalValue(lowVoltageSetpoint, previousLowVoltageSetpoint);
        Double finalHighVoltageSetpoint = getFinalValue(highVoltageSetpoint, previousHighVoltageSetpoint);
        Double finalLowVoltageThreshold = getFinalValue(lowVoltageThreshold, previousLowVoltageThreshold);
        Double finalHighVoltageThreshold = getFinalValue(highVoltageThreshold, previousHighVoltageThreshold);
        boolean finalStandby = getFinalStandby(standbyAutomaton);

        checkIsSet(finalB0, errorMessage, FIXED_PART_OF_SUSCEPTANCE_FIELD);
        checkIsSet(finalLowVoltageSetpoint, errorMessage, "low voltage set point");
        checkIsSet(finalHighVoltageSetpoint, errorMessage, "high voltage set point");
        checkIsSet(finalLowVoltageThreshold, errorMessage, "low voltage threshold");
        checkIsSet(finalHighVoltageThreshold, errorMessage, "high voltage threshold");
        checkIsNotNegativeValue(errorMessage, finalLowVoltageSetpoint, MODIFY_STATIC_VAR_COMPENSATOR_ERROR, "low voltage set point");
        checkIsNotNegativeValue(errorMessage, finalHighVoltageSetpoint, MODIFY_STATIC_VAR_COMPENSATOR_ERROR, "high voltage set point");
        checkIsNotNegativeValue(errorMessage, finalLowVoltageThreshold, MODIFY_STATIC_VAR_COMPENSATOR_ERROR, "low voltage threshold");
        checkIsNotNegativeValue(errorMessage, finalHighVoltageThreshold, MODIFY_STATIC_VAR_COMPENSATOR_ERROR, "high voltage threshold");

        if (finalStandby && finalLowVoltageThreshold >= finalHighVoltageThreshold) {
            throw new NetworkModificationException(MODIFY_STATIC_VAR_COMPENSATOR_ERROR,
                    errorMessage + "Low voltage threshold is expected to be lower than high voltage threshold when standby is on");
        }

        checkB0InSusceptanceRange(staticVarCompensator, finalB0, nominalV, isStandbyAutomatonAdded, errorMessage);
        checkStandbyRegulationMode(staticVarCompensator, finalStandby, isStandbyAutomatonAdded, errorMessage);
    }

    private void checkB0InSusceptanceRange(StaticVarCompensator staticVarCompensator, double finalB0, double nominalV,
                                           boolean isStandbyAutomatonAdded, String errorMessage) {
        boolean isSusceptanceRangeModified = minSusceptance != null || maxSusceptance != null || minQAtNominalV != null || maxQAtNominalV != null;
        if (isStandbyAutomatonAdded || b0 != null || q0 != null || isSusceptanceRangeModified) {
            double finalMinSusceptance = getFinalValue(toSusceptanceModification(minSusceptance, minQAtNominalV, nominalV), staticVarCompensator.getBmin());
            double finalMaxSusceptance = getFinalValue(toSusceptanceModification(maxSusceptance, maxQAtNominalV, nominalV), staticVarCompensator.getBmax());
            if (finalB0 < finalMinSusceptance || finalB0 > finalMaxSusceptance) {
                throw new NetworkModificationException(MODIFY_STATIC_VAR_COMPENSATOR_ERROR,
                        errorMessage + "b0 must be within the range of minimum susceptance and maximum susceptance");
            }
        }
    }

    private void checkStandbyRegulationMode(StaticVarCompensator staticVarCompensator, boolean finalStandby,
                                            boolean isStandbyAutomatonAdded, String errorMessage) {
        boolean isStandbyOrRegulationModeModified = isStandbyAutomatonAdded || standby != null || regulationMode != null;
        if (isStandbyOrRegulationModeModified && finalStandby
                && getFinalRegulationMode(staticVarCompensator) != RegulationMode.VOLTAGE) {
            throw new NetworkModificationException(MODIFY_STATIC_VAR_COMPENSATOR_ERROR, errorMessage + "Standby is only supported in Voltage Regulation mode");
        }
    }

    @Override
    public void apply(Network network, ReportNode subReportNode) {
        StaticVarCompensator staticVarCompensator = network.getStaticVarCompensator(equipmentId);
        // nominal voltage before the feeder bay move, to report the previous fixed part of Q at nominal voltage
        double oldNominalV = staticVarCompensator.getTerminal().getVoltageLevel().getNominalV();
        ModificationUtils.getInstance().applyElementaryModifications(staticVarCompensator::setName,
                () -> staticVarCompensator.getOptionalName().orElse("No value"), equipmentName, subReportNode, "Name");
        // the feeder bay is moved first : the limits in Q are converted with the nominal voltage of the new voltage level
        modifyConnectivity(staticVarCompensator, subReportNode);
        modifyLimitsAndSetpoints(staticVarCompensator, subReportNode);
        modifyStandbyAutomaton(staticVarCompensator, oldNominalV, subReportNode);
        updateMeasurements(staticVarCompensator, subReportNode);
        PropertiesUtils.applyProperties(staticVarCompensator, subReportNode, properties, "network.modification.StaticVarCompensatorProperties");
    }

    @Override
    public String getName() {
        return ModificationType.STATIC_VAR_COMPENSATOR_MODIFICATION.name();
    }

    private void modifyConnectivity(StaticVarCompensator staticVarCompensator, ReportNode subReportNode) {
        List<ReportNode> connectivityReports = ModificationUtils.getInstance().moveFeederBayAndReturnReports(staticVarCompensator,
                staticVarCompensator.getTerminal(), voltageLevelId, busOrBusbarSectionId);
        ConnectablePosition<StaticVarCompensator> connectablePosition = staticVarCompensator.getExtension(ConnectablePosition.class);
        ConnectablePositionAdder<StaticVarCompensator> connectablePositionAdder = staticVarCompensator.newExtension(ConnectablePositionAdder.class);
        ModificationUtils.getInstance().modifyInjectionConnectivityAttributes(connectablePosition, connectablePositionAdder,
                staticVarCompensator, this, subReportNode, connectivityReports);
    }

    private void modifyLimitsAndSetpoints(StaticVarCompensator staticVarCompensator, ReportNode subReportNode) {
        List<ReportNode> reports = new ArrayList<>();
        modifyLimits(staticVarCompensator, reports);
        modifyRegulation(staticVarCompensator, reports);
        modifyRegulatingTerminal(staticVarCompensator, reports);
        ModificationUtils.getInstance().reportModifications(subReportNode, reports, "network.modification.LimitsAndSetpoints");
    }

    private void modifyLimits(StaticVarCompensator staticVarCompensator, List<ReportNode> reports) {
        double nominalV = staticVarCompensator.getTerminal().getVoltageLevel().getNominalV();
        if (isQAtNominalVModification()) {
            // reported in Q, as entered by the user
            reports.add(ModificationUtils.getInstance().applyElementaryModificationsAndReturnReport(
                    q -> staticVarCompensator.setBmin(toSusceptance(q, nominalV)), () -> toQAtNominalV(staticVarCompensator.getBmin(), nominalV),
                    hasValue(minQAtNominalV) ? minQAtNominalV : null, "Q min at nominal voltage"));
            reports.add(ModificationUtils.getInstance().applyElementaryModificationsAndReturnReport(
                    q -> staticVarCompensator.setBmax(toSusceptance(q, nominalV)), () -> toQAtNominalV(staticVarCompensator.getBmax(), nominalV),
                    hasValue(maxQAtNominalV) ? maxQAtNominalV : null, "Q max at nominal voltage"));
            return;
        }
        reports.add(ModificationUtils.getInstance().applyElementaryModificationsAndReturnReport(staticVarCompensator::setBmin, staticVarCompensator::getBmin,
                toSusceptanceModification(minSusceptance, minQAtNominalV, nominalV), "Susceptance min"));
        reports.add(ModificationUtils.getInstance().applyElementaryModificationsAndReturnReport(staticVarCompensator::setBmax, staticVarCompensator::getBmax,
                toSusceptanceModification(maxSusceptance, maxQAtNominalV, nominalV), "Susceptance max"));
    }

    private void modifyRegulation(StaticVarCompensator staticVarCompensator, List<ReportNode> reports) {
        if (voltageSetpoint == null && reactivePowerSetpoint == null && regulationMode == null && regulating == null) {
            return;
        }
        boolean oldRegulating = staticVarCompensator.isRegulating();
        boolean finalRegulating = getFinalRegulating(staticVarCompensator);

        // the set points follow the final regulation mode: the mode is changed first, with the regulation off
        double oldVoltageSetpoint = staticVarCompensator.getRegulatingTargetV();
        double oldReactivePowerSetpoint = staticVarCompensator.getRegulatingTargetQ();
        VoltageRegulation voltageRegulation = staticVarCompensator.getVoltageRegulation();
        if (voltageRegulation == null && (regulationMode != null || finalRegulating)) {
            voltageRegulation = staticVarCompensator.newVoltageRegulation().withRegulating(false).build();
        }
        ReportNode regulationModeReport = null;
        if (voltageRegulation != null) {
            voltageRegulation.setRegulating(false);
            regulationModeReport = ModificationUtils.getInstance().applyElementaryModificationsAndReturnReport(voltageRegulation::setMode,
                    voltageRegulation::getMode, regulationMode, "Regulation mode");
            setRegulatingTargetV(staticVarCompensator, oldVoltageSetpoint);
            setRegulatingTargetQ(staticVarCompensator, oldReactivePowerSetpoint);
        }
        reports.add(ModificationUtils.getInstance().applyElementaryModificationsAndReturnReport(
                value -> setRegulatingTargetV(staticVarCompensator, value != null ? value : Double.NaN),
                staticVarCompensator::getRegulatingTargetV, voltageSetpoint, "Voltage set point"));
        reports.add(ModificationUtils.getInstance().applyElementaryModificationsAndReturnReport(
                value -> setRegulatingTargetQ(staticVarCompensator, value != null ? value : Double.NaN),
                staticVarCompensator::getRegulatingTargetQ, reactivePowerSetpoint, "Reactive power set point"));
        reports.add(regulationModeReport);
        if (voltageRegulation != null) {
            voltageRegulation.setRegulating(finalRegulating);
        }
        if (oldRegulating != finalRegulating) {
            reports.add(ModificationUtils.getInstance().buildModificationReport(oldRegulating, finalRegulating, "Regulating"));
        }
    }

    private void modifyRegulatingTerminal(StaticVarCompensator staticVarCompensator, List<ReportNode> reports) {
        if (!isRegulatingTerminalModified(voltageRegulationType)) {
            return;
        }
        String oldVoltageLevel = null;
        String oldEquipment = null;
        Terminal oldRegulatingTerminal = staticVarCompensator.getRegulatingTerminal();
        if (oldRegulatingTerminal != null && !oldRegulatingTerminal.equals(staticVarCompensator.getTerminal())) {
            oldVoltageLevel = oldRegulatingTerminal.getVoltageLevel().getId();
            oldEquipment = oldRegulatingTerminal.getConnectable().getType().name() + ":" + oldRegulatingTerminal.getConnectable().getId();
        }

        if (voltageRegulationType.getValue() == VoltageRegulationType.LOCAL) {
            if (oldEquipment != null) {
                ModificationUtils.setRegulatingTerminal(staticVarCompensator, null);
                reports.add(ModificationUtils.getInstance().buildModificationReport(oldVoltageLevel, null, "Voltage level"));
                reports.add(ModificationUtils.getInstance().buildModificationReport(oldEquipment, null, "Equipment"));
            }
            return;
        }

        if (regulatingTerminalId != null && regulatingTerminalType != null && regulatingTerminalVlId != null) {
            Terminal newRegulatingTerminal = ModificationUtils.getInstance().getTerminalFromIdentifiable(staticVarCompensator.getNetwork(),
                    regulatingTerminalId.getValue(), regulatingTerminalType.getValue(), regulatingTerminalVlId.getValue());
            ModificationUtils.setRegulatingTerminal(staticVarCompensator, newRegulatingTerminal);
            reports.add(ModificationUtils.getInstance().buildModificationReport(oldVoltageLevel, regulatingTerminalVlId.getValue(), "Voltage level"));
            reports.add(ModificationUtils.getInstance().buildModificationReport(oldEquipment,
                    regulatingTerminalType.getValue() + ":" + regulatingTerminalId.getValue(), "Equipment"));
        }
    }

    private void modifyStandbyAutomaton(StaticVarCompensator staticVarCompensator, double oldNominalV, ReportNode subReportNode) {
        StandbyAutomaton standbyAutomaton = staticVarCompensator.getExtension(StandbyAutomaton.class);
        if (isStandbyAutomatonRemoved()) {
            if (standbyAutomaton != null) {
                staticVarCompensator.removeExtension(StandbyAutomaton.class);
                subReportNode.newReportNode()
                        .withMessageTemplate("network.modification.StandbyAutomatonRemoved")
                        .withSeverity(TypedValue.INFO_SEVERITY)
                        .add();
            }
            return;
        }
        double nominalV = staticVarCompensator.getTerminal().getVoltageLevel().getNominalV();
        List<ReportNode> reports = new ArrayList<>();
        if (standbyAutomaton == null) {
            if (isStandbyAutomatonAddRequested()) {
                List<String> missingFields = getStandbyAutomatonCreationMissingFields();
                if (missingFields.isEmpty()) {
                    addStandbyAutomaton(staticVarCompensator, nominalV, reports);
                } else {
                    reports.add(ReportNode.newRootReportNode()
                            .withResourceBundles(NetworkModificationReportResourceBundle.BASE_NAME)
                            .withMessageTemplate("network.modification.StandbyAutomatonCreationMissingFields")
                            .withUntypedValue("fields", String.join(", ", missingFields))
                            .withSeverity(TypedValue.ERROR_SEVERITY)
                            .build());
                }
            }
        } else {
            modifyExistingStandbyAutomaton(standbyAutomaton, oldNominalV, nominalV, reports);
        }
        ModificationUtils.getInstance().reportModifications(subReportNode, reports, "network.modification.StandbyAutomatonModification");
    }

    private void addStandbyAutomaton(StaticVarCompensator staticVarCompensator, double nominalV, List<ReportNode> reports) {
        boolean newStandby = getFinalStandby(null);
        double newB0 = toSusceptanceModification(b0, q0, nominalV).getValue();
        staticVarCompensator.newExtension(StandbyAutomatonAdder.class)
                .withStandbyStatus(newStandby)
                .withB0(newB0)
                .withLowVoltageSetpoint(lowVoltageSetpoint.getValue())
                .withHighVoltageSetpoint(highVoltageSetpoint.getValue())
                .withLowVoltageThreshold(lowVoltageThreshold.getValue())
                .withHighVoltageThreshold(highVoltageThreshold.getValue())
                .add();
        reports.add(ModificationUtils.getInstance().buildModificationReport(null, newStandby, STANDBY_FIELD));
        if (b0 != null) {
            reports.add(ModificationUtils.getInstance().buildModificationReport(null, newB0, FIXED_PART_OF_SUSCEPTANCE_FIELD));
        } else {
            reports.add(ModificationUtils.getInstance().buildModificationReport(null, q0.getValue(), "Fixed part of Q at nominal voltage"));
        }
        reports.add(ModificationUtils.getInstance().buildModificationReport(null, lowVoltageSetpoint.getValue(), LOW_VOLTAGE_SET_POINT_FIELD));
        reports.add(ModificationUtils.getInstance().buildModificationReport(null, highVoltageSetpoint.getValue(), HIGH_VOLTAGE_SET_POINT_FIELD));
        reports.add(ModificationUtils.getInstance().buildModificationReport(null, lowVoltageThreshold.getValue(), LOW_VOLTAGE_THRESHOLD_FIELD));
        reports.add(ModificationUtils.getInstance().buildModificationReport(null, highVoltageThreshold.getValue(), HIGH_VOLTAGE_THRESHOLD_FIELD));
    }

    private void modifyExistingStandbyAutomaton(StandbyAutomaton standbyAutomaton, double oldNominalV, double nominalV, List<ReportNode> reports) {
        boolean oldStandby = standbyAutomaton.isStandby();
        boolean newStandby = getFinalStandby(standbyAutomaton);
        boolean isVoltageConfigModified = lowVoltageSetpoint != null || highVoltageSetpoint != null
                || lowVoltageThreshold != null || highVoltageThreshold != null;

        // the thresholds can be checked against each other only when standby is off
        if (isVoltageConfigModified && oldStandby) {
            standbyAutomaton.setStandby(false);
        }
        reports.add(ModificationUtils.getInstance().applyElementaryModificationsAndReturnReport(standbyAutomaton::setLowVoltageSetpoint,
                standbyAutomaton::getLowVoltageSetpoint, lowVoltageSetpoint, LOW_VOLTAGE_SET_POINT_FIELD));
        reports.add(ModificationUtils.getInstance().applyElementaryModificationsAndReturnReport(standbyAutomaton::setHighVoltageSetpoint,
                standbyAutomaton::getHighVoltageSetpoint, highVoltageSetpoint, HIGH_VOLTAGE_SET_POINT_FIELD));
        reports.add(ModificationUtils.getInstance().applyElementaryModificationsAndReturnReport(standbyAutomaton::setLowVoltageThreshold,
                standbyAutomaton::getLowVoltageThreshold, lowVoltageThreshold, LOW_VOLTAGE_THRESHOLD_FIELD));
        reports.add(ModificationUtils.getInstance().applyElementaryModificationsAndReturnReport(standbyAutomaton::setHighVoltageThreshold,
                standbyAutomaton::getHighVoltageThreshold, highVoltageThreshold, HIGH_VOLTAGE_THRESHOLD_FIELD));
        if (standbyAutomaton.isStandby() != newStandby) {
            standbyAutomaton.setStandby(newStandby);
        }
        if (standby != null) {
            reports.add(ModificationUtils.getInstance().buildModificationReport(oldStandby, newStandby, STANDBY_FIELD));
        }

        if (b0 != null) {
            reports.add(ModificationUtils.getInstance().applyElementaryModificationsAndReturnReport(standbyAutomaton::setB0,
                    standbyAutomaton::getB0, b0, FIXED_PART_OF_SUSCEPTANCE_FIELD));
        } else if (hasValue(q0)) {
            double oldQ0 = toQAtNominalV(standbyAutomaton.getB0(), oldNominalV);
            standbyAutomaton.setB0(toSusceptance(q0.getValue(), nominalV));
            reports.add(ModificationUtils.getInstance().buildModificationReport(oldQ0, q0.getValue(), "Fixed part of Q at nominal voltage"));
        }
    }

    private boolean isStandbyAutomatonOn() {
        return standbyAutomatonOn != null && Boolean.TRUE.equals(standbyAutomatonOn.getValue());
    }

    private boolean isStandbyAutomatonAddRequested() {
        return isStandbyAutomatonOn() || isStandbyAutomatonFieldModified();
    }

    private List<String> getStandbyAutomatonCreationMissingFields() {
        List<String> missingFields = new ArrayList<>();
        if (!hasValue(standby)) {
            missingFields.add(STANDBY_FIELD);
        }
        if (!hasValue(b0) && !hasValue(q0)) {
            missingFields.add(FIXED_PART_OF_SUSCEPTANCE_FIELD);
        }
        if (!hasValue(lowVoltageSetpoint)) {
            missingFields.add(LOW_VOLTAGE_SET_POINT_FIELD);
        }
        if (!hasValue(highVoltageSetpoint)) {
            missingFields.add(HIGH_VOLTAGE_SET_POINT_FIELD);
        }
        if (!hasValue(lowVoltageThreshold)) {
            missingFields.add(LOW_VOLTAGE_THRESHOLD_FIELD);
        }
        if (!hasValue(highVoltageThreshold)) {
            missingFields.add(HIGH_VOLTAGE_THRESHOLD_FIELD);
        }
        return missingFields;
    }

    private boolean isStandbyAutomatonRemoved() {
        return standbyAutomatonOn != null && Boolean.FALSE.equals(standbyAutomatonOn.getValue());
    }

    private boolean isStandbyAutomatonFieldModified() {
        return standby != null || b0 != null || q0 != null
                || lowVoltageSetpoint != null || highVoltageSetpoint != null
                || lowVoltageThreshold != null || highVoltageThreshold != null;
    }

    private boolean getFinalStandby(StandbyAutomaton standbyAutomaton) {
        if (hasValue(standby)) {
            return standby.getValue();
        }
        return standbyAutomaton != null && standbyAutomaton.isStandby();
    }

    private double getFinalNominalV(Network network, StaticVarCompensator staticVarCompensator) {
        if (hasValue(voltageLevelId)) {
            return ModificationUtils.getInstance().getVoltageLevel(network, voltageLevelId.getValue()).getNominalV();
        }
        return staticVarCompensator.getTerminal().getVoltageLevel().getNominalV();
    }

    private static void checkIsSet(Double value, String errorMessage, String fieldName) {
        if (nanToNull(value) == null) {
            throw new NetworkModificationException(MODIFY_STATIC_VAR_COMPENSATOR_ERROR, errorMessage + "Standby automaton " + fieldName + " is not set");
        }
    }

    private boolean getFinalRegulating(StaticVarCompensator staticVarCompensator) {
        if (hasValue(regulating)) {
            return regulating.getValue();
        }
        return staticVarCompensator.isRegulating();
    }

    private RegulationMode getFinalRegulationMode(StaticVarCompensator staticVarCompensator) {
        if (regulationMode != null) {
            return regulationMode.getValue();
        }
        VoltageRegulation voltageRegulation = staticVarCompensator.getVoltageRegulation();
        return voltageRegulation != null ? voltageRegulation.getMode() : null;
    }

    /**
     * The limits are entered in Q at nominal voltage (and not in susceptance) when no susceptance is modified.
     */
    private boolean isQAtNominalVModification() {
        return minSusceptance == null && maxSusceptance == null && (hasValue(minQAtNominalV) || hasValue(maxQAtNominalV));
    }

    /**
     * The susceptance takes precedence over the Q at nominal voltage, as in the creation.
     */
    private static AttributeModification<Double> toSusceptanceModification(AttributeModification<Double> susceptance,
                                                                          AttributeModification<Double> qAtNominalV,
                                                                          double nominalV) {
        if (susceptance != null) {
            return susceptance;
        }
        if (hasValue(qAtNominalV)) {
            return new AttributeModification<>(toSusceptance(qAtNominalV.getValue(), nominalV), OperationType.SET);
        }
        return null;
    }

    private static double toSusceptance(double qAtNominalV, double nominalV) {
        return qAtNominalV / Math.pow(nominalV, 2);
    }

    private static double toQAtNominalV(double susceptance, double nominalV) {
        return susceptance * Math.pow(nominalV, 2);
    }

    private static Double nanToNull(Double value) {
        return value == null || Double.isNaN(value) ? null : value;
    }
}
