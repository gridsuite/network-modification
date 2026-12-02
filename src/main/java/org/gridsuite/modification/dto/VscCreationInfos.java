/**
 * Copyright (c) 2023, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package org.gridsuite.modification.dto;

import com.fasterxml.jackson.annotation.JsonTypeName;
import com.powsybl.commons.report.ReportNode;
import com.powsybl.iidm.network.HvdcLine;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Getter;
import lombok.NoArgsConstructor;
import lombok.Setter;
import lombok.ToString;
import lombok.experimental.SuperBuilder;
import org.gridsuite.modification.modifications.AbstractModification;
import org.gridsuite.modification.modifications.VscCreation;
import org.gridsuite.modification.modifications.data.VscConverterStationCreation;
import org.gridsuite.modification.search.ModificationTarget;

import java.util.stream.Stream;

/**
 * @author Seddik Yengui <seddik.yengui at rte-france.com>
 */

@SuperBuilder
@NoArgsConstructor
@Getter
@Setter
@ToString(callSuper = true)
@Schema(description = "VSC creation")
@JsonTypeName("VSC_CREATION")
public class VscCreationInfos extends EquipmentCreationInfos {
    @Schema(description = "DC nominal voltage")
    private Double nominalV;

    @Schema(description = "DC resistance")
    private Double r;

    @Schema(description = "Maximum active power ")
    private Double maxP;

    @Schema(description = "Operator active power limit (Side1->Side2)")
    private Float operatorActivePowerLimitFromSide1ToSide2;

    @Schema(description = "Operator active power limit (Side2->Side1)")
    private Float operatorActivePowerLimitFromSide2ToSide1;

    @Schema(description = "Converters mode")
    private HvdcLine.ConvertersMode convertersMode;

    @Schema(description = "Active power setpoint")
    private Double activePowerSetpoint;

    @Schema(description = "Angle droop active power control ")
    private Boolean angleDroopActivePowerControl;

    @Schema(description = "p0")
    private Float p0;

    @Schema(description = "droop")
    private Float droop;

    @Schema(description = "Converter station 1")
    private ConverterStationCreationInfos converterStation1;

    @Schema(description = "Converter station 2")
    private ConverterStationCreationInfos converterStation2;

    @Override
    public AbstractModification toModification() {
        return VscCreation.builder()
                .equipmentId(getEquipmentId())
                .properties(getProperties())
                .equipmentName(getEquipmentName())
                .nominalV(getNominalV())
                .r(getR())
                .maxP(getMaxP())
                .operatorActivePowerLimitFromSide1ToSide2(getOperatorActivePowerLimitFromSide1ToSide2())
                .operatorActivePowerLimitFromSide2ToSide1(getOperatorActivePowerLimitFromSide2ToSide1())
                .convertersMode(getConvertersMode())
                .activePowerSetpoint(getActivePowerSetpoint())
                .angleDroopActivePowerControl(getAngleDroopActivePowerControl())
                .p0(getP0())
                .droop(getDroop())
            .converterStation1(converterStationCreation(getConverterStation1()))
            .converterStation2(converterStationCreation(getConverterStation2()))
            .build();
    }

    private VscConverterStationCreation converterStationCreation(ConverterStationCreationInfos converterStationCreationInfos) {
        return VscConverterStationCreation.builder().lossFactor(converterStationCreationInfos.getLossFactor())
            .reactivePowerSetpoint(converterStationCreationInfos.getReactivePowerSetpoint())
            .voltageRegulationOn(converterStationCreationInfos.getVoltageRegulationOn())
            .voltageSetpoint(converterStationCreationInfos.getVoltageSetpoint())
            .reactiveCapabilityCurve(converterStationCreationInfos.getReactiveCapabilityCurve())
            .minQ(converterStationCreationInfos.getMinQ()).maxQ(converterStationCreationInfos.getMaxQ())
            .reactiveCapabilityCurvePoints(converterStationCreationInfos.getReactiveCapabilityCurvePoints())
            .equipmentId(converterStationCreationInfos.getEquipmentId()).properties(converterStationCreationInfos.getProperties())
            .equipmentName(converterStationCreationInfos.getEquipmentName())
            .voltageLevelId(converterStationCreationInfos.getVoltageLevelId())
            .busOrBusbarSectionId(converterStationCreationInfos.getBusOrBusbarSectionId())
            .connectionName(converterStationCreationInfos.getConnectionName())
            .connectionDirection(converterStationCreationInfos.getConnectionDirection())
            .connectionPosition(converterStationCreationInfos.getConnectionPosition())
            .terminalConnected(converterStationCreationInfos.isTerminalConnected())
            .build();
    }

    @Override
    public ReportNode createSubReportNode(ReportNode reportNode) {
        return reportNode.newReportNode()
                .withMessageTemplate("network.modification.vsc.creation")
                .withUntypedValue("vscId", getEquipmentId())
                .add();
    }

    @Override
    public Stream<ModificationTarget> getTargetsStream() {
        return Stream.of(super.getTargetsStream(), ModificationTarget.of(converterStation1), ModificationTarget.of(converterStation2))
            .flatMap(targets -> targets);
    }
}
