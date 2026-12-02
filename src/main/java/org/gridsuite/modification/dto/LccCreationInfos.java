/**
 * Copyright (c) 2024, RTE (http://www.rte-france.com)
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
import org.gridsuite.modification.modifications.LccCreation;
import org.gridsuite.modification.modifications.data.LccConverterStationCreation;
import org.gridsuite.modification.search.ModificationTarget;

import java.util.stream.Stream;

/**
 * @author Ghazwa Rehili <ghazwa.rehili at rte-france.com>
 */

@SuperBuilder
@NoArgsConstructor
@Getter
@Setter
@ToString(callSuper = true)
@Schema(description = "LCC creation")
@JsonTypeName("LCC_CREATION")
public class LccCreationInfos extends EquipmentCreationInfos {
    @Schema(description = "DC nominal voltage")
    private Double nominalV;

    @Schema(description = "DC resistance")
    private Double r;

    @Schema(description = "Maximum active power")
    private Double maxP;

    @Schema(description = "Converters mode")
    private HvdcLine.ConvertersMode convertersMode;

    @Schema(description = "Active power setpoint")
    private Double activePowerSetpoint;

    @Schema(description = "Converter station 1")
    private LccConverterStationCreationInfos converterStation1;

    @Schema(description = "Converter station 2")
    private LccConverterStationCreationInfos converterStation2;

    @Override
    public AbstractModification toModification() {
        return LccCreation.builder()
                .equipmentId(getEquipmentId())
                .properties(getProperties())
                .equipmentName(getEquipmentName())
                .nominalV(getNominalV())
                .r(getR())
                .maxP(getMaxP())
                .convertersMode(getConvertersMode())
                .activePowerSetpoint(getActivePowerSetpoint())
                .converterStation1(converterStationCreation(getConverterStation1()))
                .converterStation2(converterStationCreation(getConverterStation2()))
                .build();
    }

    private LccConverterStationCreation converterStationCreation(LccConverterStationCreationInfos converterStationCreationInfos) {
        return LccConverterStationCreation.builder()
            .lossFactor(converterStationCreationInfos.getLossFactor())
            .powerFactor(converterStationCreationInfos.getPowerFactor())
            .shuntCompensatorsOnSide(converterStationCreationInfos.getShuntCompensatorsOnSide())
            .equipmentId(converterStationCreationInfos.getEquipmentId())
            .properties(converterStationCreationInfos.getProperties())
            .equipmentName(converterStationCreationInfos.getEquipmentName())
            .voltageLevelId(converterStationCreationInfos.getVoltageLevelId())
            .busOrBusbarSectionId(converterStationCreationInfos.getBusOrBusbarSectionId())
            .connectionName(converterStationCreationInfos.getConnectionName())
            .connectionDirection(converterStationCreationInfos.getConnectionDirection())
            .connectionPosition(converterStationCreationInfos.getConnectionPosition())
            .terminalConnected(converterStationCreationInfos.isTerminalConnected()).build();
    }

    @Override
    public ReportNode createSubReportNode(ReportNode reportNode) {
        return reportNode.newReportNode()
                .withMessageTemplate("network.modification.lcc.creation")
                .withUntypedValue("lccId", getEquipmentId())
                .add();
    }

    @Override
    public Stream<ModificationTarget> getTargetsStream() {
        return Stream.of(super.getTargetsStream(), ModificationTarget.of(converterStation1), ModificationTarget.of(converterStation2))
            .flatMap(targets -> targets);
    }
}
