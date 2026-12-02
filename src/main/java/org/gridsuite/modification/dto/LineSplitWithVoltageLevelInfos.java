/*
  Copyright (c) 2022, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.dto;

import com.fasterxml.jackson.annotation.JsonTypeName;
import com.powsybl.commons.report.ReportNode;
import com.powsybl.iidm.network.IdentifiableType;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.*;
import lombok.experimental.SuperBuilder;
import org.gridsuite.modification.modifications.AbstractModification;
import org.gridsuite.modification.modifications.LineSplitWithVoltageLevel;
import org.gridsuite.modification.modifications.VoltageLevelCreation;
import org.gridsuite.modification.search.ModificationTarget;

import java.util.Map;
import java.util.Optional;
import java.util.stream.Stream;

/**
 * @author Laurent GARNIER <laurent.garnier at rte-france.com>
 */
@SuperBuilder
@NoArgsConstructor
@AllArgsConstructor
@Getter
@Setter
@ToString(callSuper = true)
@Schema(description = "Line split with voltage level")
@JsonTypeName("LINE_SPLIT_WITH_VOLTAGE_LEVEL")
public class LineSplitWithVoltageLevelInfos extends ModificationInfos {

    @Schema(description = "line to split ID")
    private String lineToSplitId;

    @Schema(description = "percentage of line length from side 1")
    private double percent;

    @Schema(description = "possible new voltage level to create before inserting it, may be null")
    private VoltageLevelCreationInfos mayNewVoltageLevelInfos;

    @Schema(description = "if no new voltage level, ID for the existing voltage level")
    private String existingVoltageLevelId;

    @Schema(description = "bus bar section or bus id")
    private String bbsOrBusId;

    @Schema(description = "new line 1 ID")
    private String newLine1Id;

    @Schema(description = "new line 1 name")
    private String newLine1Name;

    @Schema(description = "new line 1 ID")
    private String newLine2Id;

    @Schema(description = "new line 2 name")
    private String newLine2Name;

    @Override
    public AbstractModification toModification() {
        return LineSplitWithVoltageLevel.builder()
                .lineToSplitId(getLineToSplitId())
                .percent(getPercent())
                .mayNewVoltageLevel((VoltageLevelCreation) Optional.ofNullable(getMayNewVoltageLevelInfos()).map(VoltageLevelCreationInfos::toModification).orElse(null))
                .existingVoltageLevelId(getExistingVoltageLevelId())
                .bbsOrBusId(getBbsOrBusId())
                .newLine1Id(getNewLine1Id())
                .newLine1Name(getNewLine1Name())
                .newLine2Id(getNewLine2Id())
                .newLine2Name(getNewLine2Name())
                .build();
    }

    @Override
    public ReportNode createSubReportNode(ReportNode reportNode) {
        return reportNode.newReportNode()
                .withMessageTemplate("network.modification.lineSplitWithVoltageLevel")
                .add();
    }

    @Override
    public Map<String, String> getMapMessageValues() {
        return Map.of("lineToSplitId", getLineToSplitId());
    }

    @Override
    public Stream<ModificationTarget> getTargetsStream() {
        return Stream.concat(ModificationTarget.equipments(IdentifiableType.LINE, lineToSplitId, newLine1Id, newLine2Id),
            ModificationTarget.of(mayNewVoltageLevelInfos));
    }
}
