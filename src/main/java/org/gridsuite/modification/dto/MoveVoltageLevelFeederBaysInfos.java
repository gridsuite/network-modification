/**
 * Copyright (c) 2025, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.dto;

import com.fasterxml.jackson.annotation.JsonTypeName;
import com.powsybl.commons.report.ReportNode;
import com.powsybl.iidm.network.IdentifiableType;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Getter;
import lombok.NoArgsConstructor;
import lombok.Setter;
import lombok.experimental.SuperBuilder;
import org.gridsuite.modification.modifications.AbstractModification;
import org.gridsuite.modification.modifications.MoveVoltageLevelFeederBays;
import org.gridsuite.modification.search.ModificationTarget;

import java.util.List;
import java.util.Map;
import java.util.stream.Stream;

/**
 * @author Etienne Lesot <etienne.lesot at rte-france.com>
 */
@SuperBuilder
@NoArgsConstructor
@Getter
@Setter
@Schema(description = "Move voltage level feeder bays")
@JsonTypeName("MOVE_VOLTAGE_LEVEL_FEEDER_BAYS")
public class MoveVoltageLevelFeederBaysInfos extends ModificationInfos {

    @Schema(description = "Voltage level id")
    private String voltageLevelId;

    @Schema(description = "Feeder bays list")
    private List<MoveFeederBayInfos> feederBays;

    @Override
    public AbstractModification toModification() {
        return MoveVoltageLevelFeederBays.builder()
                .voltageLevelId(getVoltageLevelId())
                .feederBays(getFeederBays())
                .build();
    }

    @Override
    public ReportNode createSubReportNode(ReportNode reportNode) {
        return reportNode.newReportNode()
            .withMessageTemplate("network.modification.MOVE_VOLTAGE_LEVEL_FEEDER_BAYS")
            .withUntypedValue("voltageLevelId", getVoltageLevelId())
            .add();
    }

    @Override
    public Map<String, String> getMapMessageValues() {
        return Map.of("voltageLevelId", getVoltageLevelId());
    }

    @Override
    public Stream<ModificationTarget> getTargetsStream() {
        return Stream.concat(ModificationTarget.equipments(IdentifiableType.VOLTAGE_LEVEL, voltageLevelId),
            Stream.ofNullable(feederBays)
                .flatMap(List::stream)
                .flatMap(feederBay -> ModificationTarget.equipments(null, feederBay.getEquipmentId())));
    }
}
