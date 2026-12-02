/**
 * Copyright (c) 2025, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package org.gridsuite.modification.dto;

import com.fasterxml.jackson.annotation.JsonTypeName;
import com.powsybl.commons.report.ReportNode;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Getter;
import lombok.NoArgsConstructor;
import lombok.Setter;
import lombok.experimental.SuperBuilder;
import org.gridsuite.modification.modifications.AbstractModification;
import org.gridsuite.modification.modifications.EquipmentAttributeModification;
import org.gridsuite.modification.modifications.VoltageLevelTopologyModification;
import org.gridsuite.modification.search.ModificationTarget;

import java.util.List;
import java.util.stream.Stream;

/**
 * @author REHILI Ghazwa <ghazwarhili at gmail.com>
 */

@SuperBuilder
@NoArgsConstructor
@Getter
@Setter
@Schema(description = "Voltage level topology modification")
@JsonTypeName("VOLTAGE_LEVEL_TOPOLOGY_MODIFICATION")
public class VoltageLevelTopologyModificationInfos extends EquipmentModificationInfos {

    @Schema(description = "Switch attribute modification list")
    private List<EquipmentAttributeModificationInfos> equipmentAttributeModificationList;

    @Override
    public AbstractModification toModification() {
        return VoltageLevelTopologyModification.builder()
                .equipmentId(getEquipmentId())
                .properties(getProperties())
                .equipmentAttributeModificationList(getEquipmentAttributeModificationList().stream()
                    .map(EquipmentAttributeModificationInfos::toModification)
                    .map(m -> (EquipmentAttributeModification) m).toList())
                .build();
    }

    @Override
    public ReportNode createSubReportNode(ReportNode reportNode) {
        return reportNode.newReportNode()
                .withMessageTemplate("network.modification.VOLTAGE_LEVEL_TOPOLOGY_MODIFICATION")
                .withUntypedValue("voltageLevelId", getEquipmentId())
                .add();
    }

    @Override
    public Stream<ModificationTarget> getTargetsStream() {
        return Stream.concat(super.getTargetsStream(), ModificationTarget.of(equipmentAttributeModificationList));
    }
}
