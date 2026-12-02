/*
  Copyright (c) 2021, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.dto;

import com.fasterxml.jackson.annotation.JsonInclude;
import com.fasterxml.jackson.annotation.JsonTypeName;
import com.powsybl.commons.report.ReportNode;
import com.powsybl.iidm.network.IdentifiableType;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Getter;
import lombok.NoArgsConstructor;
import lombok.Setter;
import lombok.ToString;
import lombok.experimental.SuperBuilder;
import org.gridsuite.modification.modifications.AbstractModification;
import org.gridsuite.modification.modifications.EquipmentDeletion;
import org.gridsuite.modification.search.ModificationTarget;

import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.stream.Stream;

/**
 * @author Franck Lecuyer <franck.lecuyer at rte-france.com>
 */
@SuperBuilder
@NoArgsConstructor
@Getter
@Setter
@ToString(callSuper = true)
@Schema(description = "Equipment deletion")
@JsonTypeName("EQUIPMENT_DELETION")
public class EquipmentDeletionInfos extends EquipmentModificationInfos {
    @Schema(description = "Equipment type")
    private IdentifiableType equipmentType;

    @Schema(description = "Equipment specific infos (optional)")
    @JsonInclude(JsonInclude.Include.NON_NULL)
    private AbstractEquipmentDeletionInfos equipmentInfos;

    @Override
    public AbstractModification toModification() {
        return EquipmentDeletion.builder()
                .equipmentId(getEquipmentId())
                .properties(getProperties())
                .equipmentType(getEquipmentType())
                .equipmentInfos(getEquipmentInfos())
                .build();
    }

    @Override
    public ReportNode createSubReportNode(ReportNode reportNode) {
        return reportNode.newReportNode()
                .withMessageTemplate("network.modification.equipmentDeletion")
                .withUntypedValue("equipmentId", this.getEquipmentId())
                .add();
    }

    @Override
    protected IdentifiableType getTargetedEquipmentType() {
        return equipmentType;
    }

    @Override
    public Stream<ModificationTarget> getTargetsStream() {
        // the shunt compensators of a LCC converter station selected to be deleted with it
        Stream<ModificationTarget> deletedShuntCompensators = equipmentInfos instanceof HvdcLccDeletionInfos hvdcLccDeletionInfos
            ? Stream.of(hvdcLccDeletionInfos.getMcsOnSide1(), hvdcLccDeletionInfos.getMcsOnSide2())
                .filter(Objects::nonNull)
                .flatMap(List::stream)
                .filter(HvdcLccDeletionInfos.ShuntCompensatorInfos::isConnectedToHvdc)
                .flatMap(shuntCompensator -> ModificationTarget.equipments(IdentifiableType.SHUNT_COMPENSATOR, shuntCompensator.getId()))
            : Stream.empty();
        return Stream.concat(super.getTargetsStream(), deletedShuntCompensators);
    }

    /**
     * @return none: the whole equipment is deleted
     */
    @Override
    protected Set<String> getModifiedAttributes() {
        return Set.of();
    }
}
