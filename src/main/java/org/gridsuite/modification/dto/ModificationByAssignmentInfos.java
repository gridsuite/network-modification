/**
 * Copyright (c) 2024, RTE (http://www.rte-france.com)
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
import lombok.ToString;
import lombok.experimental.SuperBuilder;
import org.gridsuite.modification.context.ModificationContext;
import org.gridsuite.modification.dto.byfilter.assignment.AssignmentInfos;
import org.gridsuite.modification.modifications.byfilter.ModificationByAssignment;
import org.gridsuite.modification.search.AttributeNames;
import org.gridsuite.modification.search.ModificationTarget;

import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.Stream;

/**
 * @author Thang PHAM <quyet-thang.pham at rte-france.com>
 */
@SuperBuilder
@NoArgsConstructor
@Getter
@Setter
@JsonTypeName("MODIFICATION_BY_ASSIGNMENT")
@ToString(callSuper = true)
@Schema(description = "Modification by assignment")
public class ModificationByAssignmentInfos extends ModificationInfos {
    @Schema(description = "Equipment type")
    private IdentifiableType equipmentType;

    @Schema(description = "list of modifications")
    private List<? extends AssignmentInfos<?>> assignmentInfosList;

    @Override
    public ModificationByAssignment toModification(ModificationContext context) {
        return ModificationByAssignment.builder()
                .equipmentType(getEquipmentType())
                .valueAssignments(getAssignmentInfosList().stream()
                        .map(formulaInfos -> formulaInfos.toData(context.filterLoader()))
                        .toList())
                .build();
    }

    @Override
    public ReportNode createSubReportNode(ReportNode reportNode) {
        return reportNode.newReportNode()
                .withMessageTemplate("network.modification.modificationByAssignment")
                .withUntypedValue("equipmentType", equipmentType.name()).add();
    }

    @Override
    public Stream<FilterInfos> getFiltersStream() {
        return Stream.ofNullable(assignmentInfosList)
                .flatMap(List::stream)
                .flatMap(assignmentInfos -> Stream.ofNullable(assignmentInfos.getFilters()).flatMap(List::stream));
    }

    @Override
    public Map<String, String> getMapMessageValues() {
        Map<String, String> mapMessageValues = new HashMap<>();
        mapMessageValues.put("equipmentType", getEquipmentType().name());
        return mapMessageValues;
    }

    @Override
    public Stream<ModificationTarget> getTargetsStream() {
        return Stream.ofNullable(assignmentInfosList)
            .flatMap(List::stream)
            .flatMap(assignmentInfos -> ModificationTarget.filters(assignmentInfos.getFilters(), equipmentType,
                AttributeNames.ofEditedField(equipmentType, assignmentInfos.getEditedField())));
    }
}
