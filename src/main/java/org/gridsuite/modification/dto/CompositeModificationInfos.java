/*
  Copyright (c) 2024, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.dto;

import com.fasterxml.jackson.annotation.JsonInclude;
import com.fasterxml.jackson.annotation.JsonTypeName;
import com.powsybl.commons.report.ReportNode;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.*;
import lombok.experimental.SuperBuilder;
import org.gridsuite.modification.context.ModificationContext;
import org.gridsuite.modification.modifications.AbstractModification;
import org.gridsuite.modification.modifications.CompositeModification;
import org.gridsuite.modification.search.ModificationTarget;

import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.Stream;

/**
 * @author Ghazwa Rehili <ghazwa.rehili at rte-france.com>
 */
@SuperBuilder
@NoArgsConstructor
@Getter
@Setter
@ToString(callSuper = true)
@EqualsAndHashCode(callSuper = true)
@Schema(description = "Composite modification")
@JsonTypeName("COMPOSITE_MODIFICATION")
public class CompositeModificationInfos extends ModificationInfos implements SublevelCountHolderInfos {

    @Schema(description = "composite modification list")
    @JsonInclude(JsonInclude.Include.NON_NULL)
    private List<ModificationInfos> modificationsInfos;

    // While composite submodifications are lazy loaded we need an indicator to know if we allow depth sensitive operation
    // added only to the DTO so it can be computed while retrieving composite metadata at runtime
    @Schema(description = "composite modification sublevel count")
    @JsonInclude(JsonInclude.Include.NON_NULL)
    private Integer sublevelCount;

    @Override
    public AbstractModification toModification(ModificationContext context) {
        return new CompositeModification(this, context);
    }

    @Override
    public ReportNode createSubReportNode(ReportNode reportNode) {
        return reportNode.newReportNode()
                .withMessageTemplate("network.modification.composite.apply")
                .withUntypedValue("modificationName", getName())
                .add();
    }

    @Override
    public Map<String, String> getMapMessageValues() {
        Map<String, String> mapMessageValues = new HashMap<>();
        mapMessageValues.put("name", getName());
        return mapMessageValues;
    }

    @Override
    public Stream<ModificationTarget> getTargetsStream() {
        // a stashed modification is out of the composite content
        return Stream.ofNullable(modificationsInfos)
            .flatMap(List::stream)
            .filter(modification -> !Boolean.TRUE.equals(modification.getStashed()))
            .flatMap(ModificationInfos::getTargetsStream);
    }
}
