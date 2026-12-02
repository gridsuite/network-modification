/*
  Copyright (c) 2026, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.dto;

import com.fasterxml.jackson.annotation.JsonInclude;
import com.fasterxml.jackson.annotation.JsonTypeName;
import com.powsybl.commons.report.ReportNode;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Getter;
import lombok.NoArgsConstructor;
import lombok.Setter;
import lombok.ToString;
import lombok.experimental.SuperBuilder;
import org.gridsuite.modification.context.ModificationContext;
import org.gridsuite.modification.modifications.AbstractModification;
import org.gridsuite.modification.modifications.ModificationReference;
import org.gridsuite.modification.search.ModificationTarget;

import java.util.HashMap;
import java.util.Map;
import java.util.Objects;
import java.util.UUID;
import java.util.stream.Stream;

/**
 * @author Slimane Amar <slimane.amar at rte-france.com>
 */
@SuperBuilder
@NoArgsConstructor
@Getter
@Setter
@ToString(callSuper = true)
@Schema(description = "Modification reference")
@JsonTypeName("MODIFICATION_REFERENCE")
public class ModificationReferenceInfos extends ModificationInfos implements SublevelCountHolderInfos {
    public enum Type {
        ELEMENTARY,
        DIRECTORY,
        COMPOSITE
    }

    @Schema(description = "modification reference id")
    @JsonInclude(JsonInclude.Include.NON_NULL)
    private UUID referencedId;

    @Schema(description = "modification reference type")
    @JsonInclude(JsonInclude.Include.NON_NULL)
    private Type referenceType;

    @Schema(description = "modification reference info")
    @JsonInclude(JsonInclude.Include.NON_NULL)
    private ModificationInfos referencedInfos;

    @Schema(description = "sublevel count of the referenced composite")
    @JsonInclude(JsonInclude.Include.NON_NULL)
    private Integer sublevelCount;

    @Schema(description = "true when the user may write into the referenced modification")
    @JsonInclude(JsonInclude.Include.NON_NULL)
    private Boolean editable;

    @Override
    public AbstractModification toModification(ModificationContext context) {
        return ModificationReference.builder()
                .referencedId(getReferencedId())
                .referenceType(getReferenceType())
                .referencedInfos(getReferencedInfos())
                .modificationContext(context)
                .build();
    }

    @Override
    public ReportNode createSubReportNode(ReportNode reportNode) {
        String messageKey = switch (referenceType) {
            case ELEMENTARY -> "network.modification.elementary.reference.apply";
            case DIRECTORY -> "network.modification.directory.reference.apply";
            case COMPOSITE -> "network.modification.composite.reference.apply";
        };
        return reportNode.newReportNode().withMessageTemplate(messageKey).add();
    }

    @Override
    public Map<String, String> getMapMessageValues() {
        return new HashMap<>();
    }

    @Override
    public void check() {
        super.check();
        Objects.requireNonNull(referencedId, "referencedId is required");
        Objects.requireNonNull(referenceType, "referenceType is required");
        Objects.requireNonNull(referencedInfos, "referencedInfos is required");
    }

    @Override
    public Stream<ModificationTarget> getTargetsStream() {
        // without its content, what the referenced modification acts on cannot be told
        return referencedInfos == null ? Stream.of(ModificationTarget.NOT_EVALUABLE) : referencedInfos.getTargetsStream();
    }
}
