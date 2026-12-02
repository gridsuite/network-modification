/*
  Copyright (c) 2021, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.dto;

import com.fasterxml.jackson.annotation.*;
import com.powsybl.commons.report.ReportNode;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.*;
import lombok.experimental.SuperBuilder;
import org.gridsuite.modification.ModificationType;
import org.gridsuite.modification.context.ModificationContext;
import org.gridsuite.modification.dto.tabular.LimitSetsTabularModificationInfos;
import org.gridsuite.modification.dto.tabular.TabularCreationInfos;
import org.gridsuite.modification.dto.tabular.TabularModificationInfos;
import org.gridsuite.modification.error.NetworkModificationException;
import org.gridsuite.modification.modifications.AbstractModification;
import org.gridsuite.modification.search.ModificationTarget;

import java.time.Instant;
import java.util.Map;
import java.util.UUID;
import java.util.concurrent.atomic.AtomicReference;
import java.util.stream.Stream;

import static org.gridsuite.modification.error.NetworkModificationExceptionType.MISSING_ROOT_NETWORK_APPLICABILITY;

/**
 * @author Slimane Amar <slimane.amar at rte-france.com>
 */
@JsonTypeInfo(
    use = JsonTypeInfo.Id.NAME,
    property = "type",
    include = JsonTypeInfo.As.EXISTING_PROPERTY
)
@JsonSubTypes({
    @JsonSubTypes.Type(value = GroovyScriptInfos.class),
    @JsonSubTypes.Type(value = BatteryCreationInfos.class),
    @JsonSubTypes.Type(value = BatteryModificationInfos.class),
    @JsonSubTypes.Type(value = LoadCreationInfos.class),
    @JsonSubTypes.Type(value = LoadModificationInfos.class),
    @JsonSubTypes.Type(value = GeneratorCreationInfos.class),
    @JsonSubTypes.Type(value = GeneratorModificationInfos.class),
    @JsonSubTypes.Type(value = LineCreationInfos.class),
    @JsonSubTypes.Type(value = LineModificationInfos.class),
    @JsonSubTypes.Type(value = SubstationCreationInfos.class),
    @JsonSubTypes.Type(value = SubstationModificationInfos.class),
    @JsonSubTypes.Type(value = VoltageLevelCreationInfos.class),
    @JsonSubTypes.Type(value = VoltageLevelModificationInfos.class),
    @JsonSubTypes.Type(value = ShuntCompensatorCreationInfos.class),
    @JsonSubTypes.Type(value = ShuntCompensatorModificationInfos.class),
    @JsonSubTypes.Type(value = StaticVarCompensatorCreationInfos.class),
    @JsonSubTypes.Type(value = StaticVarCompensatorModificationInfos.class),
    @JsonSubTypes.Type(value = TwoWindingsTransformerCreationInfos.class),
    @JsonSubTypes.Type(value = TwoWindingsTransformerModificationInfos.class),
    @JsonSubTypes.Type(value = EquipmentDeletionInfos.class),
    @JsonSubTypes.Type(value = ByFilterDeletionInfos.class),
    @JsonSubTypes.Type(value = NetworkReductionInfos.class),
    @JsonSubTypes.Type(value = LineSplitWithVoltageLevelInfos.class),
    @JsonSubTypes.Type(value = LineAttachToVoltageLevelInfos.class),
    @JsonSubTypes.Type(value = LinesAttachToSplitLinesInfos.class),
    @JsonSubTypes.Type(value = OperatingStatusModificationInfos.class),
    @JsonSubTypes.Type(value = EquipmentAttributeModificationInfos.class),
    @JsonSubTypes.Type(value = GeneratorScalingInfos.class),
    @JsonSubTypes.Type(value = LoadScalingInfos.class),
    @JsonSubTypes.Type(value = DeleteVoltageLevelOnLineInfos.class),
    @JsonSubTypes.Type(value = DeleteAttachingLineInfos.class),
    @JsonSubTypes.Type(value = GenerationDispatchInfos.class),
    @JsonSubTypes.Type(value = VoltageInitModificationInfos.class),
    @JsonSubTypes.Type(value = VscCreationInfos.class),
    @JsonSubTypes.Type(value = LccCreationInfos.class),
    @JsonSubTypes.Type(value = LccConverterStationCreationInfos.class),
    @JsonSubTypes.Type(value = ConverterStationCreationInfos.class),
    @JsonSubTypes.Type(value = TabularModificationInfos.class),
    @JsonSubTypes.Type(value = ByFormulaModificationInfos.class),
    @JsonSubTypes.Type(value = ModificationByAssignmentInfos.class),
    @JsonSubTypes.Type(value = VscModificationInfos.class),
    @JsonSubTypes.Type(value = ConverterStationModificationInfos.class),
    @JsonSubTypes.Type(value = TabularCreationInfos.class),
    @JsonSubTypes.Type(value = CompositeModificationInfos.class),
    @JsonSubTypes.Type(value = LccModificationInfos.class),
    @JsonSubTypes.Type(value = LccConverterStationModificationInfos.class),
    @JsonSubTypes.Type(value = VoltageLevelTopologyModificationInfos.class),
    @JsonSubTypes.Type(value = CreateCouplingDeviceInfos.class),
    @JsonSubTypes.Type(value = BalancesAdjustmentModificationInfos.class),
    @JsonSubTypes.Type(value = CreateVoltageLevelTopologyInfos.class),
    @JsonSubTypes.Type(value = LimitSetsTabularModificationInfos.class),
    @JsonSubTypes.Type(value = CreateVoltageLevelSectionInfos.class),
    @JsonSubTypes.Type(value = MoveVoltageLevelFeederBaysInfos.class),
    @JsonSubTypes.Type(value = ModificationReferenceInfos.class),
})
@Getter
@Setter
@ToString
@SuperBuilder
@EqualsAndHashCode
@NoArgsConstructor
@Schema(description = "Modification attributes")
public class ModificationInfos {
    @Schema(description = "Modification id")
    private UUID uuid;

    @Schema(description = "Modification name")
    @JsonInclude(JsonInclude.Include.NON_NULL)
    private String name;

    @Schema(description = "Modification type")
    @Setter(AccessLevel.NONE)
    private final AtomicReference<ModificationType> type = new AtomicReference<>(null); // Only accessor (automatically initialized)

    @Schema(description = "Modification date")
    private Instant date;

    @Schema(description = "Modification flag")
    @Builder.Default
    private Boolean stashed = false;

    @Schema(description = "Message type")
    private String messageType;

    @Schema(description = "Message values")
    private String messageValues;

    @Schema(description = "Modification activated (defaults to true at creation when not provided)")
    private Boolean activated;

    @Schema(description = "Modification applicability per root network tag (a tag without an entry is applicable)")
    private Map<String, Boolean> applicabilityByRootNetworkTag;

    @Schema(description = "User description")
    private String description;

    @JsonIgnore
    public ReportNode createSubReportNode(ReportNode reportNode) {
        throw new UnsupportedOperationException("Method createSubReportNode must be implemented in subclass " + this.getClass().getSimpleName());
    }

    @JsonIgnore
    public AbstractModification toModification() {
        throw new UnsupportedOperationException("Method toModification must be implemented in subclass " + this.getClass().getSimpleName());
    }

    /**
     * Builds the executable modification, resolving beforehand the dependencies it references.
     *
     * <p>Only modifications that actually have dependencies need to override this method; the others keep
     * overriding {@link #toModification()}, to which this method delegates by default.
     */
    @JsonIgnore
    public AbstractModification toModification(ModificationContext context) {
        return toModification();
    }

    @JsonIgnore
    public Stream<FilterInfos> getFiltersStream() {
        return Stream.empty();
    }

    /**
     * What the modification acts on, read from its content only: no network is involved. A modification type
     * declares its targets by overriding this method, the other ones cannot be evaluated.
     *
     * @return the equipments the modification names, the filters it selects equipments with, the equipment types it
     * acts on as a whole, or {@link ModificationTarget#NOT_EVALUABLE} when its content cannot tell
     */
    @JsonIgnore
    public Stream<ModificationTarget> getTargetsStream() {
        return Stream.of(ModificationTarget.NOT_EVALUABLE);
    }

    public final ModificationType getType() {
        return type.get() != null ? type.get() : ModificationType.valueOf(this.getClass().getAnnotation(JsonTypeName.class).value());
    }

    public void setType(ModificationType type) {
        this.type.set(type);
    }

    @JsonIgnore
    public Map<String, String> getMapMessageValues() {
        return Map.of();
    }

    /**
     * A modification is activated on a root network when it is not stashed, when it is globally activated and when
     * its applicability for that root network tag is true. A null tag matches any root network.
     *
     * @throws NetworkModificationException when the modification holds no applicability for that tag
     */
    public boolean isActivatedOn(String rootNetworkTag) {
        if (Boolean.TRUE.equals(stashed) || !Boolean.TRUE.equals(activated)) {
            return false;
        }
        if (rootNetworkTag == null) {
            return true;
        }
        Boolean applicable = applicabilityByRootNetworkTag == null ? null : applicabilityByRootNetworkTag.get(rootNetworkTag);
        if (applicable == null) {
            throw new NetworkModificationException(MISSING_ROOT_NETWORK_APPLICABILITY,
                String.format("modification %s, root network tag %s", uuid, rootNetworkTag));
        }
        return applicable;
    }

    @JsonIgnore
    public void check() {
        // To check input DTO before hypothesis creation. Nothing to check here
    }
}
