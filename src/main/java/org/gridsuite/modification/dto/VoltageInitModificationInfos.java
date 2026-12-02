/**
 * Copyright (c) 2023, RTE (http://www.rte-france.com)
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
import org.gridsuite.modification.modifications.VoltageInitModification;
import org.gridsuite.modification.search.ModificationTarget;
import org.gridsuite.modification.search.ModifiedAttributes;

import java.time.Instant;
import java.util.HashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.function.Function;
import java.util.stream.Collectors;
import java.util.stream.Stream;

/**
 * @author Franck Lecuyer <franck.lecuyer at rte-france.com>
 */
@SuperBuilder
@NoArgsConstructor
@Getter
@Setter
@Schema(description = "Voltage init modification infos")
@JsonTypeName("VOLTAGE_INIT_MODIFICATION")
public class VoltageInitModificationInfos extends ModificationInfos {
    @Schema(description = "generators modifications")
    private List<VoltageInitGeneratorModificationInfos> generators;

    @Schema(description = "batteries modifications")
    private List<VoltageInitBatteryModificationInfos> batteries;

    @Schema(description = "transformers modifications")
    private List<VoltageInitTransformerModificationInfos> transformers;

    @Schema(description = "static var compensator modifications")
    private List<VoltageInitStaticVarCompensatorModificationInfos> staticVarCompensators;

    @Schema(description = "vsc converter station modifications")
    private List<VoltageInitVscConverterStationModificationInfos> vscConverterStations;

    @Schema(description = "shunt compensator modifications")
    private List<VoltageInitShuntCompensatorModificationInfos> shuntCompensators;

    @Schema(description = "buses modifications")
    private List<VoltageInitBusModificationInfos> buses;

    @Schema(description = "root network name")
    private String rootNetworkName;

    @Schema(description = "node name")
    private String nodeName;

    @Schema(description = "computation date")
    private Instant computationDate;

    @Override
    public AbstractModification toModification() {
        return VoltageInitModification.builder()
                .generators(getGenerators())
                .batteries(getBatteries())
                .transformers(getTransformers())
                .staticVarCompensators(getStaticVarCompensators())
                .vscConverterStations(getVscConverterStations())
                .shuntCompensators(getShuntCompensators())
                .buses(getBuses())
                .build();
    }

    @Override
    public ReportNode createSubReportNode(ReportNode reportNode) {
        return reportNode.newReportNode().withMessageTemplate("network.modification.voltageInitModification").add();
    }

    @Override
    public Map<String, String> getMapMessageValues() {
        Map<String, String> mapMessageValues = new HashMap<>();
        mapMessageValues.put("rootNetworkName", getRootNetworkName());
        mapMessageValues.put("nodeName", getNodeName());
        mapMessageValues.put("computationDate", getComputationDate() != null ? getComputationDate().toString() : null);
        return mapMessageValues;
    }

    @Override
    public Stream<ModificationTarget> getTargetsStream() {
        return Stream.of(
                targets(generators, IdentifiableType.GENERATOR, VoltageInitGeneratorModificationInfos::getGeneratorId, "generatorId"),
                targets(batteries, IdentifiableType.BATTERY, VoltageInitBatteryModificationInfos::getBatteryId, "batteryId"),
                // two or three windings
                targets(transformers, null, VoltageInitTransformerModificationInfos::getTransformerId, "transformerId", "legSide"),
                targets(staticVarCompensators, IdentifiableType.STATIC_VAR_COMPENSATOR, VoltageInitStaticVarCompensatorModificationInfos::getStaticVarCompensatorId, "staticVarCompensatorId"),
                targets(vscConverterStations, IdentifiableType.HVDC_CONVERTER_STATION, VoltageInitVscConverterStationModificationInfos::getVscConverterStationId, "vscConverterStationId"),
                targets(shuntCompensators, IdentifiableType.SHUNT_COMPENSATOR, VoltageInitShuntCompensatorModificationInfos::getShuntCompensatorId, "shuntCompensatorId"))
            .flatMap(targets -> targets);
    }

    /**
     * The voltage init fields named after the attributes of the equipment modifications they stand for
     */
    private static final Map<String, String> ATTRIBUTE_NAMES = Map.of(
        "ratioTapChangerPosition", "ratioTapChanger.tapPosition",
        "ratioTapChangerTargetV", "ratioTapChanger.targetV",
        "connect", "terminalConnected");

    /**
     * @return the equipments with the attributes set on each, named as the ones of the equipment modifications
     */
    private static <T> Stream<ModificationTarget> targets(List<T> modifications, IdentifiableType type, Function<T, String> idGetter, String... notAttributes) {
        Set<String> excludedFields = Set.of(notAttributes);
        return Stream.ofNullable(modifications)
            .flatMap(List::stream)
            .filter(modification -> idGetter.apply(modification) != null)
            .map(modification -> ModificationTarget.equipment(idGetter.apply(modification), type,
                ModifiedAttributes.ofNonNullFields(modification, excludedFields).stream()
                    .map(field -> ATTRIBUTE_NAMES.getOrDefault(field, field))
                    .collect(Collectors.toCollection(LinkedHashSet::new))));
    }
}
