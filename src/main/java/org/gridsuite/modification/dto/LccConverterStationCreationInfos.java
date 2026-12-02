/**
 * Copyright (c) 2024, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package org.gridsuite.modification.dto;

import com.fasterxml.jackson.annotation.JsonInclude;
import com.fasterxml.jackson.annotation.JsonTypeName;
import com.powsybl.iidm.network.IdentifiableType;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.*;
import lombok.experimental.SuperBuilder;
import org.gridsuite.modification.search.ModificationTarget;

import java.util.List;
import java.util.stream.Stream;

/**
 * @author Ghazwa Rehili <ghazwa.rehili at rte-france.com>
 */

@SuperBuilder
@NoArgsConstructor
@Getter
@Setter
@ToString(callSuper = true)
@Schema(description = "Lcc converter station creation")
@JsonTypeName("LCC_CONVERTER_STATION_CREATION")
public class LccConverterStationCreationInfos extends InjectionCreationInfos {
    @Schema(description = "Loss Factor")
    private Float lossFactor;

    @Schema(description = "Power Factor")
    private Float powerFactor;

    @Schema(description = "LCC HVDC Converter Station Shunt Compensator")
    @JsonInclude(JsonInclude.Include.NON_NULL)
    private List<LccShuntCompensatorInfos> shuntCompensatorsOnSide;

    @Override
    public Stream<ModificationTarget> getTargetsStream() {
        return Stream.concat(super.getTargetsStream(), Stream.ofNullable(shuntCompensatorsOnSide)
            .flatMap(List::stream)
            .flatMap(shuntCompensator -> ModificationTarget.equipments(IdentifiableType.SHUNT_COMPENSATOR, shuntCompensator.getId())));
    }
}
