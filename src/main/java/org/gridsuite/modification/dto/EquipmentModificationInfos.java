/*
  Copyright (c) 2021, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.dto;

import com.fasterxml.jackson.annotation.JsonIgnore;
import com.fasterxml.jackson.annotation.JsonInclude;
import com.powsybl.iidm.network.IdentifiableType;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.*;
import lombok.experimental.SuperBuilder;
import org.gridsuite.modification.search.ModificationTarget;
import org.gridsuite.modification.search.ModifiedAttributes;

import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.stream.Stream;

/**
 * @author Slimane Amar <slimane.amar at rte-france.com>
 * @author Franck Lecuyer <franck.lecuyer at rte-france.com>
 */
@SuperBuilder
@NoArgsConstructor
@Getter
@Setter
@ToString(callSuper = true)
@Schema(description = "Equipment modification")
public class EquipmentModificationInfos extends ModificationInfos {
    @Schema(description = "Equipment ID")
    @NonNull
    private String equipmentId;

    @Schema(description = "free properties")
    @JsonInclude(JsonInclude.Include.NON_NULL)
    private List<FreePropertyInfos> properties;

    @Override
    public Map<String, String> getMapMessageValues() {
        return Map.of("equipmentId", getEquipmentId());
    }

    @Override
    public Stream<ModificationTarget> getTargetsStream() {
        return Stream.of(ModificationTarget.equipment(getEquipmentId(), getTargetedEquipmentType(), getModifiedAttributes()));
    }

    /**
     * @return the type of the equipment the modification names, null when the modification type does not tell it
     */
    @JsonIgnore
    protected IdentifiableType getTargetedEquipmentType() {
        return switch (getType()) {
            case LOAD_CREATION, LOAD_MODIFICATION -> IdentifiableType.LOAD;
            case BATTERY_CREATION, BATTERY_MODIFICATION -> IdentifiableType.BATTERY;
            case GENERATOR_CREATION, GENERATOR_MODIFICATION -> IdentifiableType.GENERATOR;
            case LINE_CREATION, LINE_MODIFICATION -> IdentifiableType.LINE;
            case TWO_WINDINGS_TRANSFORMER_CREATION, TWO_WINDINGS_TRANSFORMER_MODIFICATION -> IdentifiableType.TWO_WINDINGS_TRANSFORMER;
            case SUBSTATION_CREATION, SUBSTATION_MODIFICATION -> IdentifiableType.SUBSTATION;
            case SHUNT_COMPENSATOR_CREATION, SHUNT_COMPENSATOR_MODIFICATION -> IdentifiableType.SHUNT_COMPENSATOR;
            case STATIC_VAR_COMPENSATOR_CREATION, STATIC_VAR_COMPENSATOR_MODIFICATION -> IdentifiableType.STATIC_VAR_COMPENSATOR;
            case VOLTAGE_LEVEL_CREATION, VOLTAGE_LEVEL_MODIFICATION, VOLTAGE_LEVEL_TOPOLOGY_MODIFICATION -> IdentifiableType.VOLTAGE_LEVEL;
            case VSC_CREATION, VSC_MODIFICATION, LCC_CREATION, LCC_MODIFICATION -> IdentifiableType.HVDC_LINE;
            case CONVERTER_STATION_CREATION, CONVERTER_STATION_MODIFICATION,
                 LCC_CONVERTER_STATION_CREATION, LCC_CONVERTER_STATION_MODIFICATION -> IdentifiableType.HVDC_CONVERTER_STATION;
            default -> null;
        };
    }

    /**
     * @return the attributes the modification changes on its equipment, none for the whole equipment, see {@link ModifiedAttributes}
     */
    @JsonIgnore
    protected Set<String> getModifiedAttributes() {
        return ModifiedAttributes.of(this);
    }
}
