/*
  Copyright (c) 2021, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.dto;

import com.fasterxml.jackson.annotation.JsonTypeName;
import com.powsybl.commons.report.ReportNode;
import com.powsybl.iidm.network.IdentifiableType;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.*;
import lombok.experimental.SuperBuilder;
import org.gridsuite.modification.error.NetworkModificationException;
import org.gridsuite.modification.modifications.AbstractModification;
import org.gridsuite.modification.modifications.EquipmentAttributeModification;

import java.util.HashMap;
import java.util.Map;
import java.util.Set;

import static org.gridsuite.modification.error.NetworkModificationExceptionType.EQUIPMENT_ATTRIBUTE_NAME_ERROR;
import static org.gridsuite.modification.error.NetworkModificationExceptionType.EQUIPMENT_ATTRIBUTE_VALUE_ERROR;

/**
 * @author Franck Lecuyer <franck.lecuyer at rte-france.com>
 */
@SuperBuilder
@NoArgsConstructor
@Getter
@Setter
@ToString(callSuper = true)
@Schema(description = "Equipment attribute modification")
@JsonTypeName("EQUIPMENT_ATTRIBUTE_MODIFICATION")
public class EquipmentAttributeModificationInfos extends EquipmentModificationInfos {
    @Schema(description = "Equipment attribute name")
    private String equipmentAttributeName;

    @Schema(description = "Equipment attribute value")
    private Object equipmentAttributeValue;

    @Schema(description = "Equipment type")
    @NonNull
    private IdentifiableType equipmentType;

    @Override
    public AbstractModification toModification() {
        return EquipmentAttributeModification.builder()
                .equipmentId(getEquipmentId())
                .properties(getProperties())
                .equipmentAttributeName(getEquipmentAttributeName())
                .equipmentAttributeValue(getEquipmentAttributeValue())
                .equipmentType(getEquipmentType())
                .build();
    }

    @Override
    public ReportNode createSubReportNode(ReportNode reportNode) {
        return reportNode.newReportNode()
                .withMessageTemplate("network.modification.equipmentAttributeModification")
                .withUntypedValue("EquipmentType", equipmentType.name())
                .withUntypedValue("EquipmentId", getEquipmentId())
                .add();
    }

    @Override
    public void check() {
        super.check();
        if (equipmentType == IdentifiableType.SWITCH) {
            checkSwitchStatusModificationInfos();
        }
    }

    @Override
    public Map<String, String> getMapMessageValues() {
        Map<String, String> mapMessageValues = new HashMap<>();
        mapMessageValues.put("equipmentAttributeName", getEquipmentAttributeName());
        mapMessageValues.put("equipmentId", getEquipmentId());
        mapMessageValues.put("equipmentAttributeValue", getEquipmentAttributeValue() != null
                    ? getEquipmentAttributeValue().toString()
                    : null);
        return mapMessageValues;
    }

    private void checkSwitchStatusModificationInfos() {
        if (!"open".equals(equipmentAttributeName)) {
            throw new NetworkModificationException(EQUIPMENT_ATTRIBUTE_NAME_ERROR,
                String.format("Incorrect value '%s' : for switch status, the attribute name is only 'open'", equipmentAttributeName));
        }
        Set<Boolean> possibleValues = Set.of(true, false);
        if (!possibleValues.contains(equipmentAttributeValue)) {
            throw new NetworkModificationException(EQUIPMENT_ATTRIBUTE_VALUE_ERROR,
                String.format("Incorrect value '%s' : for switch status, the attribute values are only 'true or false'", equipmentAttributeValue));
        }
    }

    @Override
    protected IdentifiableType getTargetedEquipmentType() {
        return equipmentType;
    }

    @Override
    protected Set<String> getModifiedAttributes() {
        return equipmentAttributeName == null ? Set.of() : Set.of(equipmentAttributeName);
    }
}
