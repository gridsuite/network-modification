/**
 * Copyright (c) 2025, RTE (http://www.rte-france.com)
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
import org.gridsuite.modification.modifications.AbstractModification;
import org.gridsuite.modification.modifications.CreateCouplingDevice;
import org.gridsuite.modification.search.ModificationTarget;

import java.util.HashMap;
import java.util.Map;
import java.util.stream.Stream;

/**
 * @author Etienne Lesot <etienne.lesot at rte-france.com>
 */
@SuperBuilder
@NoArgsConstructor
@Getter
@Setter
@ToString(callSuper = true)
@Schema(description = "Coupling device creation")
@JsonTypeName("CREATE_COUPLING_DEVICE")
public class CreateCouplingDeviceInfos extends ModificationInfos {

    @Schema(description = "VoltageLevelId")
    private String voltageLevelId;

    @Schema(description = "Coupling device information")
    private CouplingDeviceInfos couplingDeviceInfos;

    @Override
    public AbstractModification toModification() {
        return CreateCouplingDevice.builder()
                .voltageLevelId(getVoltageLevelId())
                .busbarSectionId1(getCouplingDeviceInfos().getBusbarSectionId1())
                .busbarSectionId2(getCouplingDeviceInfos().getBusbarSectionId2())
                .build();
    }

    @Override
    public ReportNode createSubReportNode(ReportNode reportNode) {
        return reportNode.newReportNode().withMessageTemplate("network.modification.createCouplingDevice")
            .withUntypedValue("voltageLevelId", getVoltageLevelId())
            .add();
    }

    @Override
    public Map<String, String> getMapMessageValues() {
        Map<String, String> mapMessageValues = new HashMap<>();
        mapMessageValues.put("voltageLevelId", getVoltageLevelId());
        return mapMessageValues;
    }

    @Override
    public Stream<ModificationTarget> getTargetsStream() {
        return ModificationTarget.equipments(IdentifiableType.VOLTAGE_LEVEL, voltageLevelId);
    }
}
