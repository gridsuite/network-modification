/**
 * Copyright (c) 2026, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.utils;

import com.powsybl.commons.report.ReportNode;
import com.powsybl.commons.report.TypedValue;
import com.powsybl.iidm.network.Network;
import com.powsybl.iidm.network.VoltageLevel;
import com.rte_france.powsybl.iidm.network.extensions.api.VoltageLevelInvalidity;
import com.rte_france.powsybl.iidm.network.extensions.api.VoltageLevelInvalidity.InvalidityType;
import com.rte_france.powsybl.iidm.network.extensions.api.VoltageLevelInvalidityAdder;
import org.gridsuite.modification.dto.AttributeModification;
import org.gridsuite.modification.error.NetworkModificationException;

import static org.gridsuite.modification.error.NetworkModificationExceptionType.MODIFY_VOLTAGE_LEVEL_ERROR;
import static org.gridsuite.modification.utils.ModificationUtils.insertReportNode;

/**
 * Helpers to add, update or remove the invalidity extension of a voltage level.
 * <ul>
 *     <li>invalidity on: the extension is added or updated with the invalidity type, which is required</li>
 *     <li>invalidity off: the extension is removed, the invalidity type is ignored (nothing is done but a warning if there is no extension)</li>
 *     <li>invalidity unchanged: only the invalidity type of an existing extension can be modified</li>
 * </ul>
 */
public final class VoltageLevelInvalidityUtils {

    private static final String INVALIDITY = "Voltage level invalidity";
    private static final String INVALIDITY_TYPE = "Voltage level invalidity type";

    private VoltageLevelInvalidityUtils() {
    }

    public static boolean isInvalidityModified(AttributeModification<Boolean> invalidityOn, AttributeModification<InvalidityType> invalidityType) {
        return isInvalidityOn(invalidityOn) || isInvalidityRemoved(invalidityOn) || isInvalidityTypeSet(invalidityType);
    }

    public static void checkInvalidity(Network network, String voltageLevelId, AttributeModification<Boolean> invalidityOn,
                                       AttributeModification<InvalidityType> invalidityType, String errorMessage) {
        if (isInvalidityOn(invalidityOn) && !isInvalidityTypeSet(invalidityType)) {
            throw new NetworkModificationException(MODIFY_VOLTAGE_LEVEL_ERROR, errorMessage + "Invalidity type is required when invalidity is on");
        }
        if (isOnlyInvalidityTypeModified(invalidityOn, invalidityType)
                && ModificationUtils.getInstance().getVoltageLevel(network, voltageLevelId).getExtension(VoltageLevelInvalidity.class) == null) {
            throw new NetworkModificationException(MODIFY_VOLTAGE_LEVEL_ERROR,
                    errorMessage + "Invalidity does not exist : it must be activated to modify its type");
        }
    }

    public static void applyInvalidity(VoltageLevel voltageLevel, AttributeModification<Boolean> invalidityOn,
                                       AttributeModification<InvalidityType> invalidityType, ReportNode reportNode) {
        VoltageLevelInvalidity invalidity = voltageLevel.getExtension(VoltageLevelInvalidity.class);
        if (isInvalidityRemoved(invalidityOn)) {
            removeInvalidity(voltageLevel, invalidity, reportNode);
        } else if (isInvalidityTypeSet(invalidityType) && (isInvalidityOn(invalidityOn) || invalidity != null)) {
            addOrUpdateInvalidity(voltageLevel, invalidity, isInvalidityOn(invalidityOn), invalidityType.getValue(), reportNode);
        }
    }

    private static void addOrUpdateInvalidity(VoltageLevel voltageLevel, VoltageLevelInvalidity invalidity, boolean invalidityOn,
                                              InvalidityType newInvalidityType, ReportNode reportNode) {
        InvalidityType oldInvalidityType = invalidity != null ? invalidity.getInvalidityType() : null;
        voltageLevel.newExtension(VoltageLevelInvalidityAdder.class)
                .withInvalidityType(newInvalidityType)
                .add();
        if (invalidityOn) {
            insertReportNode(reportNode, ModificationUtils.getInstance().buildModificationReport(invalidity != null, true, INVALIDITY));
        }
        insertReportNode(reportNode, ModificationUtils.getInstance().buildModificationReport(oldInvalidityType, newInvalidityType, INVALIDITY_TYPE));
    }

    private static void removeInvalidity(VoltageLevel voltageLevel, VoltageLevelInvalidity invalidity, ReportNode reportNode) {
        if (invalidity == null) {
            reportNode.newReportNode()
                    .withMessageTemplate("network.modification.voltageLevel.invalidityNotFound")
                    .withUntypedValue("id", voltageLevel.getId())
                    .withSeverity(TypedValue.WARN_SEVERITY)
                    .add();
            return;
        }
        voltageLevel.removeExtension(VoltageLevelInvalidity.class);
        insertReportNode(reportNode, ModificationUtils.getInstance().buildModificationReport(true, false, INVALIDITY));
    }

    private static boolean isInvalidityOn(AttributeModification<Boolean> invalidityOn) {
        return invalidityOn != null && Boolean.TRUE.equals(invalidityOn.getValue());
    }

    private static boolean isInvalidityRemoved(AttributeModification<Boolean> invalidityOn) {
        return invalidityOn != null && Boolean.FALSE.equals(invalidityOn.getValue());
    }

    private static boolean isInvalidityTypeSet(AttributeModification<InvalidityType> invalidityType) {
        return invalidityType != null && invalidityType.getValue() != null;
    }

    private static boolean isOnlyInvalidityTypeModified(AttributeModification<Boolean> invalidityOn, AttributeModification<InvalidityType> invalidityType) {
        return isInvalidityTypeSet(invalidityType) && !isInvalidityOn(invalidityOn) && !isInvalidityRemoved(invalidityOn);
    }
}
