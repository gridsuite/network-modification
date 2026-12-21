/*
  Copyright (c) 2026, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.search;

import com.powsybl.iidm.network.IdentifiableType;

import java.util.*;

/**
 * Names of the attributes a modification changes: the names of the modification DTO fields.
 *
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
public final class AttributeNames {

    private static final Map<String, String> PROPERTY_ALIASES = Map.of(
        "FREE_PROPERTIES", "properties",
        "OPERATIONAL_LIMITS_GROUP_1_WITH_PROPERTIES", "selectedOperationalLimitsGroupId1",
        "OPERATIONAL_LIMITS_GROUP_2_WITH_PROPERTIES", "selectedOperationalLimitsGroupId2");

    private static final Map<IdentifiableType, Map<String, String>> ALIASES = new EnumMap<>(IdentifiableType.class);

    static {
        ALIASES.put(IdentifiableType.GENERATOR, Map.ofEntries(
            Map.entry("VOLTAGE_REGULATOR_ON", "voltageRegulationOn"),
            Map.entry("MINIMUM_ACTIVE_POWER", "minP"),
            Map.entry("MAXIMUM_ACTIVE_POWER", "maxP"),
            Map.entry("RATED_NOMINAL_POWER", "ratedS"),
            Map.entry("ACTIVE_POWER_SET_POINT", "targetP"),
            Map.entry("REACTIVE_POWER_SET_POINT", "targetQ"),
            Map.entry("VOLTAGE_SET_POINT", "targetV"),
            Map.entry("PLANNED_ACTIVE_POWER_SET_POINT", "plannedActivePowerSetPoint"),
            Map.entry("MARGINAL_COST", "marginalCost"),
            Map.entry("PLANNED_OUTAGE_RATE", "plannedOutageRate"),
            Map.entry("FORCED_OUTAGE_RATE", "forcedOutageRate"),
            Map.entry("DROOP", "droop"),
            Map.entry("TRANSIENT_REACTANCE", "directTransX"),
            Map.entry("STEP_UP_TRANSFORMER_REACTANCE", "stepUpTransformerX"),
            Map.entry("Q_PERCENT", "qPercent")));
        ALIASES.put(IdentifiableType.BATTERY, Map.of(
            "VOLTAGE_REGULATOR_ON", "voltageRegulationOn",
            "MINIMUM_ACTIVE_POWER", "minP",
            "MAXIMUM_ACTIVE_POWER", "maxP",
            "ACTIVE_POWER_SET_POINT", "targetP",
            "REACTIVE_POWER_SET_POINT", "targetQ",
            "VOLTAGE_SET_POINT", "targetV",
            "DROOP", "droop",
            "TRANSIENT_REACTANCE", "directTransX",
            "STEP_UP_TRANSFORMER_REACTANCE", "stepUpTransformerX"));
        ALIASES.put(IdentifiableType.LOAD, Map.of(
            "LOAD_TYPE", "loadType",
            "ACTIVE_POWER_SET_POINT", "p0",
            "REACTIVE_POWER_SET_POINT", "q0"));
        ALIASES.put(IdentifiableType.LINE, Map.of(
            "R", "r", "X", "x", "G1", "g1", "G2", "g2", "B1", "b1", "B2", "b2",
            "SELECTED_OPERATIONAL_LIMITS_GROUP_ID1", "selectedOperationalLimitsGroupId1",
            "SELECTED_OPERATIONAL_LIMITS_GROUP_ID2", "selectedOperationalLimitsGroupId2"));
        ALIASES.put(IdentifiableType.TWO_WINDINGS_TRANSFORMER, Map.ofEntries(
            Map.entry("R", "r"), Map.entry("X", "x"), Map.entry("G", "g"), Map.entry("B", "b"),
            Map.entry("RATED_U1", "ratedU1"), Map.entry("RATED_U2", "ratedU2"), Map.entry("RATED_S", "ratedS"),
            Map.entry("TARGET_V", "ratioTapChanger.targetV"),
            Map.entry("RATIO_LOW_TAP_POSITION", "ratioTapChanger.lowTapPosition"),
            Map.entry("RATIO_HIGH_TAP_POSITION", "ratioTapChanger.steps"),
            Map.entry("RATIO_TAP_POSITION", "ratioTapChanger.tapPosition"),
            Map.entry("RATIO_TARGET_DEADBAND", "ratioTapChanger.targetDeadband"),
            Map.entry("REGULATION_VALUE", "phaseTapChanger.regulationValue"),
            Map.entry("PHASE_LOW_TAP_POSITION", "phaseTapChanger.lowTapPosition"),
            Map.entry("PHASE_HIGH_TAP_POSITION", "phaseTapChanger.steps"),
            Map.entry("PHASE_TAP_POSITION", "phaseTapChanger.tapPosition"),
            Map.entry("PHASE_TARGET_DEADBAND", "phaseTapChanger.targetDeadband"),
            Map.entry("SELECTED_OPERATIONAL_LIMITS_GROUP_ID1", "selectedOperationalLimitsGroupId1"),
            Map.entry("SELECTED_OPERATIONAL_LIMITS_GROUP_ID2", "selectedOperationalLimitsGroupId2")));
        ALIASES.put(IdentifiableType.SHUNT_COMPENSATOR, Map.of(
            "MAXIMUM_SECTION_COUNT", "maximumSectionCount",
            "SECTION_COUNT", "sectionCount",
            "MAX_SUSCEPTANCE", "maxSusceptance",
            "MAX_Q_AT_NOMINAL_V", "maxQAtNominalV"));
        ALIASES.put(IdentifiableType.STATIC_VAR_COMPENSATOR, Map.of(
            "REACTIVE_POWER_MEASUREMENT_VALUE", "qMeasurementValue",
            "REACTIVE_POWER_MEASUREMENT_VALIDITY", "qMeasurementValidity"));
        ALIASES.put(IdentifiableType.VOLTAGE_LEVEL, Map.of(
            "NOMINAL_VOLTAGE", "nominalV",
            "LOW_VOLTAGE_LIMIT", "lowVoltageLimit",
            "HIGH_VOLTAGE_LIMIT", "highVoltageLimit",
            "LOW_SHORT_CIRCUIT_CURRENT_LIMIT", "ipMin",
            "HIGH_SHORT_CIRCUIT_CURRENT_LIMIT", "ipMax"));
    }

    private AttributeNames() {
    }

    public static Set<String> ofEditedField(IdentifiableType type, String editedField) {
        if (editedField == null) {
            return Set.of();
        }
        String name = Optional.ofNullable(type).map(ALIASES::get).map(aliases -> aliases.get(editedField))
            .orElseGet(() -> PROPERTY_ALIASES.getOrDefault(editedField, editedField));
        return Set.of(name);
    }

    public static boolean matches(String attribute, Set<String> searched) {
        if (searched.contains(attribute)) {
            return true;
        }
        int dot = attribute.indexOf('.');
        while (dot > 0) {
            if (searched.contains(attribute.substring(0, dot))) {
                return true;
            }
            dot = attribute.indexOf('.', dot + 1);
        }
        return false;
    }
}
