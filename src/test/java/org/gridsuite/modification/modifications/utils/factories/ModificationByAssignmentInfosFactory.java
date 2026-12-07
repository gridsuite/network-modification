/**
 * Copyright (c) 2026, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.modifications.utils.factories;


import com.powsybl.iidm.network.IdentifiableType;
import com.powsybl.iidm.network.LoadType;
import org.gridsuite.modification.dto.FilterInfos;
import org.gridsuite.modification.dto.ModificationByAssignmentInfos;
import org.gridsuite.modification.dto.byfilter.assignment.*;
import org.gridsuite.modification.dto.byfilter.equipmentfield.*;
import org.gridsuite.modification.modifications.data.assignment.DataType;

import java.time.Instant;
import java.util.ArrayList;
import java.util.List;
import java.util.UUID;

import static org.gridsuite.modification.dto.byfilter.equipmentfield.PropertyField.OPERATIONAL_LIMITS_GROUP_1_WITH_PROPERTIES;
import static org.gridsuite.modification.dto.byfilter.equipmentfield.PropertyField.OPERATIONAL_LIMITS_GROUP_2_WITH_PROPERTIES;
import static org.gridsuite.modification.modifications.utils.factories.FactoriesConstants.*;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.spy;

/**
 * @author Bassel El Cheikh <bassel.el-cheikh_externe at rte-france.com>
 */

public class ModificationByAssignmentInfosFactory {

    public static final FilterInfos filter1 = new FilterInfos(FILTER_ID_1, "filter1");
    public static final FilterInfos filter2 = new FilterInfos(FILTER_ID_2, "filter2");
    public static final FilterInfos filter3 = new FilterInfos(FILTER_ID_3, "filter3");
    public static final FilterInfos filter4 = new FilterInfos(FILTER_ID_4, "filter4");
    public static final FilterInfos filter5 = new FilterInfos(FILTER_ID_5, "filter5");
    public static final FilterInfos filter6 = new FilterInfos(FILTER_ID_6, "filter6");

    public static final Double NEW_POWER_MEASUREMENT_VALUE = 25.;
    public static final boolean NEW_POWER_MEASUREMENT_VALIDITY = false;

    private ModificationByAssignmentInfosFactory() {

    }

    public static ModificationByAssignmentInfos buildModification(IdentifiableType identifiableType, List<AssignmentInfos<?>> assignmentInfos) {
        return ModificationByAssignmentInfos.builder()
                .equipmentType(identifiableType)
                .assignmentInfosList(assignmentInfos)
                .stashed(false)
                .date(Instant.now())
                .build();
    }

    private static List<AssignmentInfos<?>>  getBasicAssignmentInfos() {
        PropertyAssignmentInfos spyAssignmentInfos = spy(PropertyAssignmentInfos.builder()
                .editedField(PropertyField.FREE_PROPERTIES.name())
                .propertyName("propertyName")
                .value("propertyValue")
                .filters(List.of(filter1))
                .build());
        doReturn(DataType.PROPERTY).when(spyAssignmentInfos).getDataType();
        return new ArrayList<>(List.of(spyAssignmentInfos));
    }

    public static ModificationByAssignmentInfos buildBatteryModificationByAssignmentInfos() {
        DoubleAssignmentInfos assignmentInfos1 = DoubleAssignmentInfos.builder()
                .filters(List.of(filter1, filter2))
                .editedField(BatteryField.MAXIMUM_ACTIVE_POWER.name())
                .value(80.)
                .build();

        DoubleAssignmentInfos assignmentInfos2 = DoubleAssignmentInfos.builder()
                .filters(List.of(filter3))
                .editedField(BatteryField.MINIMUM_ACTIVE_POWER.name())
                .value(30.)
                .build();

        DoubleAssignmentInfos assignmentInfos3 = DoubleAssignmentInfos.builder()
                .filters(List.of(filter5))
                .editedField(BatteryField.ACTIVE_POWER_SET_POINT.name())
                .value(75.)
                .build();

        DoubleAssignmentInfos assignmentInfos4 = DoubleAssignmentInfos.builder()
                .filters(List.of(filter4))
                .editedField(BatteryField.REACTIVE_POWER_SET_POINT.name())
                .value(2.)
                .build();

        DoubleAssignmentInfos assignmentInfos5 = DoubleAssignmentInfos.builder()
                .filters(List.of(filter4))
                .editedField(BatteryField.DROOP.name())
                .value(2.)
                .build();

        DoubleAssignmentInfos assignmentInfos6 = DoubleAssignmentInfos.builder()
                .filters(List.of(filter4))
                .editedField(BatteryField.TRANSIENT_REACTANCE.name())
                .value(3.)
                .build();

        DoubleAssignmentInfos assignmentInfos7 = DoubleAssignmentInfos.builder()
                .filters(List.of(filter4))
                .editedField(BatteryField.STEP_UP_TRANSFORMER_REACTANCE.name())
                .value(4.)
                .build();

        DoubleAssignmentInfos assignmentInfos8 = DoubleAssignmentInfos.builder()
                .filters(List.of(filter4))
                .editedField(BatteryField.VOLTAGE_SET_POINT.name())
                .value(400.)
                .build();

        BooleanAssignmentInfos assignmentInfos9 = BooleanAssignmentInfos.builder()
                .filters(List.of(filter4))
                .editedField(BatteryField.VOLTAGE_REGULATOR_ON.name())
                .value(true)
                .build();

        BooleanAssignmentInfos assignmentInfos10 = BooleanAssignmentInfos.builder()
                .filters(List.of(filter2))
                .editedField(BatteryField.VOLTAGE_REGULATOR_ON.name())
                .value(null)
                .build();

        List<AssignmentInfos<?>> infosList = getBasicAssignmentInfos();
        infosList.addAll(List.of(assignmentInfos1, assignmentInfos2, assignmentInfos3, assignmentInfos4,
                assignmentInfos5, assignmentInfos6, assignmentInfos7, assignmentInfos8, assignmentInfos9, assignmentInfos10));

        return buildModification(IdentifiableType.BATTERY, infosList);
    }

    public static ModificationByAssignmentInfos buildGeneratorModificationByAssignmentInfos() {
        DoubleAssignmentInfos assignmentInfos1 = DoubleAssignmentInfos.builder()
                .editedField(GeneratorField.REACTIVE_POWER_SET_POINT.name())
                .value(50.)
                .filters(List.of(filter1, filter2))
                .build();

        DoubleAssignmentInfos assignmentInfos2 = DoubleAssignmentInfos.builder()
                .editedField(GeneratorField.DROOP.name())
                .value(2.)
                .filters(List.of(filter3))
                .build();

        DoubleAssignmentInfos assignmentInfos3 = DoubleAssignmentInfos.builder()
                .editedField(GeneratorField.RATED_NOMINAL_POWER.name())
                .value(2.)
                .filters(List.of(filter5))
                .build();

        DoubleAssignmentInfos assignmentInfos4 = DoubleAssignmentInfos.builder()
                .editedField(GeneratorField.MARGINAL_COST.name())
                .value(2.)
                .filters(List.of(filter1))
                .build();

        DoubleAssignmentInfos assignmentInfos5 = DoubleAssignmentInfos.builder()
                .editedField(GeneratorField.VOLTAGE_SET_POINT.name())
                .value(2.)
                .filters(List.of(filter4))
                .build();

        DoubleAssignmentInfos assignmentInfos6 = DoubleAssignmentInfos.builder()
                .editedField(GeneratorField.PLANNED_ACTIVE_POWER_SET_POINT.name())
                .value(10.)
                .filters(List.of(filter1))
                .build();

        DoubleAssignmentInfos assignmentInfos7 = DoubleAssignmentInfos.builder()
                .editedField(GeneratorField.MINIMUM_ACTIVE_POWER.name())
                .value(2.)
                .filters(List.of(filter1, filter2))
                .build();

        DoubleAssignmentInfos assignmentInfos8 = DoubleAssignmentInfos.builder()
                .editedField(GeneratorField.PLANNED_OUTAGE_RATE.name())
                .value(0.1)
                .filters(List.of(filter1))
                .build();

        DoubleAssignmentInfos assignmentInfos9 = DoubleAssignmentInfos.builder()
                .editedField(GeneratorField.FORCED_OUTAGE_RATE.name())
                .value(0.05)
                .filters(List.of(filter1))
                .build();

        DoubleAssignmentInfos assignmentInfos10 = DoubleAssignmentInfos.builder()
                .editedField(GeneratorField.MAXIMUM_ACTIVE_POWER.name())
                .value(300.)
                .filters(List.of(filter1, filter2, filter3, filter4, filter5))
                .build();

        DoubleAssignmentInfos assignmentInfos11 = DoubleAssignmentInfos.builder()
                .editedField(GeneratorField.TRANSIENT_REACTANCE.name())
                .value(0.2)
                .filters(List.of(filter2))
                .build();

        DoubleAssignmentInfos assignmentInfos12 = DoubleAssignmentInfos.builder()
                .editedField(GeneratorField.STEP_UP_TRANSFORMER_REACTANCE.name())
                .value(0.3)
                .filters(List.of(filter2))
                .build();

        DoubleAssignmentInfos assignmentInfos13 = DoubleAssignmentInfos.builder()
                .editedField(GeneratorField.Q_PERCENT.name())
                .value(0.25)
                .filters(List.of(filter4))
                .build();

        BooleanAssignmentInfos assignmentInfos14 = BooleanAssignmentInfos.builder()
                .editedField(GeneratorField.VOLTAGE_REGULATOR_ON.name())
                .value(true)
                .filters(List.of(filter1))
                .build();

        DoubleAssignmentInfos assignmentInfos15 = DoubleAssignmentInfos.builder()
                .editedField(GeneratorField.TRANSIENT_REACTANCE.name())
                .value(Double.NaN)
                .filters(List.of(filter1))
                .build();

        DoubleAssignmentInfos assignmentInfos16 = DoubleAssignmentInfos.builder()
                .editedField(GeneratorField.STEP_UP_TRANSFORMER_REACTANCE.name())
                .value(Double.NaN)
                .filters(List.of(filter1))
                .build();

        DoubleAssignmentInfos assignmentInfos17 = DoubleAssignmentInfos.builder()
                .editedField(GeneratorField.PLANNED_OUTAGE_RATE.name())
                .value(10.)
                .filters(List.of(filter6))
                .build();

        DoubleAssignmentInfos assignmentInfos18 = DoubleAssignmentInfos.builder()
                .editedField(GeneratorField.FORCED_OUTAGE_RATE.name())
                .value(11.)
                .filters(List.of(filter6))
                .build();

        DoubleAssignmentInfos assignmentInfos19 = DoubleAssignmentInfos.builder()
                .editedField(GeneratorField.Q_PERCENT.name())
                .value(120.)
                .filters(List.of(filter6))
                .build();

        DoubleAssignmentInfos assignmentInfos20 = DoubleAssignmentInfos.builder()
                .editedField(GeneratorField.Q_PERCENT.name())
                .value(120.)
                .filters(List.of(new FilterInfos(UUID.randomUUID(), "filterNotFound")))
                .build();

        List<AssignmentInfos<?>> infosList = getBasicAssignmentInfos();
        infosList.addAll(List.of(
                assignmentInfos1,
                assignmentInfos2,
                assignmentInfos3,
                assignmentInfos4,
                assignmentInfos5,
                assignmentInfos6,
                assignmentInfos7,
                assignmentInfos8,
                assignmentInfos9,
                assignmentInfos10,
                assignmentInfos11,
                assignmentInfos12,
                assignmentInfos13,
                assignmentInfos14,
                assignmentInfos15,
                assignmentInfos16,
                assignmentInfos17,
                assignmentInfos18,
                assignmentInfos19,
                assignmentInfos20
        ));

        return buildModification(IdentifiableType.GENERATOR, infosList);
    }


    public static  ModificationByAssignmentInfos buildLineModificationByAssignmentInfos() {
        DoubleAssignmentInfos assignmentInfos1 = DoubleAssignmentInfos.builder()
                .filters(List.of(filter1))
                .editedField(LineField.X.name())
                .value(20.)
                .build();

        IntegerAssignmentInfos assignmentInfos2 = IntegerAssignmentInfos.builder()
                .filters(List.of(filter2))
                .editedField(LineField.R.name())
                .value(40)
                .build();

        IntegerAssignmentInfos assignmentInfos3 = IntegerAssignmentInfos.builder()
                .filters(List.of(filter2))
                .editedField(LineField.G1.name())
                .value(35)
                .build();

        DoubleAssignmentInfos assignmentInfos4 = DoubleAssignmentInfos.builder()
                .filters(List.of(filter1))
                .editedField(LineField.G2.name())
                .value(10.)
                .build();

        DoubleAssignmentInfos assignmentInfos5 = DoubleAssignmentInfos.builder()
                .filters(List.of(filter4))
                .editedField(LineField.B1.name())
                .value(21.)
                .build();

        IntegerAssignmentInfos assignmentInfos6 = IntegerAssignmentInfos.builder()
                .filters(List.of(filter3))
                .editedField(LineField.B2.name())
                .value(90)
                .build();

        StringAssignmentInfos assignmentInfos7 = StringAssignmentInfos.builder()
                .filters(List.of(filter1))
                .editedField(LineField.SELECTED_OPERATIONAL_LIMITS_GROUP_ID1.name())
                .value("group1")
                .build();

        StringAssignmentInfos assignmentInfos8 = StringAssignmentInfos.builder()
                .filters(List.of(filter2))
                .editedField(LineField.SELECTED_OPERATIONAL_LIMITS_GROUP_ID2.name())
                .value("group2")
                .build();

        StringAssignmentInfos assignmentInfos9 = StringAssignmentInfos.builder()
                .filters(List.of(filter3))
                .editedField(LineField.SELECTED_OPERATIONAL_LIMITS_GROUP_ID1.name())
                .value(null)
                .build();

        StringAssignmentInfos assignmentInfos10 = StringAssignmentInfos.builder()
                .filters(List.of(filter3))
                .editedField(LineField.SELECTED_OPERATIONAL_LIMITS_GROUP_ID2.name())
                .value("")
                .build();

        List<AssignmentInfos<?>> infosList = getBasicAssignmentInfos();
        infosList.addAll(List.of(assignmentInfos1,
                assignmentInfos2,
                assignmentInfos3,
                assignmentInfos4,
                assignmentInfos5,
                assignmentInfos6,
                assignmentInfos7,
                assignmentInfos8,
                assignmentInfos9,
                assignmentInfos10));

        return buildModification(IdentifiableType.LINE, infosList);
    }

    public static ModificationByAssignmentInfos buildLoadModificationByAssignmentInfos() {
        DoubleAssignmentInfos assignmentInfos1 = DoubleAssignmentInfos.builder()
                .editedField(LoadField.ACTIVE_POWER_SET_POINT.name())
                .value(25.)
                .filters(List.of(filter1))
                .build();

        DoubleAssignmentInfos assignmentInfos2 = DoubleAssignmentInfos.builder()
                .editedField(LoadField.REACTIVE_POWER_SET_POINT.name())
                .value(2.5)
                .filters(List.of(filter2))
                .build();

        EnumAssignmentInfos assignmentInfos3 = EnumAssignmentInfos.builder()
                .editedField(LoadField.LOAD_TYPE.name())
                .value(LoadType.AUXILIARY.name())
                .filters(List.of(filter1))
                .build();

        List<AssignmentInfos<?>> infosList = getBasicAssignmentInfos();
        infosList.addAll(List.of(assignmentInfos1, assignmentInfos2, assignmentInfos3));

        return buildModification(IdentifiableType.LOAD, infosList);
    }

    public static ModificationByAssignmentInfos buildOperatingLimitsGroupsModificationByAssignmentInfos() {
        PropertyAssignmentInfos assignmentInfos1 = PropertyAssignmentInfos.builder()
                .filters(List.of(filter1))
                .editedField(OPERATIONAL_LIMITS_GROUP_1_WITH_PROPERTIES.name())
                .propertyName("property1")
                .value("value1")
                .build();
        PropertyAssignmentInfos assignmentInfos2 = PropertyAssignmentInfos.builder()
                .filters(List.of(filter2))
                .editedField(OPERATIONAL_LIMITS_GROUP_2_WITH_PROPERTIES.name())
                .propertyName("property2")
                .value("value2")
                .build();
        PropertyAssignmentInfos assignmentInfos3 = PropertyAssignmentInfos.builder()
                .filters(List.of(filter3))
                .editedField(OPERATIONAL_LIMITS_GROUP_1_WITH_PROPERTIES.name())
                .propertyName("property0")
                .value("value0")
                .build();
        List<AssignmentInfos<?>> infosList = getBasicAssignmentInfos();
        infosList.addAll(List.of(assignmentInfos1, assignmentInfos2, assignmentInfos3));

        return buildModification(IdentifiableType.LINE, infosList);
    }

    public static ModificationByAssignmentInfos buildShuntCompensatorModificationByAssignmentInfos() {

        IntegerAssignmentInfos assignmentInfos1 = IntegerAssignmentInfos.builder()
                .editedField(ShuntCompensatorField.MAXIMUM_SECTION_COUNT.name())
                .value(8)
                .filters(List.of(filter1, filter2))
                .build();

        IntegerAssignmentInfos assignmentInfos2 = IntegerAssignmentInfos.builder()
                .editedField(ShuntCompensatorField.SECTION_COUNT.name())
                .value(2)
                .filters(List.of(filter3))
                .build();

        DoubleAssignmentInfos assignmentInfos3 = DoubleAssignmentInfos.builder()
                .editedField(ShuntCompensatorField.MAX_SUSCEPTANCE.name())
                .value(5.)
                .filters(List.of(filter4))
                .build();

        DoubleAssignmentInfos assignmentInfos4 = DoubleAssignmentInfos.builder()
                .editedField(ShuntCompensatorField.MAX_Q_AT_NOMINAL_V.name())
                .value(10.)
                .filters(List.of(filter5))
                .build();

        List<AssignmentInfos<?>> infosList = getBasicAssignmentInfos();
        infosList.addAll(List.of(assignmentInfos1, assignmentInfos2, assignmentInfos3, assignmentInfos4));

        return buildModification(IdentifiableType.SHUNT_COMPENSATOR, infosList);
    }


    public static ModificationByAssignmentInfos buildStaticVarCompensatorModificationByAssignmentInfos() {
        DoubleAssignmentInfos assignmentInfos1 = DoubleAssignmentInfos.builder()
                .editedField(StaticVarCompensatorField.REACTIVE_POWER_MEASUREMENT_VALUE.name())
                .value(NEW_POWER_MEASUREMENT_VALUE)
                .filters(List.of(filter1))
                .build();

        BooleanAssignmentInfos assignmentInfos2 = BooleanAssignmentInfos.builder()
                .editedField(StaticVarCompensatorField.REACTIVE_POWER_MEASUREMENT_VALIDITY.name())
                .value(NEW_POWER_MEASUREMENT_VALIDITY)
                .filters(List.of(filter1))
                .build();

        List<AssignmentInfos<?>> infosList = getBasicAssignmentInfos();
        infosList.addAll(List.of(assignmentInfos1, assignmentInfos2));

        return buildModification(IdentifiableType.STATIC_VAR_COMPENSATOR, infosList);
    }

    public static ModificationByAssignmentInfos buildTwoWindingsTransformerModificationByAssignmentInfos()  {
        DoubleAssignmentInfos assignmentInfos1 = DoubleAssignmentInfos.builder()
                .filters(List.of(filter1))
                .editedField(TwoWindingsTransformerField.TARGET_V.name())
                .value(2.)
                .build();

        IntegerAssignmentInfos assignmentInfos2 = IntegerAssignmentInfos.builder()
                .filters(List.of(filter2))
                .editedField(TwoWindingsTransformerField.RATIO_TAP_POSITION.name())
                .value(4)
                .build();

        IntegerAssignmentInfos assignmentInfos3 = IntegerAssignmentInfos.builder()
                .filters(List.of(filter2))
                .editedField(TwoWindingsTransformerField.RATIO_LOW_TAP_POSITION.name())
                .value(4)
                .build();

        DoubleAssignmentInfos assignmentInfos4 = DoubleAssignmentInfos.builder()
                .filters(List.of(filter1))
                .editedField(TwoWindingsTransformerField.RATIO_TARGET_DEADBAND.name())
                .value(5.)
                .build();

        DoubleAssignmentInfos assignmentInfos5 = DoubleAssignmentInfos.builder()
                .filters(List.of(filter4))
                .editedField(TwoWindingsTransformerField.REGULATION_VALUE.name())
                .value(2.)
                .build();

        IntegerAssignmentInfos assignmentInfos6 = IntegerAssignmentInfos.builder()
                .filters(List.of(filter3))
                .editedField(TwoWindingsTransformerField.PHASE_TAP_POSITION.name())
                .value(2)
                .build();

        IntegerAssignmentInfos assignmentInfos7 = IntegerAssignmentInfos.builder()
                .filters(List.of(filter3))
                .editedField(TwoWindingsTransformerField.PHASE_LOW_TAP_POSITION.name())
                .value(2)
                .build();

        DoubleAssignmentInfos assignmentInfos8 = DoubleAssignmentInfos.builder()
                .filters(List.of(filter4))
                .editedField(TwoWindingsTransformerField.PHASE_TARGET_DEADBAND.name())
                .value(10.)
                .build();

        DoubleAssignmentInfos assignmentInfos9 = DoubleAssignmentInfos.builder()
                .filters(List.of(filter1, filter4))
                .editedField(TwoWindingsTransformerField.X.name())
                .value(20.)
                .build();

        DoubleAssignmentInfos assignmentInfos10 = DoubleAssignmentInfos.builder()
                .filters(List.of(filter2, filter3))
                .editedField(TwoWindingsTransformerField.R.name())
                .value(2.)
                .build();

        DoubleAssignmentInfos assignmentInfos11 = DoubleAssignmentInfos.builder()
                .filters(List.of(filter4, filter2))
                .editedField(TwoWindingsTransformerField.G.name())
                .value(25.)
                .build();

        DoubleAssignmentInfos assignmentInfos12 = DoubleAssignmentInfos.builder()
                .filters(List.of(filter1, filter3))
                .editedField(TwoWindingsTransformerField.B.name())
                .value(2.5)
                .build();

        DoubleAssignmentInfos assignmentInfos13 = DoubleAssignmentInfos.builder()
                .filters(List.of(filter2))
                .editedField(TwoWindingsTransformerField.RATED_U1.name())
                .value(15.)
                .build();

        DoubleAssignmentInfos assignmentInfos14 = DoubleAssignmentInfos.builder()
                .filters(List.of(filter3, filter2))
                .editedField(TwoWindingsTransformerField.RATED_U2.name())
                .value(0.5)
                .build();

        DoubleAssignmentInfos assignmentInfos15 = DoubleAssignmentInfos.builder()
                .filters(List.of(filter1, filter2))
                .editedField(TwoWindingsTransformerField.RATED_S.name())
                .value(2.)
                .build();

        StringAssignmentInfos assignmentInfos16 = StringAssignmentInfos.builder()
                .filters(List.of(filter1))
                .editedField(TwoWindingsTransformerField.SELECTED_OPERATIONAL_LIMITS_GROUP_ID1.name())
                .value("group1")
                .build();

        StringAssignmentInfos assignmentInfos17 = StringAssignmentInfos.builder()
                .filters(List.of(filter2))
                .editedField(TwoWindingsTransformerField.SELECTED_OPERATIONAL_LIMITS_GROUP_ID2.name())
                .value("group2")
                .build();

        StringAssignmentInfos assignmentInfos18 = StringAssignmentInfos.builder()
                .filters(List.of(filter3))
                .editedField(TwoWindingsTransformerField.SELECTED_OPERATIONAL_LIMITS_GROUP_ID1.name())
                .value(null)
                .build();

        StringAssignmentInfos assignmentInfos19 = StringAssignmentInfos.builder()
                .filters(List.of(filter3))
                .editedField(TwoWindingsTransformerField.SELECTED_OPERATIONAL_LIMITS_GROUP_ID2.name())
                .value("")
                .build();

        // High tap position is always equals to lowTapPosition + steps.size() - 1 and its modification is ignored
        IntegerAssignmentInfos assignmentInfos20 = IntegerAssignmentInfos.builder()
                .filters(List.of(filter1))
                .editedField(TwoWindingsTransformerField.RATIO_HIGH_TAP_POSITION.name())
                .value(10)
                .build();

        // High tap position is always equals to lowTapPosition + steps.size() - 1 and its modification is ignored
        IntegerAssignmentInfos assignmentInfos21 = IntegerAssignmentInfos.builder()
                .filters(List.of(filter3))
                .editedField(TwoWindingsTransformerField.PHASE_HIGH_TAP_POSITION.name())
                .value(10)
                .build();

        List<AssignmentInfos<?>> infosList = getBasicAssignmentInfos();
        infosList.addAll(List.of(assignmentInfos1,
                assignmentInfos2,
                assignmentInfos3,
                assignmentInfos4,
                assignmentInfos5,
                assignmentInfos6,
                assignmentInfos7,
                assignmentInfos8,
                assignmentInfos9,
                assignmentInfos10,
                assignmentInfos11,
                assignmentInfos12,
                assignmentInfos13,
                assignmentInfos14,
                assignmentInfos15,
                assignmentInfos16,
                assignmentInfos17,
                assignmentInfos18,
                assignmentInfos19,
                assignmentInfos20,
                assignmentInfos21));

        return buildModification(IdentifiableType.TWO_WINDINGS_TRANSFORMER, infosList);
    }

    public static ModificationByAssignmentInfos buildVoltageLevelModificationByAssignmentInfos(){
        DoubleAssignmentInfos assignmentInfos1 = DoubleAssignmentInfos.builder()
                .editedField(VoltageLevelField.LOW_VOLTAGE_LIMIT.name())
                .value(10.)
                .filters(List.of(filter1, filter2))
                .build();

        DoubleAssignmentInfos assignmentInfos2 = DoubleAssignmentInfos.builder()
                .editedField(VoltageLevelField.HIGH_VOLTAGE_LIMIT.name())
                .value(120.)
                .filters(List.of(filter3))
                .build();

        DoubleAssignmentInfos assignmentInfos3 = DoubleAssignmentInfos.builder()
                .editedField(VoltageLevelField.NOMINAL_VOLTAGE.name())
                .value(150.)
                .filters(List.of(filter4))
                .build();

        DoubleAssignmentInfos assignmentInfos4 = DoubleAssignmentInfos.builder()
                .editedField(VoltageLevelField.LOW_SHORT_CIRCUIT_CURRENT_LIMIT.name())
                .value(2.)
                .filters(List.of(filter5))
                .build();

        DoubleAssignmentInfos assignmentInfos5 = DoubleAssignmentInfos.builder()
                .editedField(VoltageLevelField.HIGH_SHORT_CIRCUIT_CURRENT_LIMIT.name())
                .value(80.)
                .filters(List.of(filter4, filter5))
                .build();

        DoubleAssignmentInfos assignmentInfos6 = DoubleAssignmentInfos.builder()
                .editedField(VoltageLevelField.LOW_VOLTAGE_LIMIT.name())
                .value(440.)
                .filters(List.of(filter6))
                .build();

        DoubleAssignmentInfos assignmentInfos7 = DoubleAssignmentInfos.builder()
                .editedField(VoltageLevelField.HIGH_VOLTAGE_LIMIT.name())
                .value(360.)
                .filters(List.of(filter6))
                .build();

        DoubleAssignmentInfos assignmentInfos8 = DoubleAssignmentInfos.builder()
                .editedField(VoltageLevelField.LOW_SHORT_CIRCUIT_CURRENT_LIMIT.name())
                .value(220.)
                .filters(List.of(filter6))
                .build();

        DoubleAssignmentInfos assignmentInfos9 = DoubleAssignmentInfos.builder()
                .editedField(VoltageLevelField.HIGH_SHORT_CIRCUIT_CURRENT_LIMIT.name())
                .value(80.)
                .filters(List.of(filter6))
                .build();

        return buildModification(IdentifiableType.VOLTAGE_LEVEL, List.of(assignmentInfos1, assignmentInfos2, assignmentInfos3, assignmentInfos4, assignmentInfos5,
                assignmentInfos6, assignmentInfos7, assignmentInfos8, assignmentInfos9));
    }
}
