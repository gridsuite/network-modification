/**
 * Copyright (c) 2026, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.modifications.utils.factories;

import org.gridsuite.modification.dto.FilterInfos;

import java.util.UUID;

/**
 * @author Bassel El Cheikh <bassel.el-cheikh_externe at rte-france.com>
 */
public final class FactoriesConstants {

    public static final String PROPERTY_NAME = "property-name";
    public static final String PROPERTY_VALUE = "property-value";
    public static final Double MEASUREMENT_P_VALUE = 11.0;
    public static final Double MEASUREMENT_Q_VALUE = -2.0;
    public static final Boolean MEASUREMENT_P_VALID = false;
    public static final Boolean MEASUREMENT_Q_VALID = true;
    public static final UUID FILTER_ID_1 = UUID.randomUUID();
    public static final UUID FILTER_ID_2 = UUID.randomUUID();
    public static final UUID FILTER_ID_3 = UUID.randomUUID();
    public static final UUID FILTER_ID_4 = UUID.randomUUID();
    public static final UUID FILTER_ID_5 = UUID.randomUUID();
    public static final UUID FILTER_ID_6 = UUID.randomUUID();
    public static final UUID FILTER_ID_7 = UUID.randomUUID();
    public static final Double LINE_MEASUREMENT_P_VALUE = 10.0;
    public static final Double LINE_MEASUREMENT_Q_VALUE = -10.0;
    public static final Boolean LINE_MEASUREMENT_P_VALID = true;
    public static final Boolean LINE_MEASUREMENT_Q_VALID = false;
    public static final Double LOAD_MEASUREMENT_P_VALUE = 10.0;
    public static final Double LOAD_MEASUREMENT_Q_VALUE = -10.0;
    public static final Boolean LOAD_MEASUREMENT_P_VALID = true;
    public static final Boolean LOAD_MEASUREMENT_Q_VALID = false;
    public static final String OPERATING_STATUS_LINE_ID = "line2";
    public static final String OPERATING_STATUS_HVDC_LINE_ID = "hvdcLine";
    public static final String OPERATING_STATUS_BRANCH_ID = "trf1";
    public static final String OPERATING_STATUS_BUSBAR_ID = "1.A";
    public static final Double MEASUREMENT_V_VALUE = 400.0;
    public static final Boolean MEASUREMENT_V_VALID = true;
    public static final int RATIO_TAP_POSITION_MEASUREMENT = 3;
    public static final int PHASE_TAP_POSITION_MEASUREMENT = -2;
    public static final Double CS_1_MEASUREMENT_P_VALUE = 400.0;
    public static final Boolean CS_1_MEASUREMENT_P_VALID = true;
    public static final Double CS_1_MEASUREMENT_Q_VALUE = 100.0;
    public static final Boolean CS_1_MEASUREMENT_Q_VALID = false;
    public static final Double CS_2_MEASUREMENT_P_VALUE = 225.0;
    public static final Boolean CS_2_MEASUREMENT_P_VALID = false;
    public static final Double CS_2_MEASUREMENT_Q_VALUE = 50.0;
    public static final Boolean CS_2_MEASUREMENT_Q_VALID = true;
    public static final Double TWT_MEASUREMENT_P_VALUE = 150.0;
    public static final Double TWT_MEASUREMENT_Q_VALUE = -20.0;
    public static final Boolean TWT_MEASUREMENT_P_VALID = false;
    public static final Boolean TWT_MEASUREMENT_Q_VALID = true;
    public static final Double SHUNT_MEASUREMENT_Q_VALUE = 10.0;
    public static final Boolean SHUNT_MEASUREMENT_Q_VALID = true;
    public static final String SVC_ID = "v3Compensator";

    public static final FilterInfos FILTER1 = new FilterInfos(FILTER_ID_1, "filter1");
    public static final FilterInfos FILTER2 = new FilterInfos(FILTER_ID_2, "filter2");
    public static final FilterInfos FILTER3 = new FilterInfos(FILTER_ID_3, "filter3");
    public static final FilterInfos FILTER4 = new FilterInfos(FILTER_ID_4, "filter4");
    public static final FilterInfos FILTER5 = new FilterInfos(FILTER_ID_5, "filter5");
    public static final FilterInfos FILTER6 = new FilterInfos(FILTER_ID_6, "filter6");
    public static final FilterInfos FILTER7 = new FilterInfos(FILTER_ID_7, "filter7");

    private FactoriesConstants() {
    }

}
