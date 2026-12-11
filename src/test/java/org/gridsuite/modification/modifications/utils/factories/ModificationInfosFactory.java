/**
 * Copyright (c) 2026, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.modifications.utils.factories;

import com.powsybl.iidm.network.*;
import com.powsybl.iidm.network.extensions.ConnectablePosition;
import org.gridsuite.modification.ReactiveVariationMode;
import org.gridsuite.modification.VariationMode;
import org.gridsuite.modification.VariationType;
import org.gridsuite.modification.dto.*;

import java.time.Instant;
import java.time.temporal.ChronoUnit;
import java.util.ArrayList;
import java.util.List;
import java.util.UUID;

import static org.gridsuite.modification.modifications.utils.factories.FactoriesConstants.*;

/**
 * @author Bassel El Cheikh <bassel.el-cheikh_externe at rte-france.com>
 */
public final class ModificationInfosFactory {

    private ModificationInfosFactory() {
    }

    public static LineSplitWithVoltageLevelInfos buildLineSplitWithVoltageLevel() {
        return LineSplitWithVoltageLevelInfos.builder()
                .stashed(false)
                .lineToSplitId("line2")
                .percent(10.0)
                .mayNewVoltageLevelInfos(null)
                .existingVoltageLevelId("v4")
                .bbsOrBusId("1.A")
                .newLine1Id("nl1v")
                .newLine1Name("NewLine1")
                .newLine2Id("nl2v")
                .newLine2Name("NewLine2")
                .build();
    }

    public static GeneratorScalingInfos buildGeneratorScaling() {
        FilterInfos filter1 = FilterInfos.builder()
                .id(FILTER_ID_1)
                .name("filter1")
                .build();

        FilterInfos filter2 = FilterInfos.builder()
                .id(FILTER_ID_2)
                .name("filter2")
                .build();

        FilterInfos filter3 = FilterInfos.builder()
                .id(FILTER_ID_3)
                .name("filter3")
                .build();

        FilterInfos filter4 = FilterInfos.builder()
                .id(FILTER_ID_4)
                .name("filter4")
                .build();

        FilterInfos filter5 = FilterInfos.builder()
                .id(FILTER_ID_5)
                .name("filter5")
                .build();

        ScalingVariationInfos variation1 = ScalingVariationInfos.builder()
                .variationMode(VariationMode.PROPORTIONAL_TO_PMAX)
                .variationValue(50D)
                .filters(List.of(filter1))
                .build();

        ScalingVariationInfos variation2 = ScalingVariationInfos.builder()
                .variationMode(VariationMode.REGULAR_DISTRIBUTION)
                .variationValue(50D)
                .filters(List.of(filter2))
                .build();

        ScalingVariationInfos variation3 = ScalingVariationInfos.builder()
                .variationMode(VariationMode.STACKING_UP)
                .variationValue(50D)
                .filters(List.of(filter3))
                .build();

        ScalingVariationInfos variation4 = ScalingVariationInfos.builder()
                .variationMode(VariationMode.VENTILATION)
                .variationValue(50D)
                .filters(List.of(filter4))
                .build();

        ScalingVariationInfos variation5 = ScalingVariationInfos.builder()
                .variationMode(VariationMode.PROPORTIONAL)
                .variationValue(50D)
                .filters(List.of(filter1, filter5))
                .build();

        return GeneratorScalingInfos.builder()
                .stashed(false)
                .date(Instant.now().truncatedTo(ChronoUnit.MICROS))
                .variationType(VariationType.DELTA_P)
                .variations(List.of(variation1, variation2, variation3, variation4, variation5))
                .build();
    }

    public static GroovyScriptInfos buildGroovyScript() {
        return GroovyScriptInfos.builder()
                .stashed(false)
                .script("network.getGenerator('idGenerator').targetP=12\n")
                .build();
    }

    public static LinesAttachToSplitLinesInfos buildLinesAttachToSplitLines() {
        return LinesAttachToSplitLinesInfos.builder()
                .stashed(false)
                .lineToAttachTo1Id("l1")
                .lineToAttachTo2Id("l2")
                .attachedLineId("l3")
                .voltageLevelId("v4")
                .bbsBusId("bbs4")
                .replacingLine1Id("nl1")
                .replacingLine1Name("NewLine1")
                .replacingLine2Id("nl2")
                .replacingLine2Name("NewLine2")
                .build();
    }

    public static LoadScalingInfos buildLoadScaling() {
        FilterInfos filter1 = FilterInfos.builder()
            .id(FILTER_ID_1)
            .name("filter1")
            .build();

        FilterInfos filter2 = FilterInfos.builder()
            .id(FILTER_ID_2)
            .name("filter2")
            .build();

        FilterInfos filter3 = FilterInfos.builder()
            .id(FILTER_ID_3)
            .name("filter3")
            .build();

        FilterInfos filter4 = FilterInfos.builder()
            .id(FILTER_ID_4)
            .name("filter4")
            .build();

        FilterInfos filter5 = FilterInfos.builder()
            .id(FILTER_ID_5)
            .name("filter5")
            .build();

        ScalingVariationInfos variation1 = ScalingVariationInfos.builder()
            .variationMode(VariationMode.REGULAR_DISTRIBUTION)
            .reactiveVariationMode(ReactiveVariationMode.CONSTANT_Q)
            .variationValue(50D)
            .filters(List.of(filter2))
            .build();

        ScalingVariationInfos variation2 = ScalingVariationInfos.builder()
            .variationMode(VariationMode.VENTILATION)
            .reactiveVariationMode(ReactiveVariationMode.CONSTANT_Q)
            .variationValue(50D)
            .filters(List.of(filter4))
            .build();

        ScalingVariationInfos variation3 = ScalingVariationInfos.builder()
            .variationMode(VariationMode.PROPORTIONAL)
            .reactiveVariationMode(ReactiveVariationMode.CONSTANT_Q)
            .variationValue(50D)
            .filters(List.of(filter1, filter5))
            .build();

        ScalingVariationInfos variation4 = ScalingVariationInfos.builder()
            .variationMode(VariationMode.PROPORTIONAL)
            .reactiveVariationMode(ReactiveVariationMode.CONSTANT_Q)
            .variationValue(100D)
            .filters(List.of(filter3))
            .build();

        ScalingVariationInfos variation5 = ScalingVariationInfos.builder()
            .variationMode(VariationMode.REGULAR_DISTRIBUTION)
            .reactiveVariationMode(ReactiveVariationMode.TAN_PHI_FIXED)
            .variationValue(50D)
            .filters(List.of(filter3))
            .build();

        return LoadScalingInfos.builder()
            .stashed(false)
            .date(Instant.now().truncatedTo(ChronoUnit.MICROS))
            .variationType(VariationType.DELTA_P)
            .variations(List.of(variation1, variation2, variation3, variation4, variation5))
            .build();
    }

    public static OperatingStatusModificationInfos buildOperatingStatusModificationEnergiseSideOneLine() {
        return OperatingStatusModificationInfos.builder()
                .stashed(false)
                .equipmentId(OPERATING_STATUS_LINE_ID)
                .energizedVoltageLevelId("vl1")
                .action(OperatingStatusModificationInfos.ActionType.ENERGISE_END_ONE).build();
    }

    public static OperatingStatusModificationInfos buildOperatingStatusModificationEnergiseSideTwoLine() {
        return OperatingStatusModificationInfos.builder()
                .stashed(false)
                .equipmentId(OPERATING_STATUS_LINE_ID)
                .energizedVoltageLevelId("vl2")
                .action(OperatingStatusModificationInfos.ActionType.ENERGISE_END_TWO).build();
    }

    public static OperatingStatusModificationInfos buildOperatingStatusModificationLockoutHvdcLine() {
        return OperatingStatusModificationInfos.builder()
                .stashed(false)
                .equipmentId(OPERATING_STATUS_HVDC_LINE_ID)
                .energizedVoltageLevelId("energizedVoltageLevelId")
                .action(OperatingStatusModificationInfos.ActionType.LOCKOUT).build();
    }

    public static OperatingStatusModificationInfos buildOperatingStatusModificationLockoutLine() {
        return OperatingStatusModificationInfos.builder()
                .stashed(false)
                .equipmentId(OPERATING_STATUS_LINE_ID)
                .energizedVoltageLevelId("energizedVoltageLevelId")
                .action(OperatingStatusModificationInfos.ActionType.LOCKOUT).build();
    }

    public static OperatingStatusModificationInfos buildOperatingStatusModificationSwitchOnLine() {
        return OperatingStatusModificationInfos.builder()
                .stashed(false)
                .equipmentId(OPERATING_STATUS_LINE_ID)
                .energizedVoltageLevelId("energizedVoltageLevelId")
                .action(OperatingStatusModificationInfos.ActionType.SWITCH_ON).build();
    }

    public static OperatingStatusModificationInfos buildOperatingStatusModificationTrip2WTransformer() {
        return OperatingStatusModificationInfos.builder()
                .stashed(false)
                .equipmentId(OPERATING_STATUS_BRANCH_ID)
                .energizedVoltageLevelId("energizedVoltageLevelId")
                .action(OperatingStatusModificationInfos.ActionType.TRIP).build();
    }

    public static OperatingStatusModificationInfos buildOperatingStatusModificationTripBusBar() {
        return OperatingStatusModificationInfos.builder()
                .stashed(false)
                .equipmentId(OPERATING_STATUS_BUSBAR_ID)
                .action(OperatingStatusModificationInfos.ActionType.TRIP).build();
    }

    public static OperatingStatusModificationInfos buildOperatingStatusModificationTripHvdcLine() {
        return OperatingStatusModificationInfos.builder()
                .stashed(false)
                .equipmentId(OPERATING_STATUS_HVDC_LINE_ID)
                .energizedVoltageLevelId("energizedVoltageLevelId")
                .action(OperatingStatusModificationInfos.ActionType.TRIP).build();
    }

    public static OperatingStatusModificationInfos buildOperatingStatusModificationTripLine() {
        return OperatingStatusModificationInfos.builder()
                .stashed(false)
                .equipmentId(OPERATING_STATUS_LINE_ID)
                .energizedVoltageLevelId("energizedVoltageLevelId")
                .action(OperatingStatusModificationInfos.ActionType.TRIP).build();
    }

    public static MoveVoltageLevelFeederBaysInfos buildMoveVoltageLevelFeederBays() {
        List<MoveFeederBayInfos> moveFeederBayInfos = new ArrayList<>();
        moveFeederBayInfos.add(MoveFeederBayInfos.builder().equipmentId("v3load")
            .busbarSectionId("3B")
            .connectionSide(null)
            .connectionName("v3loadrename")
            .connectionPosition(4)
            .connectionDirection(ConnectablePosition.Direction.TOP)
            .build());
        moveFeederBayInfos.add(MoveFeederBayInfos.builder()
            .equipmentId("line2")
            .busbarSectionId("3B")
            .connectionSide(ThreeSides.TWO.toString())
            .connectionName("line2NameV3")
            .connectionPosition(10)
            .connectionDirection(ConnectablePosition.Direction.BOTTOM)
            .build());
        return MoveVoltageLevelFeederBaysInfos.builder()
            .voltageLevelId("v3")
            .feederBays(moveFeederBayInfos)
            .build();
    }

    public static FilterInfos filterInfos(UUID id, String name) {
        return FilterInfos.builder().id(id).name(name).build();
    }

    public static GenerationDispatchInfos buildGenerationDispatch() {
        return GenerationDispatchInfos.builder()
                .stashed(false)
                .lossCoefficient(20.)
                .defaultOutageRate(0.)
                // filter 3 only contains generators missing in the test networks: the filter is loaded and serialized
                // by the generic tests (apply, round trip serialization) without changing the dispatch
                .generatorsWithoutOutage(List.of(filterInfos(FILTER_ID_3, "filter3")))
                .generatorsWithFixedSupply(List.of())
                .generatorsFrequencyReserve(List.of())
                .substationsGeneratorsOrdering(List.of())
                .build();
    }

    public static NetworkReductionInfos buildNetworkReduction() {
        return NetworkReductionInfos.builder()
                .filters(List.of(new FilterInfos(FILTER_ID_1, "S3"), new FilterInfos(FILTER_ID_2, "S3 and S4")))
                .build();
    }

}
