/**
 * Copyright (c) 2024, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.modifications.byfilter.formula;

import com.powsybl.commons.report.ReportNode;
import com.powsybl.iidm.network.IdentifiableType;
import com.powsybl.iidm.network.Network;
import lombok.Getter;
import org.gridsuite.filter.utils.EquipmentType;
import org.gridsuite.modification.context.FilterLoader;
import org.gridsuite.modification.context.ModificationContext;
import org.gridsuite.modification.dto.ByFormulaModificationInfos;
import org.gridsuite.modification.dto.ModificationInfos;
import org.gridsuite.modification.dto.byfilter.formula.FormulaInfos;
import org.gridsuite.modification.modifications.AbstractModification;
import org.gridsuite.modification.modifications.AbstractNetworkModificationTest;
import org.gridsuite.modification.modifications.byfilter.ByFormulaModification;
import org.gridsuite.modification.report.NetworkModificationReportResourceBundle;
import org.gridsuite.modification.utils.NetworkCreation;
import org.gridsuite.modification.utils.TestUtils;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.MockitoAnnotations;

import java.time.Instant;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.UUID;

import static org.gridsuite.modification.modifications.utils.factories.FactoriesConstants.FILTER1;
import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * @author Seddik Yengui <Seddik.yengui at rte-france.com>
 * @author Ayoub LABIDI <ayoub.labidi at rte-france.com>
 */
abstract class AbstractByFormulaModificationTest extends AbstractNetworkModificationTest {

    protected final ReportNode reportNode = ReportNode.newRootReportNode()
            .withResourceBundles(NetworkModificationReportResourceBundle.BASE_NAME)
            .withMessageTemplate("test")
            .build();

    public abstract Map<UUID, Set<String>> getFilterMapping();

    @Getter
    private final FilterLoader filterLoader = TestUtils.createFilterLoader(getEquipmentType(), getFilterMapping());

    @BeforeEach
    void specificSetUp() {
        MockitoAnnotations.openMocks(this);
        getNetwork().getVariantManager().setWorkingVariant("variant_1");
        createEquipments();
    }

    @Test
    @Override
    public void testApply() throws Exception {
        ModificationInfos modificationInfo = buildModification();
        ModificationContext modificationContext = ModificationContext.builder().filterLoader(this::loadFilters).build();
        AbstractModification modification = modificationInfo.toModification(modificationContext);
        modification.apply(getNetwork(), reportNode);
        assertAfterNetworkModificationApplication();
    }

    @Override
    protected Network createNetwork(UUID networkUuid) {
        return NetworkCreation.create(networkUuid, true);
    }

    @Override
    protected void checkModification() {
    }

    protected void apply(ByFormulaModificationInfos modificationInfos, FilterLoader filterLoader) {
        ModificationContext modificationContext = ModificationContext.builder().filterLoader(filterLoader).build();
        AbstractModification modification = modificationInfos.toModification(modificationContext);
        modification.apply(getNetwork());
    }

    protected abstract void createEquipments();

    protected abstract IdentifiableType getIdentifiableType();

    protected abstract EquipmentType getEquipmentType();

    @Test
    void testApplyWithDuplicateFilters() {
        ModificationInfos modificationInfos = ByFormulaModificationInfos.builder()
                .identifiableType(getIdentifiableType())
                .formulaInfosList(List.of(FormulaInfos.builder().filters(List.of(FILTER1, FILTER1)).build()))
                .stashed(false)
                .date(Instant.now())
                .build();

        ModificationContext modificationContext = ModificationContext.builder().filterLoader(getFilterLoader()).build();
        ByFormulaModification byFormulaModification = (ByFormulaModification) modificationInfos.toModification(modificationContext);
        assertEquals(1, byFormulaModification.getAssignments().get(0).getFilters().size());
    }
}
