/*
  Copyright (c) 2026, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.search;

/**
 * How sure it is that a modification acts on a searched equipment, from the most to the least sure.
 *
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
public enum ModificationMatchType {
    /**
     * The modification names the equipment, itself or through a filter listing its id.
     */
    DIRECT,
    /**
     * The modification acts on equipments of the searched type, selected by a filter on criteria or all of them:
     * whether the searched equipment is one of them depends on the network.
     */
    POTENTIAL,
    /**
     * The content of the modification cannot tell what it acts on.
     */
    NOT_EVALUABLE
}
