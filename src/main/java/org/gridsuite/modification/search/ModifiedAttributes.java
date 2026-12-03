/*
  Copyright (c) 2026, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.search;

import org.gridsuite.modification.dto.AttributeModification;
import org.gridsuite.modification.dto.ModificationInfos;

import java.lang.reflect.Field;
import java.lang.reflect.Modifier;
import java.util.*;
import java.util.concurrent.ConcurrentHashMap;

/**
 * Reads by reflection the attributes an equipment modification changes, and the modifications it holds.
 *
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
public final class ModifiedAttributes {

    private static final String DTO_PACKAGE = ModificationInfos.class.getPackageName();
    private static final int MAX_DEPTH = 3;
    private static final Set<String> EXCLUDED_FIELDS = Set.of("equipmentId");

    private static final Map<Class<?>, List<Field>> FIELDS = new ConcurrentHashMap<>();

    private ModifiedAttributes() {
    }

    public static Set<String> of(Object modification) {
        Set<String> attributes = new LinkedHashSet<>();
        collect(modification, "", 0, attributes);
        return attributes;
    }

    public static List<ModificationInfos> nestedModifications(Object modification) {
        List<ModificationInfos> nested = new ArrayList<>();
        for (Field field : fieldsOf(modification.getClass())) {
            Object value = read(field, modification);
            if (value instanceof ModificationInfos modificationInfos) {
                nested.add(modificationInfos);
            } else if (value instanceof Collection<?> collection) {
                collection.stream().filter(ModificationInfos.class::isInstance).map(ModificationInfos.class::cast).forEach(nested::add);
            }
        }
        return nested;
    }

    private static void collect(Object object, String prefix, int depth, Set<String> attributes) {
        for (Field field : fieldsOf(object.getClass())) {
            Object value = read(field, object);
            String name = prefix + field.getName();
            if (value == null || EXCLUDED_FIELDS.contains(field.getName()) || value instanceof ModificationInfos) {
                continue;
            }
            if (value instanceof AttributeModification<?> attributeModification) {
                if (attributeModification.getOp() != null || attributeModification.getValue() != null) {
                    attributes.add(name);
                }
            } else if (value instanceof Collection<?> collection) {
                if (!collection.isEmpty() && !(collection.iterator().next() instanceof ModificationInfos)) {
                    attributes.add(name);
                }
            } else if (depth < MAX_DEPTH && value.getClass().getPackageName().startsWith(DTO_PACKAGE) && !value.getClass().isEnum()) {
                collect(value, name + ".", depth + 1, attributes);
            }
        }
    }

    private static Object read(Field field, Object object) {
        try {
            return field.get(object);
        } catch (IllegalAccessException e) {
            throw new IllegalStateException("Cannot read the field " + field.getName() + " of " + object.getClass().getSimpleName(), e);
        }
    }

    private static List<Field> fieldsOf(Class<?> type) {
        return FIELDS.computeIfAbsent(type, ModifiedAttributes::readFields);
    }

    private static List<Field> readFields(Class<?> type) {
        List<Field> fields = new ArrayList<>();
        for (Class<?> current = type; current != null && current != ModificationInfos.class && current != Object.class; current = current.getSuperclass()) {
            for (Field field : current.getDeclaredFields()) {
                if (!Modifier.isStatic(field.getModifiers()) && !field.isSynthetic()) {
                    field.setAccessible(true);
                    fields.add(field);
                }
            }
        }
        return List.copyOf(fields);
    }
}
