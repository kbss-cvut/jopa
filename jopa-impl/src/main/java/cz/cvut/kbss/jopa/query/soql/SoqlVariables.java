/*
 * JOPA
 * Copyright (C) 2026 Czech Technical University in Prague
 *
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Lesser General Public
 * License as published by the Free Software Foundation; either
 * version 3.0 of the License, or (at your option) any later version.
 *
 * This library is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
 * Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public
 * License along with this library.
 */
package cz.cvut.kbss.jopa.query.soql;

import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.stream.Collectors;

/**
 * Allocates SPARQL variable names for a single query translation.
 */
final class SoqlVariables {

    private final String root;
    private final String rootAlias;
    private final Map<String, Integer> generated = new HashMap<>();

    /**
     * @param root      SPARQL variable representing the root entity
     * @param rootAlias SOQL identification variable of the root entity
     */
    SoqlVariables(String root, String rootAlias) {
        this.root = root;
        this.rootAlias = rootAlias;
    }

    String root() {
        return root;
    }

    /**
     * Variable representing the entity declared by the specified identification variable.
     */
    String alias(String alias) {
        return alias.equals(rootAlias) ? root : "?" + alias;
    }

    /**
     * Variable representing the value of an attribute navigated through on the way to another attribute.
     */
    static String intermediate(String attribute) {
        return "?" + attribute;
    }

    /**
     * Variable representing a path value constrained by a filter or a function, e.g., {@code ?pPhoneNumber} for
     * {@code p.phone.number}.
     */
    String filter(String alias, List<String> attributes) {
        return attributes.isEmpty() ? alias(alias) : "?" + alias + capitalized(attributes);
    }

    /**
     * Variable representing a selected path value, e.g., {@code ?phoneNumber} for {@code p.phone.number}.
     */
    String value(String alias, List<String> attributes) {
        return attributes.isEmpty() ? alias(alias) :
               "?" + attributes.getFirst() + capitalized(attributes.subList(1, attributes.size()));
    }

    static String parameter(String name) {
        return "?" + name;
    }

    /**
     * Returns the specified variable name if it has not been generated yet, otherwise appends a unique suffix.
     */
    String unique(String base) {
        final int previous = generated.merge(base, 1, Integer::sum) - 1;
        return previous == 0 ? base : base + "_" + previous;
    }

    private static String capitalized(List<String> attributes) {
        return attributes.stream()
                         .map(a -> a.substring(0, 1).toUpperCase(Locale.ROOT) + a.substring(1))
                         .collect(Collectors.joining());
    }
}
