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

import cz.cvut.kbss.jopa.query.QueryType;

import java.util.List;
import java.util.Set;

/**
 * SOQL query resolved against the metamodel, with all SPARQL variables allocated.
 *
 * @param requiredPatterns      Patterns which have to match regardless of the condition (root type, projection, joins,
 *                              grouping and ordering)
 * @param grouping              GROUP BY terms
 * @param ordering              ORDER BY terms
 * @param likePatternParameters Names of parameters used as LIKE patterns
 */
record SoqlQueryModel(QueryType type, SelectProjection projection, String selectedVariable,
                      List<String> defaultGraphs, List<String> namedGraphs, List<String> requiredPatterns,
                      SoqlCondition<Restriction> condition, List<String> grouping, List<String> ordering,
                      Set<String> likePatternParameters) {

    SoqlQueryModel {
        defaultGraphs = List.copyOf(defaultGraphs);
        namedGraphs = List.copyOf(namedGraphs);
        requiredPatterns = List.copyOf(requiredPatterns);
        grouping = List.copyOf(grouping);
        ordering = List.copyOf(ordering);
        likePatternParameters = Set.copyOf(likePatternParameters);
    }

    /**
     * Translation of an atomic predicate.
     *
     * @param patterns Graph patterns binding the variables used by the predicate
     * @param filters  Filter expressions restricting the bound values
     */
    record Restriction(List<String> patterns, List<String> filters) {
        Restriction {
            patterns = List.copyOf(patterns);
            filters = List.copyOf(filters);
        }
    }
}
