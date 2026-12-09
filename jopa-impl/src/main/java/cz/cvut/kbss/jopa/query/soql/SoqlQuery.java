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

/**
 * Syntax tree of a SOQL query, not yet resolved against the metamodel.
 *
 * @param selection     Selected paths, the first one is the projection. Empty for ASK queries
 * @param defaultGraphs Default graph IRIs or SPARQL variables
 * @param namedGraphs   Named graph IRIs or SPARQL variables
 */
record SoqlQuery(QueryType type, SelectProjection projection, List<SoqlExpression.Path> selection,
                 String entityName, String rootAlias, List<Join> joins,
                 List<String> defaultGraphs, List<String> namedGraphs,
                 SoqlCondition<SoqlPredicate> where, List<SoqlExpression.Path> grouping, List<Ordering> ordering) {

    SoqlQuery {
        selection = List.copyOf(selection);
        joins = List.copyOf(joins);
        defaultGraphs = List.copyOf(defaultGraphs);
        namedGraphs = List.copyOf(namedGraphs);
        grouping = List.copyOf(grouping);
        ordering = List.copyOf(ordering);
    }

    record Join(SoqlExpression.Path path, String alias) {
    }

    record Ordering(SoqlExpression.Path path, boolean descending) {
    }
}
