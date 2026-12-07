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
package cz.cvut.kbss.jopa.query.criteria;

import cz.cvut.kbss.jopa.model.query.criteria.Predicate;
import cz.cvut.kbss.jopa.query.soql.SoqlConstants;

import java.util.Objects;

/**
 * Restricts the nested pattern to the specified named graph.
 * <p>
 * Corresponds to the SOQL (SPARQL) {@code GRAPH} keyword.
 */
public class GraphPredicateImpl extends AbstractGroupPatternPredicate {

    /**
     * Graph IRI or parameter expression.
     */
    private final Object graph;

    public GraphPredicateImpl(Object graph, Predicate pattern, CriteriaBuilderImpl cb) {
        super(pattern, cb);
        this.graph = Objects.requireNonNull(graph);
    }

    /**
     * Gets the graph reference.
     *
     * @return Graph IRI or parameter expression representing it
     */
    public Object getGraph() {
        return graph;
    }

    @Override
    protected void appendHeader(StringBuilder query, CriteriaParameterFiller parameterFiller) {
        query.append(SoqlConstants.GRAPH).append(' ');
        appendIriReference(graph, query, parameterFiller);
    }
}
