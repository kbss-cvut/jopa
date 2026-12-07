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

import cz.cvut.kbss.jopa.model.query.criteria.Expression;
import cz.cvut.kbss.jopa.model.query.criteria.Predicate;
import cz.cvut.kbss.jopa.query.criteria.expressions.ParameterExpressionImpl;
import cz.cvut.kbss.jopa.query.soql.SoqlConstants;

import java.util.List;
import java.util.Objects;

/**
 * Predicate scoping a nested restriction (pattern) using a SOQL keyword, e.g., {@code GRAPH <iri> (restriction)}.
 */
public abstract class AbstractGroupPatternPredicate extends AbstractPredicate {

    protected final AbstractPredicate pattern;

    protected AbstractGroupPatternPredicate(Predicate pattern, CriteriaBuilderImpl cb) {
        super(BooleanOperator.AND, cb);
        this.pattern = (AbstractPredicate) Objects.requireNonNull(pattern);
    }

    /**
     * Gets the nested pattern scoped by this predicate.
     *
     * @return Nested pattern predicate
     */
    public Predicate getPattern() {
        return pattern;
    }

    @Override
    public List<Expression<Boolean>> getExpressions() {
        return List.of(this);
    }

    @Override
    public Predicate not() {
        this.negated = !negated;
        return this;
    }

    @Override
    public void negate() {
        not();
    }

    @Override
    public void setExpressionToQuery(StringBuilder query, CriteriaParameterFiller parameterFiller) {
        if (negated) {
            query.append(SoqlConstants.NOT).append(' ');
        }
        appendHeader(query, parameterFiller);
        query.append(" (");
        pattern.setExpressionToQuery(query, parameterFiller);
        query.append(')');
    }

    /**
     * Appends the header of this group pattern (keyword and possibly its target) to the specified query.
     *
     * @param query           Query being built
     * @param parameterFiller Query parameter registry
     */
    protected abstract void appendHeader(StringBuilder query, CriteriaParameterFiller parameterFiller);

    /**
     * Appends the specified IRI reference to the query.
     * <p>
     * The reference is either a parameter expression, or an IRI value.
     *
     * @param iri             IRI reference to append
     * @param query           Query being built
     * @param parameterFiller Query parameter registry
     */
    protected static void appendIriReference(Object iri, StringBuilder query,
                                             CriteriaParameterFiller parameterFiller) {
        if (iri instanceof ParameterExpressionImpl<?> pe) {
            pe.setExpressionToQuery(query, parameterFiller);
        } else {
            query.append('<').append(iri).append('>');
        }
    }
}
