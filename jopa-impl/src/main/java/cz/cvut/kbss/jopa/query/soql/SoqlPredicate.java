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

import java.util.List;

/**
 * Syntactic atomic SOQL predicate.
 * <p>
 * Negation is not part of predicates, it is represented by {@link SoqlCondition.Negation}.
 */
sealed interface SoqlPredicate {

    record Comparison(SoqlExpression left, String operator, SoqlExpression right) implements SoqlPredicate {
    }

    record Like(SoqlExpression value, SoqlExpression pattern, boolean negated) implements SoqlPredicate {
    }

    record In(SoqlExpression value, List<SoqlExpression> items, boolean negated) implements SoqlPredicate {
        public In {
            items = List.copyOf(items);
        }
    }

    record MemberOf(SoqlExpression element, SoqlExpression.Path collection) implements SoqlPredicate {
    }

    record BooleanFunction(SoqlExpression.FunctionCall function) implements SoqlPredicate {
    }
}
