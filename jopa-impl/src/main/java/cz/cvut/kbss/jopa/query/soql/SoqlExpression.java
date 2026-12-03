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
 * Syntactic SOQL value expression.
 */
sealed interface SoqlExpression {

    /**
     * Attribute path starting at an identification variable, e.g., {@code p.phone.number}.
     *
     * @param root       Identification variable (or a bare word if it is not a declared variable)
     * @param attributes Names of the navigated attributes, possibly empty
     */
    record Path(String root, List<String> attributes) implements SoqlExpression {
        public Path {
            attributes = List.copyOf(attributes);
        }
    }

    /**
     * Named input parameter, e.g., {@code :name}.
     *
     * @param name Parameter name without the prefix
     */
    record Parameter(String name) implements SoqlExpression {
    }

    /**
     * Literal copied verbatim into the SPARQL query.
     */
    record Literal(String text) implements SoqlExpression {
    }

    record FunctionCall(String name, List<SoqlExpression> arguments) implements SoqlExpression {
        public FunctionCall {
            arguments = List.copyOf(arguments);
        }
    }

    record Binary(SoqlExpression left, String operator, SoqlExpression right) implements SoqlExpression {
    }

    record Unary(String operator, SoqlExpression operand) implements SoqlExpression {
    }
}
