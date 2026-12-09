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
import cz.cvut.kbss.jopa.query.soql.SoqlQueryModel.Restriction;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Set;
import java.util.stream.Collectors;

/**
 * Renders a resolved {@link SoqlQueryModel} as a SPARQL query string.
 */
final class SoqlSparqlTranslator {

    private final SoqlQueryModel query;

    SoqlSparqlTranslator(SoqlQueryModel query) {
        this.query = query;
    }

    String translate() {
        final StringBuilder result = new StringBuilder(query.type().getKeyword());
        if (query.type() == QueryType.SELECT) {
            appendProjection(result);
        }
        query.defaultGraphs().forEach(iri -> result.append(" FROM ").append(iri));
        query.namedGraphs().forEach(iri -> result.append(" FROM NAMED ").append(iri));
        result.append(" WHERE { ").append(String.join("", query.requiredPatterns()))
              .append(renderGroup(query.condition(), new HashSet<>(query.requiredPatterns()), false))
              .append('}');
        appendModifier(result, " GROUP BY", query.grouping());
        appendModifier(result, " ORDER BY", query.ordering());
        return result.toString();
    }

    private void appendProjection(StringBuilder result) {
        final SelectProjection projection = query.projection();
        if (projection.distinct()) {
            result.append(" DISTINCT");
        }
        if (projection.aggregateFunction() == null) {
            result.append(' ').append(query.selectedVariable());
            return;
        }
        final AggregateFunction aggregate = projection.aggregateFunction();
        result.append(" (").append(aggregate.soqlName()).append('(');
        if (projection.aggregateDistinct()) {
            result.append("DISTINCT ");
        }
        result.append(query.selectedVariable()).append(") AS ").append(aggregate.resultVariable()).append(')');
    }

    private static void appendModifier(StringBuilder result, String keyword, List<String> terms) {
        if (!terms.isEmpty()) {
            result.append(keyword);
            terms.forEach(term -> result.append(' ').append(term).append(' '));
        }
    }

    /**
     * Renders the content of a group graph pattern.
     *
     * @param condition   Condition to render
     * @param inherited   Patterns already bound by enclosing groups, they are not repeated
     * @param unionBranch Whether the group is a branch of a UNION
     */
    private String renderGroup(SoqlCondition<Restriction> condition, Set<String> inherited, boolean unionBranch) {
        final List<SoqlCondition<Restriction>> members =
                condition instanceof SoqlCondition.Conjunction<Restriction>(var children) ? children : List.of(condition);
        final StringBuilder body = new StringBuilder();
        final Set<String> local = new LinkedHashSet<>();
        final List<String> filters = new ArrayList<>();
        final Set<String> disjunctiveFilters = new HashSet<>();
        final StringBuilder negations = new StringBuilder();
        boolean hasNestedGroups = false;
        boolean hasOptional = false;
        for (SoqlCondition<Restriction> member : members) {
            switch (member) {
                case SoqlCondition.Predicate<Restriction>(var restriction) -> {
                    for (String pattern : restriction.patterns()) {
                        if (!inherited.contains(pattern) && local.add(pattern)) {
                            body.append(pattern);
                        }
                    }
                    filters.addAll(restriction.filters());
                }
                case SoqlCondition.Disjunction<Restriction>(var branches) -> {
                    final Set<String> visible = new HashSet<>(inherited);
                    visible.addAll(local);
                    final FoldedDisjunction folded = foldFilters(branches, visible);
                    if (folded != null) {
                        folded.patterns().stream().filter(local::add).forEach(body::append);
                        filters.add(folded.expression());
                        disjunctiveFilters.add(folded.expression());
                    } else {
                        body.append(branches.stream().map(b -> "{ " + renderGroup(b, visible, true) + "} ")
                                            .collect(Collectors.joining("UNION ")));
                        hasNestedGroups = true;
                    }
                }
                case SoqlCondition.Negation<Restriction>(var negated) ->
                        negations.append("FILTER NOT EXISTS { ").append(renderGroup(negated, Set.of(), false))
                                 .append("} ");
                case SoqlCondition.Graph<Restriction>(var target, var scope) -> {
                    body.append("GRAPH ").append(target).append(" { ").append(renderGroup(scope, Set.of(), false))
                        .append("} ");
                    hasNestedGroups = true;
                }
                case SoqlCondition.Service<Restriction>(var target, var silent, var scope) -> {
                    body.append("SERVICE ").append(silent ? "SILENT " : "").append(target).append(" { ")
                        .append(renderGroup(scope, Set.of(), false)).append("} ");
                    hasNestedGroups = true;
                }
                case SoqlCondition.Optional<Restriction>(var scope) -> {
                    body.append("OPTIONAL { ").append(renderGroup(scope, Set.of(), false)).append("} ");
                    hasOptional = true;
                }
                case SoqlCondition.Conjunction<Restriction> nested ->
                        throw new IllegalStateException("Unexpected nested conjunction " + nested);
            }
        }
        // A UNION branch is evaluated independently, so filters need the root entity to be bound in the branch itself
        final boolean needsBinding = unionBranch && local.isEmpty() && !hasNestedGroups &&
                (hasOptional || !filters.isEmpty() || !negations.isEmpty());
        return (needsBinding ? String.join("", query.requiredPatterns()) : "") + body +
                renderFilter(filters, disjunctiveFilters) + negations;
    }

    private static String renderFilter(List<String> filters, Set<String> disjunctiveFilters) {
        if (filters.isEmpty()) {
            return "";
        }
        // && binds tighter than ||, so disjunctions combined with other filters must be parenthesized
        final String expression = filters.size() == 1 ? filters.getFirst() :
                                  filters.stream().map(f -> disjunctiveFilters.contains(f) ? "(" + f + ")" : f)
                                         .collect(Collectors.joining(" && "));
        return "FILTER (" + expression + ") ";
    }

    private record FoldedDisjunction(Set<String> patterns, String expression) {}

    /**
     * Attempts to express a disjunction as a single filter over shared graph patterns.
     * <p>
     * This is possible only when every branch is a predicate or a conjunction of predicates, every branch has at least
     * one filter and all branches require the same graph patterns (apart from those already bound by enclosing
     * groups).
     *
     * @param branches Disjunction branches
     * @param visible  Patterns already bound by enclosing groups
     * @return Folded disjunction or {@code null} if the branches have to be rendered as a UNION
     */
    private static FoldedDisjunction foldFilters(List<SoqlCondition<Restriction>> branches, Set<String> visible) {
        Set<String> shared = null;
        final List<String> alternatives = new ArrayList<>();
        for (SoqlCondition<Restriction> branch : branches) {
            final List<Restriction> restrictions = plainRestrictions(branch);
            if (restrictions == null) {
                return null;
            }
            final Set<String> patterns = new LinkedHashSet<>();
            final List<String> filters = new ArrayList<>();
            restrictions.forEach(r -> {
                patterns.addAll(r.patterns());
                filters.addAll(r.filters());
            });
            // A branch without patterns relies on the root binding added to UNION branches
            if (patterns.isEmpty() || filters.isEmpty()) {
                return null;
            }
            patterns.removeAll(visible);
            if (shared != null && !shared.equals(patterns)) {
                return null;
            }
            shared = patterns;
            alternatives.add(filters.size() == 1 ? filters.getFirst() : "(" + String.join(" && ", filters) + ")");
        }
        return new FoldedDisjunction(shared, String.join(" || ", alternatives));
    }

    private static List<Restriction> plainRestrictions(SoqlCondition<Restriction> condition) {
        return switch (condition) {
            case SoqlCondition.Predicate<Restriction>(var restriction) -> List.of(restriction);
            case SoqlCondition.Conjunction<Restriction>(var children) -> {
                final List<Restriction> result = new ArrayList<>(children.size());
                for (SoqlCondition<Restriction> child : children) {
                    if (!(child instanceof SoqlCondition.Predicate<Restriction>(var restriction))) {
                        yield null;
                    }
                    result.add(restriction);
                }
                yield result;
            }
            default -> null;
        };
    }
}
