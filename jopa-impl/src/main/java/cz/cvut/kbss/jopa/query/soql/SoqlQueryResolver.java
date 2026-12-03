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

import cz.cvut.kbss.jopa.exception.SoqlException;
import cz.cvut.kbss.jopa.model.MetamodelImpl;
import cz.cvut.kbss.jopa.model.metamodel.Attribute;
import cz.cvut.kbss.jopa.model.metamodel.EntityType;
import cz.cvut.kbss.jopa.model.metamodel.FieldSpecification;
import cz.cvut.kbss.jopa.model.metamodel.PluralAttribute;
import cz.cvut.kbss.jopa.model.metamodel.SingularAttribute;
import cz.cvut.kbss.jopa.model.metamodel.Type;
import cz.cvut.kbss.jopa.query.soql.SoqlExpression.Path;
import cz.cvut.kbss.jopa.query.soql.SoqlQueryModel.Restriction;
import cz.cvut.kbss.jopa.query.sparql.SparqlConstants;
import cz.cvut.kbss.jopa.utils.IdentifierTransformer;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
import java.util.function.Function;
import java.util.stream.Collectors;
import java.util.stream.Stream;

/**
 * Resolves a {@link SoqlQuery} against the metamodel and translates its parts to SPARQL fragments.
 * <p>
 * Resolution runs in two phases: identification variables (root entity and joins) are declared first, then all paths
 * are resolved against them. Instances are single-use.
 */
final class SoqlQueryResolver {

    private static final String DEFAULT_ROOT_VARIABLE = "?x";

    private final Map<String, EntityType<?>> entityTypes;

    private final Map<String, EntityType<?>> aliases = new HashMap<>();

    /**
     * Variables bound to paths in the query, keyed by path. Later occurrences override earlier ones.
     */
    private final Map<List<String>, String> boundPaths = new HashMap<>();

    private final Set<String> requiredPatterns = new LinkedHashSet<>();

    private final Set<String> likePatternParameters = new HashSet<>();

    private String rootAlias;

    private SoqlVariables variables;

    SoqlQueryResolver(MetamodelImpl metamodel) {
        this.entityTypes = metamodel.getEntities().stream()
                                    .collect(Collectors.toMap(EntityType::getName, Function.identity(), (a, b) -> a));
    }

    SoqlQueryModel resolve(SoqlQuery query) {
        final EntityType<?> rootType = entityTypes.get(query.entityName());
        if (rootType == null) {
            throw new SoqlException("Unknown entity type '" + query.entityName() + "'.");
        }
        this.rootAlias = query.rootAlias();
        aliases.put(rootAlias, rootType);
        final List<ResolvedPath> joins = query.joins().stream().map(this::declareJoin).toList();

        this.variables = new SoqlVariables(rootVariable(query), rootAlias);
        requiredPatterns.add(variables.root() + " " + SoqlConstants.RDF_TYPE + " " +
                IdentifierTransformer.stringifyIri(rootType.getIRI().toString()) + " . ");
        String selectedVariable = variables.root();
        for (int i = 0; i < query.selection().size(); i++) {
            final String variable = requireValue(resolve(query.selection().get(i)));
            if (i == 0) {
                selectedVariable = variable;
            }
        }
        for (int i = 0; i < joins.size(); i++) {
            final ResolvedPath join = joins.get(i);
            final String variable = variables.alias(query.joins().get(i).alias());
            requiredPatterns.addAll(patterns(join, variable));
            boundPaths.put(join.key(), variable);
        }
        final SoqlCondition<Restriction> condition = query.where().map(this::restriction);
        final List<String> grouping = query.grouping().stream().map(p -> boundVariable(resolve(p))).toList();
        final List<String> ordering = query.ordering().stream().map(this::orderingTerm).toList();
        return new SoqlQueryModel(query.type(), query.projection(), selectedVariable, query.defaultGraphs(),
                query.namedGraphs(), List.copyOf(requiredPatterns), condition, grouping, ordering,
                likePatternParameters);
    }

    private ResolvedPath declareJoin(SoqlQuery.Join join) {
        final ResolvedPath path = resolve(join.path());
        if (path.attributes().isEmpty() || path.target() == null) {
            throw new SoqlException("Join path '" + join.path() + "' does not reference an entity.");
        }
        aliases.put(join.alias(), path.target());
        return path;
    }

    /**
     * Root entity variable. A comparison of the root identifier with a parameter binds the root variable to the
     * parameter.
     */
    private String rootVariable(SoqlQuery query) {
        return query.where().predicates()
                    .flatMap(p -> rootBinding(p).stream())
                    .reduce((first, second) -> second)
                    .map(SoqlVariables::parameter)
                    .orElse(DEFAULT_ROOT_VARIABLE);
    }

    private Optional<String> rootBinding(SoqlPredicate predicate) {
        if (predicate instanceof SoqlPredicate.Comparison(Path path, String operator, SoqlExpression.Parameter parameter)
                && "=".equals(operator) && path.root().equals(rootAlias) && resolve(path).attributes().isEmpty()) {
            return Optional.of(parameter.name());
        }
        return Optional.empty();
    }

    private SoqlCondition<Restriction> restriction(SoqlPredicate predicate) {
        if (rootBinding(predicate).isPresent()) {
            return SoqlCondition.empty();
        }
        final List<String> patterns = new ArrayList<>();
        final List<String> filters = new ArrayList<>();
        switch (predicate) {
            case SoqlPredicate.Comparison(Path path, String operator, SoqlExpression.Parameter parameter)
                    when "=".equals(operator) && bindsByEquality(path) ->
                    patterns.addAll(bind(resolve(path), SoqlVariables.parameter(parameter.name())));
            case SoqlPredicate.Comparison(var left, var operator, var right) ->
                    filters.add(render(left, patterns) + " " + ("<>".equals(operator) ? "!=" : operator) + " " +
                            render(right, patterns));
            case SoqlPredicate.Like(var value, var pattern, var negated) -> {
                if (pattern instanceof SoqlExpression.Parameter(var name)) {
                    likePatternParameters.add(name);
                }
                final LikeOperator like = negated ? LikeOperator.notLike() : LikeOperator.like();
                filters.add(like.toFilterExpression(render(value, patterns), render(pattern, patterns)));
            }
            case SoqlPredicate.In(var value, var items, var negated) -> filters.add(
                    render(value, patterns) + (negated ? " " + SoqlConstants.NOT : "") + " " + SoqlConstants.IN +
                            " (" + items.stream().map(i -> render(i, patterns)).collect(Collectors.joining(", ")) +
                            ")");
            case SoqlPredicate.MemberOf(var element, var collection) -> {
                final String elementValue = render(element, patterns);
                patterns.addAll(bind(resolve(collection), elementValue));
            }
            case SoqlPredicate.BooleanFunction(var function) -> filters.add(render(function, patterns));
        }
        return SoqlCondition.predicate(new Restriction(patterns, filters));
    }

    /**
     * Whether equality of the path with a parameter can be expressed by binding the parameter directly in a triple
     * pattern.
     */
    private boolean bindsByEquality(Path path) {
        return !isBareWord(path) && !resolve(path).attributes().isEmpty();
    }

    private List<String> bind(ResolvedPath path, String variable) {
        boundPaths.put(path.key(), variable);
        return patterns(path, variable);
    }

    /**
     * Renders the specified expression for use in a filter, adding patterns binding the referenced paths.
     */
    private String render(SoqlExpression expression, List<String> patterns) {
        return switch (expression) {
            case Path path when isBareWord(path) -> path.root();
            case Path path -> {
                final ResolvedPath resolved = resolve(path);
                final String variable = variables.filter(resolved.alias(), resolved.attributeNames());
                patterns.addAll(bind(resolved, variable));
                yield variable;
            }
            case SoqlExpression.Parameter(var name) -> SoqlVariables.parameter(name);
            case SoqlExpression.Literal(var text) -> text;
            case SoqlExpression.FunctionCall(var name, var arguments) ->
                    SoqlFunctionTranslator.getSparqlFunction(name) + "(" +
                            arguments.stream().map(a -> render(a, patterns)).collect(Collectors.joining(", ")) + ")";
            case SoqlExpression.Binary(var left, var operator, var right) ->
                    "(" + render(left, patterns) + " " + operator + " " + render(right, patterns) + ")";
            case SoqlExpression.Unary(var operator, var operand) -> operator + render(operand, patterns);
        };
    }

    /**
     * Variable already bound to the specified path or a new variable bound by a required pattern.
     */
    private String boundVariable(ResolvedPath path) {
        if (path.attributes().isEmpty()) {
            return variables.alias(path.alias());
        }
        final String bound = boundPaths.get(path.key());
        return bound != null ? bound : requireValue(path);
    }

    private String requireValue(ResolvedPath path) {
        final String variable = variables.value(path.alias(), path.attributeNames());
        requiredPatterns.addAll(bind(path, variable));
        return variable;
    }

    private String orderingTerm(SoqlQuery.Ordering ordering) {
        final ResolvedPath path = resolve(ordering.path());
        final String variable = boundVariable(path);
        if (path.attributes().isEmpty() && !ordering.descending()) {
            return variable;
        }
        return (ordering.descending() ? SoqlConstants.DESC : SoqlConstants.ASC) + "(" + variable + ")";
    }

    private List<String> patterns(ResolvedPath path, String terminalVariable) {
        final List<String> result = new ArrayList<>();
        String subject = variables.alias(path.alias());
        for (int i = 0; i < path.attributes().size(); i++) {
            final ResolvedAttribute attribute = path.attributes().get(i);
            final String object = i == path.attributes().size() - 1 ? terminalVariable :
                                  SoqlVariables.intermediate(attribute.name());
            result.addAll(TriplePatternEnhancer.create(attribute.attribute())
                                               .getTriplePatterns(subject, attribute.iri(), object, variables));
            subject = object;
        }
        return result;
    }

    /**
     * Whether the path is a bare word that is not a declared identification variable, e.g., an enum constant used as a
     * literal value.
     */
    private boolean isBareWord(Path path) {
        return path.attributes().isEmpty() && !aliases.containsKey(path.root());
    }

    private ResolvedPath resolve(Path path) {
        EntityType<?> type = aliases.get(path.root());
        if (type == null) {
            throw new SoqlException("Unknown identification variable '" + path.root() + "'.");
        }
        final List<ResolvedAttribute> attributes = new ArrayList<>();
        boolean identifier = false;
        for (String name : path.attributes()) {
            if (identifier || type == null) {
                throw new SoqlException("Unable to navigate through path '" + String.join(".", path.root(),
                        String.join(".", path.attributes())) + "'.");
            }
            if (type.getIdentifier().getName().equals(name)) {
                identifier = true;
            } else if (type.getTypes() != null && type.getTypes().getName().equals(name)) {
                attributes.add(new ResolvedAttribute(name, type.getTypes(), SparqlConstants.RDF_TYPE_SHORTCUT));
                type = null;
            } else {
                final Attribute<?, ?> attribute = attribute(type, name);
                attributes.add(new ResolvedAttribute(name, attribute,
                        IdentifierTransformer.stringifyIri(attribute.getIRI().toString())));
                final Type<?> valueType = attribute.isCollection() ?
                                          ((PluralAttribute<?, ?, ?>) attribute).getElementType() :
                                          ((SingularAttribute<?, ?>) attribute).getType();
                type = valueType.getPersistenceType() == Type.PersistenceType.ENTITY ? (EntityType<?>) valueType : null;
            }
        }
        return new ResolvedPath(path.root(), attributes, identifier ? null : type);
    }

    private static Attribute<?, ?> attribute(EntityType<?> type, String name) {
        try {
            return type.getAttribute(name);
        } catch (IllegalArgumentException e) {
            throw new SoqlException(
                    "No matching attribute with name '" + name + "' found on entity type '" + type.getName() + "'.");
        }
    }

    private record ResolvedAttribute(String name, FieldSpecification<?, ?> attribute, String iri) {
    }

    /**
     * Path with an identifier suffix removed, i.e., {@code p.phone.uri} resolves to the entity {@code p.phone}.
     *
     * @param target Entity type the path ends at, {@code null} if it ends at a non-entity attribute or an identifier
     */
    private record ResolvedPath(String alias, List<ResolvedAttribute> attributes, EntityType<?> target) {

        List<String> attributeNames() {
            return attributes.stream().map(ResolvedAttribute::name).toList();
        }

        List<String> key() {
            return Stream.concat(Stream.of(alias), attributeNames().stream()).toList();
        }
    }
}
