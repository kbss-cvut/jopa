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
import java.util.Objects;
import java.util.function.Function;
import java.util.stream.Stream;

/**
 * Boolean structure of a query condition.
 * <p>
 * Groups are normalized on construction, i.e., a conjunction never directly contains another conjunction and a
 * disjunction never directly contains another disjunction.
 *
 * @param <P> Type of the atomic predicates
 */
sealed interface SoqlCondition<P> {

    record Predicate<P>(P value) implements SoqlCondition<P> {
        public Predicate {
            Objects.requireNonNull(value);
        }
    }

    record Conjunction<P>(List<SoqlCondition<P>> children) implements SoqlCondition<P> {
        public Conjunction {
            children = children.stream()
                               .flatMap(c -> c instanceof Conjunction<P>(var nested) ? nested.stream() : Stream.of(c))
                               .toList();
        }
    }

    record Disjunction<P>(List<SoqlCondition<P>> children) implements SoqlCondition<P> {
        public Disjunction {
            children = children.stream()
                               .flatMap(c -> c instanceof Disjunction<P>(var nested) ? nested.stream() : Stream.of(c))
                               .toList();
        }
    }

    record Negation<P>(SoqlCondition<P> child) implements SoqlCondition<P> {
        public Negation {
            Objects.requireNonNull(child);
        }
    }

    /**
     * A condition whose body is matched against a specific RDF graph.
     *
     * @param target SPARQL graph term, i.e., an IRI or a variable
     * @param body   Condition matched within the graph
     */
    record Graph<P>(String target, SoqlCondition<P> body) implements SoqlCondition<P> {
        public Graph {
            Objects.requireNonNull(target);
            Objects.requireNonNull(body);
        }
    }

    record Optional<P>(SoqlCondition<P> body) implements SoqlCondition<P> {
        public Optional {
            Objects.requireNonNull(body);
        }
    }

    record Service<P>(String target, boolean silent, SoqlCondition<P> body) implements SoqlCondition<P> {
        public Service {
            Objects.requireNonNull(target);
            Objects.requireNonNull(body);
        }
    }

    static <P> SoqlCondition<P> predicate(P value) {
        return new Predicate<>(value);
    }

    /**
     * Condition which is always satisfied.
     */
    static <P> SoqlCondition<P> empty() {
        return new Conjunction<>(List.of());
    }

    static <P> SoqlCondition<P> and(List<SoqlCondition<P>> children) {
        final Conjunction<P> conjunction = new Conjunction<>(children);
        return conjunction.children().size() == 1 ? conjunction.children().getFirst() : conjunction;
    }

    static <P> SoqlCondition<P> or(List<SoqlCondition<P>> children) {
        if (children.stream().anyMatch(SoqlCondition::isEmpty)) {
            return empty();
        }
        final Disjunction<P> disjunction = new Disjunction<>(children);
        return disjunction.children().size() == 1 ? disjunction.children().getFirst() : disjunction;
    }

    static <P> SoqlCondition<P> not(SoqlCondition<P> child) {
        return child.isEmpty() ? child : new Negation<>(child);
    }

    default boolean isEmpty() {
        return this instanceof Conjunction<P>(var children) && children.isEmpty();
    }

    /**
     * Replaces atomic predicates of this condition, preserving its structure.
     *
     * @param mapper Maps a predicate to a condition, which may be empty
     * @return New condition
     */
    default <Q> SoqlCondition<Q> map(Function<? super P, SoqlCondition<Q>> mapper) {
        return switch (this) {
            case Predicate<P>(var value) -> mapper.apply(value);
            case Conjunction<P>(var children) -> and(children.stream().map(c -> c.map(mapper)).toList());
            case Disjunction<P>(var children) -> or(children.stream().map(c -> c.map(mapper)).toList());
            case Negation<P>(var child) -> not(child.map(mapper));
            case Graph<P>(var target, var body) -> new Graph<>(target, body.map(mapper));
            case Optional<P>(var body) -> new Optional<>(body.map(mapper));
            case Service<P>(var target, var silent, var body) -> new Service<>(target, silent, body.map(mapper));
        };
    }

    /**
     * Atomic predicates of this condition, in the order of their occurrence.
     */
    default Stream<P> predicates() {
        return switch (this) {
            case Predicate<P>(var value) -> Stream.of(value);
            case Conjunction<P>(var children) -> children.stream().flatMap(SoqlCondition::predicates);
            case Disjunction<P>(var children) -> children.stream().flatMap(SoqlCondition::predicates);
            case Negation<P>(var child) -> child.predicates();
            case Graph<P>(var ignored, var body) -> body.predicates();
            case Optional<P>(var body) -> body.predicates();
            case Service<P>(var ignored, var silent, var body) -> body.predicates();
        };
    }
}
