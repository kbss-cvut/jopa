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
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.parallel.Execution;
import org.junit.jupiter.api.parallel.ExecutionMode;

import java.util.List;
import java.util.Set;

import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.equalToCompressingWhiteSpace;

@Execution(ExecutionMode.CONCURRENT)
class SoqlSparqlTranslatorTest {

    private static final String ROOT = "?x a <urn:Person> . ";

    @Test
    void translatesNestedConditionGroupsWithoutFlatteningDisjunctions() {
        final SoqlCondition<Restriction> condition = SoqlCondition.and(List.of(
                triple("?x <urn:first> ?first . "),
                SoqlCondition.or(List.of(triple("?x <urn:second> ?second . "), triple("?x <urn:third> ?third . ")))));
        assertThat(translate(condition), equalToCompressingWhiteSpace(
                "SELECT ?x WHERE { ?x a <urn:Person> . ?x <urn:first> ?first . " +
                        "{ ?x <urn:second> ?second . } UNION { ?x <urn:third> ?third . } }"));
    }

    @Test
    void deduplicatesWithinConjunctionButNotAcrossDisjunctionBranches() {
        final SoqlCondition<Restriction> value = triple("?x <urn:value> ?value . ");
        final SoqlCondition<Restriction> condition = SoqlCondition.or(List.of(SoqlCondition.and(List.of(value, value)), value));
        assertThat(translate(condition), equalToCompressingWhiteSpace("SELECT ?x WHERE { ?x a <urn:Person> . " +
                "{ ?x <urn:value> ?value . } UNION { ?x <urn:value> ?value . } }"));
    }

    @Test
    void bindsNegativeOnlyDisjunctionBranchLocally() {
        final SoqlCondition<Restriction> condition = SoqlCondition.or(List.of(
                SoqlCondition.not(triple("?x <urn:first> ?first . ")),
                triple("?x <urn:second> ?second . ")));
        assertThat(translate(condition), equalToCompressingWhiteSpace("SELECT ?x WHERE { ?x a <urn:Person> . " +
                "{ ?x a <urn:Person> . FILTER NOT EXISTS { ?x <urn:first> ?first . } } UNION " +
                "{ ?x <urn:second> ?second . } }"));
    }

    @Test
    void rendersEachNegatedPredicateInIndependentFilterNotExists() {
        final SoqlCondition<Restriction> condition = SoqlCondition.and(List.of(
                SoqlCondition.not(triple("?x <urn:first> ?first . ")),
                SoqlCondition.not(triple("?x <urn:second> ?second . "))));
        assertThat(translate(condition), equalToCompressingWhiteSpace("SELECT ?x WHERE { ?x a <urn:Person> . " +
                "FILTER NOT EXISTS { ?x <urn:first> ?first . } FILTER NOT EXISTS { ?x <urn:second> ?second . } }"));
    }

    private static String translate(SoqlCondition<Restriction> condition) {
        final SoqlQueryModel query = new SoqlQueryModel(QueryType.SELECT, new SelectProjection(null, false, false),
                "?x", List.of(), List.of(), List.of(ROOT), condition, List.of(), List.of(), Set.of());
        return new SoqlSparqlTranslator(query).translate();
    }

    private static SoqlCondition<Restriction> triple(String pattern) {
        return SoqlCondition.predicate(new Restriction(List.of(pattern), List.of()));
    }
}
