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

import cz.cvut.kbss.jopa.environment.OWLClassA;
import cz.cvut.kbss.jopa.environment.OWLClassA_;
import cz.cvut.kbss.jopa.environment.OWLClassC;
import cz.cvut.kbss.jopa.environment.OWLClassD;
import cz.cvut.kbss.jopa.environment.OWLClassD_;
import cz.cvut.kbss.jopa.environment.OWLClassF;
import cz.cvut.kbss.jopa.environment.OWLClassG;
import cz.cvut.kbss.jopa.environment.OWLClassH;
import cz.cvut.kbss.jopa.environment.OWLClassJ;
import cz.cvut.kbss.jopa.environment.OWLClassM;
import cz.cvut.kbss.jopa.environment.OWLClassU;
import cz.cvut.kbss.jopa.environment.Person;
import cz.cvut.kbss.jopa.environment.utils.Generators;
import cz.cvut.kbss.jopa.environment.utils.MetamodelMocks;
import cz.cvut.kbss.jopa.model.CriteriaQueryImpl;
import cz.cvut.kbss.jopa.model.MetamodelImpl;
import cz.cvut.kbss.jopa.model.query.criteria.Join;
import cz.cvut.kbss.jopa.model.query.criteria.ParameterExpression;
import cz.cvut.kbss.jopa.model.query.criteria.Path;
import cz.cvut.kbss.jopa.model.query.criteria.Predicate;
import cz.cvut.kbss.jopa.model.query.criteria.Root;
import cz.cvut.kbss.jopa.sessions.MetamodelProvider;
import cz.cvut.kbss.jopa.sessions.UnitOfWork;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Nested;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.api.parallel.Execution;
import org.junit.jupiter.api.parallel.ExecutionMode;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;

import java.net.URI;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;


@Execution(ExecutionMode.CONCURRENT)
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public class CriteriaQueryTranslateQueryTest {

    @Mock
    private UnitOfWork uowMock;

    private MetamodelImpl metamodel;
    private CriteriaBuilderImpl cb;
    private CriteriaParameterFiller criteriaParameterFiller;

    @BeforeEach
    void setUp() throws Exception {
        this.metamodel = mock(MetamodelImpl.class);
        new MetamodelMocks().setMocks(metamodel);
        final MetamodelProvider mpp = mock(MetamodelProvider.class);
        when(uowMock.getMetamodel()).thenReturn(metamodel);
        when(mpp.getMetamodel()).thenReturn(metamodel);
        when(metamodel.getEntities()).thenReturn(Collections.emptySet());
        when(mpp.isEntityType(any())).thenAnswer(inv -> metamodel.isEntityType(inv.getArgument(0)));

        this.cb = new CriteriaBuilderImpl(metamodel);
        this.criteriaParameterFiller = new CriteriaParameterFiller();
    }

    @Test
    public void testTranslateQuerySelectAll() {
        CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
        Root<OWLClassA> root = query.from(OWLClassA.class);
        query.select(root);

        final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
        final String expectedSoqlQuery = "SELECT owlclassa FROM OWLClassA owlclassa";
        assertEquals(expectedSoqlQuery, generatedSoqlQuery);
    }

    @Test
    void translateSelectFromEntityType() {
        CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
        Root<OWLClassA> root = query.from(metamodel.entity(OWLClassA.class));
        query.select(root);

        final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
        final String expectedSoqlQuery = "SELECT owlclassa FROM OWLClassA owlclassa";
        assertEquals(expectedSoqlQuery, generatedSoqlQuery);
    }

    @Test
    public void testTranslateQuerySelectDistinctAll() {
        CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
        Root<OWLClassA> root = query.from(OWLClassA.class);
        query.select(root).distinct(true);

        final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
        final String expectedSoqlQuery = "SELECT DISTINCT owlclassa FROM OWLClassA owlclassa";
        assertEquals(expectedSoqlQuery, generatedSoqlQuery);
    }

    @Test
    public void testTranslateQueryCount() {
        CriteriaQueryImpl<Integer> query = cb.createQuery(Integer.class);
        Root<OWLClassA> root = query.from(OWLClassA.class);
        query.select(cb.count(root));

        final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
        final String expectedSoqlQuery = "SELECT COUNT(owlclassa) FROM OWLClassA owlclassa";
        assertEquals(expectedSoqlQuery, generatedSoqlQuery);
    }

    @Test
    public void testTranslateQueryDistinctCount() {
        CriteriaQueryImpl<Integer> query = cb.createQuery(Integer.class);
        Root<OWLClassA> root = query.from(OWLClassA.class);
        query.select(cb.count(root)).distinct(true);

        final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
        final String expectedSoqlQuery = "SELECT DISTINCT COUNT(owlclassa) FROM OWLClassA owlclassa";
        assertEquals(expectedSoqlQuery, generatedSoqlQuery);
    }

    @Test
    void testTranslationQueryCountDistinct() {
        CriteriaQueryImpl<Integer> query = cb.createQuery(Integer.class);
        Root<OWLClassA> root = query.from(OWLClassA.class);
        query.select(cb.countDistinct(root));

        final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
        final String expectedSoqlQuery = "SELECT COUNT(DISTINCT owlclassa) FROM OWLClassA owlclassa";
        assertEquals(expectedSoqlQuery, generatedSoqlQuery);
    }

    @Test
    public void testTranslateQuerySelectAllOrderByEntityDesc() {
        CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
        Root<OWLClassA> root = query.from(OWLClassA.class);
        query.select(root).orderBy(cb.desc(root));

        final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
        final String expectedSoqlQuery = "SELECT owlclassa FROM OWLClassA owlclassa ORDER BY owlclassa DESC";
        assertEquals(expectedSoqlQuery, generatedSoqlQuery);
    }

    @Test
    void translateQuerySupportsOrderByMultipleConditions() {
        CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
        Root<OWLClassM> root = query.from(OWLClassM.class);
        query.select(root)
             .orderBy(List.of(cb.asc(root.getAttr("intAttribute")), cb.asc(root.getAttr("longAttribute"))));

        final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
        final String expectedSoqlQuery = "SELECT owlclassm FROM OWLClassM owlclassm ORDER BY owlclassm.intAttribute ASC, owlclassm.longAttribute ASC";
        assertEquals(expectedSoqlQuery, generatedSoqlQuery);
    }

    @Test
    void translateQuerySupportsLangMatches() {
        CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
        Root<OWLClassA> root = query.from(OWLClassA.class);
        query.select(root).where(cb.langMatches(root.getAttr("stringAttribute"), cb.parameter(String.class)));

        final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
        final String expectedSoqlQuery = "SELECT owlclassa FROM OWLClassA owlclassa WHERE LANGMATCHES(owlclassa.stringAttribute, :generatedName0)";
        assertEquals(expectedSoqlQuery, generatedSoqlQuery);
    }

    @Test
    void translateQuerySupportsLangMatchesInListOfRestrictions() {
        CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
        Root<OWLClassA> root = query.from(OWLClassA.class);
        final List<Predicate> restrictions = List.of(cb.langMatches(root.getAttr("stringAttribute"), "en"));
        query.select(root).where(restrictions);

        final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
        final String expectedSoqlQuery = "SELECT owlclassa FROM OWLClassA owlclassa WHERE LANGMATCHES(owlclassa.stringAttribute, :generatedName0)";
        assertEquals(expectedSoqlQuery, generatedSoqlQuery);
    }

    @Test
    void translateQuerySupportsSelectionByIdentifierInParameter() {
        CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
        Root<OWLClassM> root = query.from(OWLClassM.class);
        final List<String> values = List.of("urn:test");
        final List<Predicate> predicates = new ArrayList<>();
        predicates.add(root.getAttr("key").in(values));
        query.select(root).where(predicates);

        final String generatedSoql = query.translateQuery(criteriaParameterFiller);
        final String expectedSoql = "SELECT owlclassm FROM OWLClassM owlclassm WHERE owlclassm.key IN (:generatedName0)";
        assertEquals(expectedSoql, generatedSoql);
    }

    @Test
    void translateQuerySupportsSelectionOfRootInParameter() {
        CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
        Root<OWLClassM> root = query.from(OWLClassM.class);
        final List<String> values = List.of("urn:test");
        final List<Predicate> predicates = new ArrayList<>();
        predicates.add(root.in(values));
        query.select(root).where(predicates);

        final String generatedSoql = query.translateQuery(criteriaParameterFiller);
        final String expectedSoql = "SELECT owlclassm FROM OWLClassM owlclassm WHERE owlclassm.key IN (:generatedName0)";
        assertEquals(expectedSoql, generatedSoql);
    }

    @Nested
    class UsingGraphTranslateTests {

        @Test
        void translateQuerySupportsUsingDefaultGraph() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).using(URI.create("http://example.org/graph"));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassa FROM OWLClassA owlclassa USING <http://example.org/graph>";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        void translateQueryWithUsingDefaultGraphThrowsIllegalArgumentExceptionForInvalidGraphIriType() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            assertThrows(IllegalArgumentException.class, () -> query.select(root).using(578));
        }

        @Test
        void translateQueryWithUsingNamedThrowsIllegalArgumentExceptionForInvalidGraphIriType() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            assertThrows(IllegalArgumentException.class, () -> query.select(root).usingNamed(578));
        }

        @Test
        void translateQuerySupportsUsingDefaultGraphParameter() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).using(cb.parameter(URI.class, "graph"));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery = "SELECT owlclassa FROM OWLClassA owlclassa USING :graph";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        void translateQuerySupportsUsingNamedGraph() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).usingNamed("http://example.org/graph");

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassa FROM OWLClassA owlclassa USING NAMED <http://example.org/graph>";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        void translateQuerySupportsUsingNamedGraphParameter() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).usingNamed(cb.parameter(URI.class, "graph"));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery = "SELECT owlclassa FROM OWLClassA owlclassa USING NAMED :graph";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        void translateQuerySupportsMultipleUsingAndUsingNamed() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root)
                 .using("http://example.org/g1")
                 .using("http://example.org/g2")
                 .usingNamed("http://example.org/g3");

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassa FROM OWLClassA owlclassa USING <http://example.org/g1> " +
                            "USING <http://example.org/g2> USING NAMED <http://example.org/g3>";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        void translateQuerySupportsUsingWithWhereClause() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root)
                 .using("http://example.org/graph")
                 .where(cb.equal(root.getAttr("stringAttribute"), "value"));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassa FROM OWLClassA owlclassa USING <http://example.org/graph> " +
                            "WHERE owlclassa.stringAttribute = :generatedName0";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }
    }

    @Nested
    class ServicePredicateTranslateTests {

        private Predicate service(boolean silent, Object endpoint, Predicate... restrictions) {
            return silent ? cb.serviceSilent(endpoint, restrictions) : cb.service(endpoint, restrictions);
        }

        private <X> Predicate service(boolean silent, ParameterExpression<X> endpoint, Predicate... restrictions) {
            return silent ? cb.serviceSilent(endpoint, restrictions) : cb.service(endpoint, restrictions);
        }

        private static String keyword(boolean silent) {
            return silent ? "SERVICE SILENT" : "SERVICE";
        }

        @ParameterizedTest
        @ValueSource(booleans = {false, true})
        void translateQuerySupportsServiceWithIri(boolean silent) {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(service(silent, URI.create("http://example.org/sparql"),
                    cb.equal(root.getAttr("stringAttribute"), "value")));

            assertEquals("SELECT owlclassa FROM OWLClassA owlclassa WHERE " + keyword(silent) +
                            " <http://example.org/sparql> (owlclassa.stringAttribute = :generatedName0)",
                    query.translateQuery(criteriaParameterFiller));
        }

        @ParameterizedTest
        @ValueSource(booleans = {false, true})
        void translateQuerySupportsServiceWithStringIri(boolean silent) {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(service(silent, "http://example.org/sparql",
                    cb.equal(root.getAttr("stringAttribute"), "value")));

            assertEquals("SELECT owlclassa FROM OWLClassA owlclassa WHERE " + keyword(silent) +
                            " <http://example.org/sparql> (owlclassa.stringAttribute = :generatedName0)",
                    query.translateQuery(criteriaParameterFiller));
        }

        @ParameterizedTest
        @ValueSource(booleans = {false, true})
        void translateQuerySupportsServiceWithParameter(boolean silent) {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(service(silent, cb.parameter(URI.class, "endpoint"),
                    cb.equal(root.getAttr("stringAttribute"), cb.parameter(String.class, "value"))));

            assertEquals("SELECT owlclassa FROM OWLClassA owlclassa WHERE " + keyword(silent) +
                            " :endpoint (owlclassa.stringAttribute = :value)",
                    query.translateQuery(criteriaParameterFiller));
        }

        @ParameterizedTest
        @ValueSource(booleans = {false, true})
        void translateQuerySupportsServiceWithUnnamedParameter(boolean silent) {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(service(silent, cb.parameter(URI.class),
                    cb.equal(root.getAttr("stringAttribute"), "value")));

            assertEquals("SELECT owlclassa FROM OWLClassA owlclassa WHERE " + keyword(silent) +
                            " :generatedName0 (owlclassa.stringAttribute = :generatedName1)",
                    query.translateQuery(criteriaParameterFiller));
        }

        @ParameterizedTest
        @ValueSource(booleans = {false, true})
        void translateQuerySupportsServiceWithMultipleRestrictions(boolean silent) {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).where(service(silent, cb.parameter(URI.class, "endpoint"),
                    cb.equal(root.getAttr("booleanAttribute"), true), cb.greaterThan(root.getAttr("intAttribute"), 1)));

            assertEquals("SELECT owlclassm FROM OWLClassM owlclassm WHERE " + keyword(silent) +
                            " :endpoint (owlclassm.booleanAttribute = :generatedName0 AND owlclassm.intAttribute > :generatedName1)",
                    query.translateQuery(criteriaParameterFiller));
        }

        @ParameterizedTest
        @ValueSource(booleans = {false, true})
        void translateQuerySupportsServiceWithDisjunction(boolean silent) {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).where(service(silent, cb.parameter(URI.class, "endpoint"),
                    cb.or(cb.equal(root.getAttr("booleanAttribute"), true), cb.greaterThan(root.getAttr("intAttribute"), 1))));

            assertEquals("SELECT owlclassm FROM OWLClassM owlclassm WHERE " + keyword(silent) +
                            " :endpoint (owlclassm.booleanAttribute = :generatedName0 OR owlclassm.intAttribute > :generatedName1)",
                    query.translateQuery(criteriaParameterFiller));
        }

        @ParameterizedTest
        @ValueSource(booleans = {false, true})
        void translateQuerySupportsServiceCombinedWithOtherRestrictions(boolean silent) {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).where(cb.equal(root.getAttr("booleanAttribute"), true),
                    service(silent, cb.parameter(URI.class, "endpoint"), cb.greaterThan(root.getAttr("intAttribute"), 1)));

            assertEquals("SELECT owlclassm FROM OWLClassM owlclassm WHERE owlclassm.booleanAttribute = :generatedName0 AND " +
                            keyword(silent) + " :endpoint (owlclassm.intAttribute > :generatedName1)",
                    query.translateQuery(criteriaParameterFiller));
        }

        @ParameterizedTest
        @ValueSource(booleans = {false, true})
        void translateQuerySupportsServiceAsDisjunctionBranch(boolean silent) {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).where(cb.or(cb.equal(root.getAttr("booleanAttribute"), true),
                    service(silent, cb.parameter(URI.class, "endpoint"), cb.greaterThan(root.getAttr("intAttribute"), 1))));

            assertEquals("SELECT owlclassm FROM OWLClassM owlclassm WHERE owlclassm.booleanAttribute = :generatedName0 OR " +
                            keyword(silent) + " :endpoint (owlclassm.intAttribute > :generatedName1)",
                    query.translateQuery(criteriaParameterFiller));
        }

        @ParameterizedTest
        @ValueSource(booleans = {false, true})
        void translateQuerySupportsNestedServices(boolean silent) {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(service(silent, cb.parameter(URI.class, "endpoint"),
                    service(!silent, cb.parameter(URI.class, "inner"), cb.equal(root.getAttr("stringAttribute"), "value"))));

            assertEquals("SELECT owlclassa FROM OWLClassA owlclassa WHERE " + keyword(silent) + " :endpoint (" +
                            keyword(!silent) + " :inner (owlclassa.stringAttribute = :generatedName0))",
                    query.translateQuery(criteriaParameterFiller));
        }

        @ParameterizedTest
        @ValueSource(booleans = {false, true})
        void translateQuerySupportsGraphInsideService(boolean silent) {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(service(silent, cb.parameter(URI.class, "endpoint"),
                    cb.graph(cb.parameter(URI.class, "g"), cb.equal(root.getAttr("stringAttribute"), "value"))));

            assertEquals("SELECT owlclassa FROM OWLClassA owlclassa WHERE " + keyword(silent) +
                            " :endpoint (GRAPH :g (owlclassa.stringAttribute = :generatedName0))",
                    query.translateQuery(criteriaParameterFiller));
        }

        @ParameterizedTest
        @ValueSource(booleans = {false, true})
        void translateQuerySupportsServiceInsideGraph(boolean silent) {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(cb.graph(cb.parameter(URI.class, "g"),
                    service(silent, cb.parameter(URI.class, "endpoint"), cb.equal(root.getAttr("stringAttribute"), "value"))));

            assertEquals("SELECT owlclassa FROM OWLClassA owlclassa WHERE GRAPH :g (" + keyword(silent) +
                            " :endpoint (owlclassa.stringAttribute = :generatedName0))",
                    query.translateQuery(criteriaParameterFiller));
        }

        @ParameterizedTest
        @ValueSource(booleans = {false, true})
        void translateQuerySupportsOptionalInsideService(boolean silent) {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(service(silent, cb.parameter(URI.class, "endpoint"),
                    cb.optional(cb.equal(root.getAttr("stringAttribute"), "value"))));

            assertEquals("SELECT owlclassa FROM OWLClassA owlclassa WHERE " + keyword(silent) +
                            " :endpoint (OPTIONAL (owlclassa.stringAttribute = :generatedName0))",
                    query.translateQuery(criteriaParameterFiller));
        }

        @ParameterizedTest
        @ValueSource(booleans = {false, true})
        void translateQuerySupportsServiceInsideOptional(boolean silent) {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(cb.optional(service(silent, cb.parameter(URI.class, "endpoint"),
                    cb.equal(root.getAttr("stringAttribute"), "value"))));

            assertEquals("SELECT owlclassa FROM OWLClassA owlclassa WHERE OPTIONAL (" + keyword(silent) +
                            " :endpoint (owlclassa.stringAttribute = :generatedName0))",
                    query.translateQuery(criteriaParameterFiller));
        }

        @ParameterizedTest
        @ValueSource(booleans = {false, true})
        void translateQueryNegatesServiceAsWhole(boolean silent) {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(cb.not(service(silent, cb.parameter(URI.class, "endpoint"),
                    cb.equal(root.getAttr("stringAttribute"), "value"))));

            assertEquals("SELECT owlclassa FROM OWLClassA owlclassa WHERE NOT " + keyword(silent) +
                            " :endpoint (owlclassa.stringAttribute = :generatedName0)",
                    query.translateQuery(criteriaParameterFiller));
        }

        @ParameterizedTest
        @ValueSource(booleans = {false, true})
        void translateQueryNegatesServiceInsideCompoundPredicate(boolean silent) {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).where(cb.not(cb.and(cb.equal(root.getAttr("booleanAttribute"), true),
                    service(silent, cb.parameter(URI.class, "endpoint"), cb.greaterThan(root.getAttr("intAttribute"), 1)))));

            assertEquals("SELECT owlclassm FROM OWLClassM owlclassm WHERE owlclassm.booleanAttribute <> :generatedName0 OR NOT " +
                            keyword(silent) + " :endpoint (owlclassm.intAttribute > :generatedName1)",
                    query.translateQuery(criteriaParameterFiller));
        }

        @ParameterizedTest
        @ValueSource(booleans = {false, true})
        void serviceRejectsInvalidEndpointType(boolean silent) {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            assertThrows(IllegalArgumentException.class,
                    () -> service(silent, 578, cb.equal(root.getAttr("stringAttribute"), "value")));
        }

        @ParameterizedTest
        @ValueSource(booleans = {false, true})
        void serviceRejectsMissingRestrictions(boolean silent) {
            assertThrows(IllegalArgumentException.class, () -> service(silent, URI.create("http://example.org/sparql")));
            assertThrows(IllegalArgumentException.class, () -> service(silent, cb.parameter(URI.class, "endpoint")));
            assertThrows(IllegalArgumentException.class,
                    () -> service(silent, URI.create("http://example.org/sparql"), (Predicate[]) null));
            assertThrows(IllegalArgumentException.class,
                    () -> service(silent, cb.parameter(URI.class, "endpoint"), (Predicate[]) null));
        }

        @ParameterizedTest
        @ValueSource(booleans = {false, true})
        void serviceRejectsNullEndpoint(boolean silent) {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            final Predicate restriction = cb.equal(root.getAttr("stringAttribute"), "value");
            assertThrows(NullPointerException.class, () -> service(silent, (Object) null, restriction));
            assertThrows(NullPointerException.class, () -> service(silent, (ParameterExpression<URI>) null, restriction));
        }
    }

    @Nested
    class OptionalPredicateTranslateTests {

        @Test
        void translateQuerySupportsOptionalWithParameter() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(cb.optional(cb.equal(root.getAttr("stringAttribute"), cb.parameter(String.class, "value"))));

            assertEquals("SELECT owlclassa FROM OWLClassA owlclassa WHERE OPTIONAL (owlclassa.stringAttribute = :value)",
                    query.translateQuery(criteriaParameterFiller));
        }

        @Test
        void translateQuerySupportsOptionalWithMultipleRestrictions() {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).where(cb.optional(cb.equal(root.getAttr("booleanAttribute"), true),
                    cb.greaterThan(root.getAttr("intAttribute"), 1)));

            assertEquals("SELECT owlclassm FROM OWLClassM owlclassm WHERE OPTIONAL " +
                            "(owlclassm.booleanAttribute = :generatedName0 AND owlclassm.intAttribute > :generatedName1)",
                    query.translateQuery(criteriaParameterFiller));
        }

        @Test
        void translateQuerySupportsOptionalWithDisjunction() {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).where(cb.optional(cb.or(cb.equal(root.getAttr("booleanAttribute"), true),
                    cb.greaterThan(root.getAttr("intAttribute"), 1))));

            assertEquals("SELECT owlclassm FROM OWLClassM owlclassm WHERE OPTIONAL " +
                            "(owlclassm.booleanAttribute = :generatedName0 OR owlclassm.intAttribute > :generatedName1)",
                    query.translateQuery(criteriaParameterFiller));
        }

        @Test
        void translateQuerySupportsOptionalCombinedWithOtherRestrictions() {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).where(cb.equal(root.getAttr("booleanAttribute"), true),
                    cb.optional(cb.greaterThan(root.getAttr("intAttribute"), 1)));

            assertEquals("SELECT owlclassm FROM OWLClassM owlclassm WHERE owlclassm.booleanAttribute = :generatedName0 " +
                            "AND OPTIONAL (owlclassm.intAttribute > :generatedName1)",
                    query.translateQuery(criteriaParameterFiller));
        }

        @Test
        void translateQuerySupportsOptionalAsDisjunctionBranch() {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).where(cb.or(cb.optional(cb.equal(root.getAttr("booleanAttribute"), true)),
                    cb.greaterThan(root.getAttr("intAttribute"), 1)));

            assertEquals("SELECT owlclassm FROM OWLClassM owlclassm WHERE OPTIONAL " +
                            "(owlclassm.booleanAttribute = :generatedName0) OR owlclassm.intAttribute > :generatedName1",
                    query.translateQuery(criteriaParameterFiller));
        }

        @Test
        void translateQuerySupportsNestedOptional() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(cb.optional(cb.optional(cb.equal(root.getAttr("stringAttribute"), "value"))));

            assertEquals("SELECT owlclassa FROM OWLClassA owlclassa WHERE OPTIONAL " +
                            "(OPTIONAL (owlclassa.stringAttribute = :generatedName0))",
                    query.translateQuery(criteriaParameterFiller));
        }

        @Test
        void translateQuerySupportsGraphInsideOptional() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(cb.optional(cb.graph(cb.parameter(URI.class, "g"),
                    cb.equal(root.getAttr("stringAttribute"), "value"))));

            assertEquals("SELECT owlclassa FROM OWLClassA owlclassa WHERE OPTIONAL " +
                            "(GRAPH :g (owlclassa.stringAttribute = :generatedName0))",
                    query.translateQuery(criteriaParameterFiller));
        }

        @Test
        void translateQuerySupportsOptionalInsideGraph() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(cb.graph(cb.parameter(URI.class, "g"),
                    cb.optional(cb.equal(root.getAttr("stringAttribute"), "value"))));

            assertEquals("SELECT owlclassa FROM OWLClassA owlclassa WHERE GRAPH :g " +
                            "(OPTIONAL (owlclassa.stringAttribute = :generatedName0))",
                    query.translateQuery(criteriaParameterFiller));
        }

        @Test
        void translateQueryNegatesOptionalAsWhole() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(cb.not(cb.optional(cb.equal(root.getAttr("stringAttribute"), "value"))));

            assertEquals("SELECT owlclassa FROM OWLClassA owlclassa WHERE NOT OPTIONAL " +
                            "(owlclassa.stringAttribute = :generatedName0)",
                    query.translateQuery(criteriaParameterFiller));
        }

        @Test
        void translateQueryNegatesOptionalInsideCompoundPredicate() {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).where(cb.not(cb.and(cb.equal(root.getAttr("booleanAttribute"), true),
                    cb.optional(cb.greaterThan(root.getAttr("intAttribute"), 1)))));

            assertEquals("SELECT owlclassm FROM OWLClassM owlclassm WHERE owlclassm.booleanAttribute <> :generatedName0 " +
                            "OR NOT OPTIONAL (owlclassm.intAttribute > :generatedName1)",
                    query.translateQuery(criteriaParameterFiller));
        }

        @Test
        void optionalRejectsMissingRestrictions() {
            assertThrows(IllegalArgumentException.class, () -> cb.optional());
            assertThrows(IllegalArgumentException.class, () -> cb.optional((Predicate[]) null));
        }
    }

    @Nested
    class GraphPredicateTranslateTests {

        @Test
        void translateQuerySupportsGraphWithIri() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(cb.graph(URI.create("http://example.org/graph"),
                    cb.equal(root.getAttr("stringAttribute"), "value")));

            final String expectedSoqlQuery = "SELECT owlclassa FROM OWLClassA owlclassa " +
                    "WHERE GRAPH <http://example.org/graph> (owlclassa.stringAttribute = :generatedName0)";
            assertEquals(expectedSoqlQuery, query.translateQuery(criteriaParameterFiller));
        }

        @Test
        void translateQuerySupportsGraphWithParameter() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(cb.graph(cb.parameter(URI.class, "g"),
                    cb.equal(root.getAttr("stringAttribute"), "value")));

            final String expectedSoqlQuery = "SELECT owlclassa FROM OWLClassA owlclassa " +
                    "WHERE GRAPH :g (owlclassa.stringAttribute = :generatedName0)";
            assertEquals(expectedSoqlQuery, query.translateQuery(criteriaParameterFiller));
        }

        @Test
        void translateQuerySupportsGraphWithMultipleRestrictionsCombinedByConjunction() {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).where(cb.graph(cb.parameter(URI.class, "g"),
                    cb.equal(root.getAttr("booleanAttribute"), true),
                    cb.greaterThan(root.getAttr("intAttribute"), 1)));

            final String expectedSoqlQuery = "SELECT owlclassm FROM OWLClassM owlclassm " +
                    "WHERE GRAPH :g (owlclassm.booleanAttribute = :generatedName0 AND owlclassm.intAttribute > :generatedName1)";
            assertEquals(expectedSoqlQuery, query.translateQuery(criteriaParameterFiller));
        }

        @Test
        void translateQuerySupportsGraphWithDisjunction() {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).where(cb.graph(cb.parameter(URI.class, "g"),
                    cb.or(cb.equal(root.getAttr("booleanAttribute"), true),
                            cb.greaterThan(root.getAttr("intAttribute"), 1))));

            final String expectedSoqlQuery = "SELECT owlclassm FROM OWLClassM owlclassm " +
                    "WHERE GRAPH :g (owlclassm.booleanAttribute = :generatedName0 OR owlclassm.intAttribute > :generatedName1)";
            assertEquals(expectedSoqlQuery, query.translateQuery(criteriaParameterFiller));
        }

        @Test
        void translateQuerySupportsGraphCombinedWithOtherRestrictions() {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).where(cb.equal(root.getAttr("booleanAttribute"), true),
                    cb.graph(cb.parameter(URI.class, "g"), cb.greaterThan(root.getAttr("intAttribute"), 1)));

            final String expectedSoqlQuery = "SELECT owlclassm FROM OWLClassM owlclassm " +
                    "WHERE owlclassm.booleanAttribute = :generatedName0 AND GRAPH :g (owlclassm.intAttribute > :generatedName1)";
            assertEquals(expectedSoqlQuery, query.translateQuery(criteriaParameterFiller));
        }

        @Test
        void translateQuerySupportsNestedGraphs() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(cb.graph(cb.parameter(URI.class, "g"),
                    cb.graph(cb.parameter(URI.class, "g2"), cb.equal(root.getAttr("stringAttribute"), "value"))));

            final String expectedSoqlQuery = "SELECT owlclassa FROM OWLClassA owlclassa " +
                    "WHERE GRAPH :g (GRAPH :g2 (owlclassa.stringAttribute = :generatedName0))";
            assertEquals(expectedSoqlQuery, query.translateQuery(criteriaParameterFiller));
        }

        @Test
        void translateQueryNegatesGraphPatternAsWholeWithoutNegatingNestedRestrictions() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(cb.not(cb.graph(cb.parameter(URI.class, "g"),
                    cb.equal(root.getAttr("stringAttribute"), "value"))));

            final String expectedSoqlQuery = "SELECT owlclassa FROM OWLClassA owlclassa " +
                    "WHERE NOT GRAPH :g (owlclassa.stringAttribute = :generatedName0)";
            assertEquals(expectedSoqlQuery, query.translateQuery(criteriaParameterFiller));
        }

        @Test
        void translateQueryNegatesGraphPatternInsideNegatedCompoundPredicate() {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).where(cb.not(cb.and(cb.equal(root.getAttr("booleanAttribute"), true),
                    cb.graph(cb.parameter(URI.class, "g"), cb.greaterThan(root.getAttr("intAttribute"), 1)))));

            final String expectedSoqlQuery = "SELECT owlclassm FROM OWLClassM owlclassm " +
                    "WHERE owlclassm.booleanAttribute <> :generatedName0 OR NOT GRAPH :g (owlclassm.intAttribute > :generatedName1)";
            assertEquals(expectedSoqlQuery, query.translateQuery(criteriaParameterFiller));
        }

        @Test
        void graphThrowsIllegalArgumentExceptionForInvalidGraphIriType() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            assertThrows(IllegalArgumentException.class,
                    () -> cb.graph(578, cb.equal(root.getAttr("stringAttribute"), "value")));
        }

        @Test
        void graphThrowsIllegalArgumentExceptionWhenNoRestrictionsAreSpecified() {
            assertThrows(IllegalArgumentException.class, () -> cb.graph(URI.create("http://example.org/graph")));
            assertThrows(IllegalArgumentException.class, () -> cb.graph(cb.parameter(URI.class, "g")));
        }
    }

    @Nested
    class StringBasedPropertyQueryTests {
        @Test
        public void testTranslateQuerySelectProperty() {
            CriteriaQueryImpl<String> query = cb.createQuery(String.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root.getAttr("stringAttribute"));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery = "SELECT owlclassa.stringAttribute FROM OWLClassA owlclassa";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        void testTranslateQueryCountProperty() {
            CriteriaQueryImpl<Integer> query = cb.createQuery(Integer.class);
            Root<OWLClassD> root = query.from(OWLClassD.class);
            query.select(cb.count(root.getAttr("owlClassA")));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery = "SELECT COUNT(owlclassd.owlClassA) FROM OWLClassD owlclassd";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        void testTranslateQueryDistinctCountProperty() {
            CriteriaQueryImpl<Integer> query = cb.createQuery(Integer.class);
            Root<OWLClassD> root = query.from(OWLClassD.class);
            query.select(cb.count(root.getAttr("owlClassA"))).distinct();

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery = "SELECT DISTINCT COUNT(owlclassd.owlClassA) FROM OWLClassD owlclassd";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        void parseQuerySupportsCountWithProjectedAttribute() {
            CriteriaQueryImpl<Integer> query = cb.createQuery(Integer.class);
            Root<OWLClassD> root = query.from(OWLClassD.class);
            query.select(cb.count(root.getAttr("owlClassA"))).distinct();

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery = "SELECT DISTINCT COUNT(owlclassd.owlClassA) FROM OWLClassD owlclassd";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        void parseQuerySupportsCountWithProjectedAttributeAndRelatedAttribute() {
            CriteriaQueryImpl<Integer> query = cb.createQuery(Integer.class);
            Root<OWLClassD> root = query.from(OWLClassD.class);
            query.select(cb.count(root.getAttr("owlClassA"))).distinct()
                 .where(cb.equal(root.getAttr("owlClassA").getAttr("stringAttribute"), ""));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery = "SELECT DISTINCT COUNT(owlclassd.owlClassA) FROM OWLClassD owlclassd WHERE owlclassd.owlClassA.stringAttribute = :generatedName0";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQuerySelectPropertyPath() {
            CriteriaQueryImpl<String> query = cb.createQuery(String.class);
            Root<OWLClassD> root = query.from(OWLClassD.class);
            query.select(root.getAttr("owlClassA").getAttr("stringAttribute"));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery = "SELECT owlclassd.owlClassA.stringAttribute FROM OWLClassD owlclassd";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryEqualRestriction() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(cb.equal(root.getAttr("stringAttribute"), "value"));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassa FROM OWLClassA owlclassa WHERE owlclassa.stringAttribute = :generatedName0";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryNotEqualRestriction() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(cb.notEqual(root.getAttr("stringAttribute"), "value"));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassa FROM OWLClassA owlclassa WHERE owlclassa.stringAttribute <> :generatedName0";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryGreaterThanRestriction() {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).where(cb.greaterThan(root.getAttr("intAttribute"), 1));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassm FROM OWLClassM owlclassm WHERE owlclassm.intAttribute > :generatedName0";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryGreaterThanNegated() {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).where(cb.greaterThan(root.getAttr("intAttribute"), 1).not());

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassm FROM OWLClassM owlclassm WHERE owlclassm.intAttribute <= :generatedName0";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryGreaterThanOrEqualRestriction() {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).where(cb.greaterThanOrEqual(root.getAttr("intAttribute"), 1));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassm FROM OWLClassM owlclassm WHERE owlclassm.intAttribute >= :generatedName0";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryGreaterOrEqualNegated() {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).where(cb.greaterThanOrEqual(root.getAttr("intAttribute"), 1).not());

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassm FROM OWLClassM owlclassm WHERE owlclassm.intAttribute < :generatedName0";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryLessThanRestriction() {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).where(cb.lessThan(root.getAttr("intAttribute"), 1));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassm FROM OWLClassM owlclassm WHERE owlclassm.intAttribute < :generatedName0";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryLessThanNegated() {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).where(cb.lessThan(root.getAttr("intAttribute"), 1).not());

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassm FROM OWLClassM owlclassm WHERE owlclassm.intAttribute >= :generatedName0";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryLessOrEqualRestriction() {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).where(cb.lessThanOrEqual(root.getAttr("intAttribute"), 1));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassm FROM OWLClassM owlclassm WHERE owlclassm.intAttribute <= :generatedName0";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryLessOrEqualNegated() {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).where(cb.lessThanOrEqual(root.getAttr("intAttribute"), 1).not());

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassm FROM OWLClassM owlclassm WHERE owlclassm.intAttribute > :generatedName0";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryNegatedRestriction() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(cb.equal(root.getAttr("stringAttribute"), "value").not());

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassa FROM OWLClassA owlclassa WHERE owlclassa.stringAttribute <> :generatedName0";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryMultipleOrRestrictions() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            Predicate restrictions = cb.or(
                    cb.equal(root.getAttr("stringAttribute"), "valueOne"),
                    cb.equal(root.getAttr("stringAttribute"), "valueTwo"),
                    cb.equal(root.getAttr("stringAttribute"), "valueTree")
            );
            query.select(root).where(restrictions);

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassa FROM OWLClassA owlclassa WHERE owlclassa.stringAttribute = :generatedName0 OR owlclassa.stringAttribute = :generatedName1 OR owlclassa.stringAttribute = :generatedName2";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryMultipleAndRestrictions() {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            Predicate restrictions = cb.and(
                    cb.equal(root.getAttr("intAttribute"), 0),
                    cb.equal(root.getAttr("doubleAttribute"), 1.1),
                    cb.equal(root.getAttr("booleanAttribute"), true)
            );
            query.select(root).where(restrictions);

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassm FROM OWLClassM owlclassm WHERE owlclassm.intAttribute = :generatedName0 AND owlclassm.doubleAttribute = :generatedName1 AND owlclassm.booleanAttribute = :generatedName2";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryMultipleRestrictionsWithList() {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            List<Predicate> restrictions = new ArrayList<>();
            restrictions.add(cb.equal(root.getAttr("intAttribute"), 0));
            restrictions.add(cb.equal(root.getAttr("doubleAttribute"), 1.1));
            restrictions.add(cb.equal(root.getAttr("booleanAttribute"), true));
            query.select(root).where(restrictions);

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassm FROM OWLClassM owlclassm WHERE owlclassm.intAttribute = :generatedName0 AND owlclassm.doubleAttribute = :generatedName1 AND owlclassm.booleanAttribute = :generatedName2";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }


        @Test
        public void testTranslateQueryMultipleOrAndRestrictions() {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).where(cb.or(
                    cb.and(
                            cb.equal(root.getAttr("doubleAttribute"), 1.1),
                            cb.equal(root.getAttr("intAttribute"), 1)
                    ),
                    cb.and(
                            cb.equal(root.getAttr("doubleAttribute"), 2.2),
                            cb.equal(root.getAttr("intAttribute"), 2)
                    ))
            );

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassm FROM OWLClassM owlclassm WHERE (owlclassm.doubleAttribute = :generatedName0 AND owlclassm.intAttribute = :generatedName1) OR (owlclassm.doubleAttribute = :generatedName2 AND owlclassm.intAttribute = :generatedName3)";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryNegatedMultipleRestrictionsByNotMethod() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            Predicate restrictions = cb.or(
                    cb.equal(root.getAttr("stringAttribute"), "valueOne"),
                    cb.equal(root.getAttr("stringAttribute"), "valueTwo"),
                    cb.equal(root.getAttr("stringAttribute"), "valueTree")
            );
            query.select(root).where(restrictions.not());

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassa FROM OWLClassA owlclassa WHERE owlclassa.stringAttribute <> :generatedName0 AND owlclassa.stringAttribute <> :generatedName1 AND owlclassa.stringAttribute <> :generatedName2";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryNegatedMultipleRestrictionsByFactory() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            Predicate restrictions = cb.or(
                    cb.equal(root.getAttr("stringAttribute"), "valueOne"),
                    cb.equal(root.getAttr("stringAttribute"), "valueTwo"),
                    cb.equal(root.getAttr("stringAttribute"), "valueTree")
            );
            query.select(root).where(cb.not(restrictions));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassa FROM OWLClassA owlclassa WHERE owlclassa.stringAttribute <> :generatedName0 AND owlclassa.stringAttribute <> :generatedName1 AND owlclassa.stringAttribute <> :generatedName2";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryLessThanAndGreaterEqualOrNegatedGreaterThanAndEqual() {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).where(cb.or(
                    cb.and(
                            cb.lessThan(root.getAttr("doubleAttribute"), 1.1),
                            cb.greaterThanOrEqual(root.getAttr("intAttribute"), 1)
                    ),
                    cb.and(
                            cb.greaterThan(root.getAttr("doubleAttribute"), 2.2),
                            cb.equal(root.getAttr("intAttribute"), 2)
                    ).not())
            );

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassm FROM OWLClassM owlclassm WHERE (owlclassm.doubleAttribute < :generatedName0 AND owlclassm.intAttribute >= :generatedName1) OR (owlclassm.doubleAttribute <= :generatedName2 OR owlclassm.intAttribute <> :generatedName3)";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryLikeRestriction() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(cb.like(root.getAttr("stringAttribute"), "pattern"));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassa FROM OWLClassA owlclassa WHERE owlclassa.stringAttribute LIKE :generatedName0";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryNotLikeRestriction() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(cb.notLike(root.getAttr("stringAttribute"), "pattern"));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassa FROM OWLClassA owlclassa WHERE owlclassa.stringAttribute NOT LIKE :generatedName0";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryInRestriction() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(cb.in(root.getAttr("stringAttribute")).value("value").value("anotherValue"));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassa FROM OWLClassA owlclassa WHERE owlclassa.stringAttribute IN (:generatedName0)";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryInNegatedRestriction() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root)
                 .where(cb.not(cb.in(root.getAttr("stringAttribute")).value("value").value("anotherValue")));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassa FROM OWLClassA owlclassa WHERE owlclassa.stringAttribute NOT IN (:generatedName0)";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryNotInRestriction() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(cb.notIn(root.getAttr("stringAttribute")).value("value").value("anotherValue"));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassa FROM OWLClassA owlclassa WHERE owlclassa.stringAttribute NOT IN (:generatedName0)";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryOrderByOnePropertyDesc() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).orderBy(cb.desc(root.getAttr("stringAttribute")));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassa FROM OWLClassA owlclassa ORDER BY owlclassa.stringAttribute DESC";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryOrderByTwoPropertiesAscAndDesc() {
            CriteriaQueryImpl<OWLClassM> query = cb.createQuery(OWLClassM.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root).orderBy(
                    cb.asc(root.getAttr("intAttribute")),
                    cb.desc(root.getAttr("doubleAttribute"))
            );

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassm FROM OWLClassM owlclassm ORDER BY owlclassm.intAttribute ASC, owlclassm.doubleAttribute DESC";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        void translateQueryTranslatesLangMatching() {
            final CriteriaQueryImpl<OWLClassU> query = cb.createQuery(OWLClassU.class);
            final Root<OWLClassU> root = query.from(OWLClassU.class);
            query.select(root).where(cb.equal(cb.lang(root.getAttr("singularStringAtt")), "en"));

            final String result = query.translateQuery(criteriaParameterFiller);
            final String expectedSoql = "SELECT owlclassu FROM OWLClassU owlclassu WHERE LANG(owlclassu.singularStringAtt) = :generatedName0";
            assertEquals(expectedSoql, result);
        }

        @Test
        void translateQueryTranslatesIsMemberWithLiteralToMemberOfExpression() {
            final CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            final Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(cb.isMember(Generators.createPropertyIdentifier(), root.getAttr("types")));
            final String expectedSoql = "SELECT owlclassa FROM OWLClassA owlclassa WHERE :generatedName0 MEMBER OF owlclassa.types";
            assertEquals(expectedSoql, query.translateQuery(criteriaParameterFiller));
        }

        @Test
        void translateQueryTranslatesIsNotMemberWithLiteralToNotMemberOfExpression() {
            final CriteriaQueryImpl<OWLClassF> query = cb.createQuery(OWLClassF.class);
            final Root<OWLClassF> root = query.from(OWLClassF.class);
            query.select(root).where(cb.isNotMember(Generators.createPropertyIdentifier(), root.getAttr("simpleSet")));
            final String expectedSoql = "SELECT owlclassf FROM OWLClassF owlclassf WHERE :generatedName0 NOT MEMBER OF owlclassf.simpleSet";
            assertEquals(expectedSoql, query.translateQuery(criteriaParameterFiller));
        }

        @Test
        void translateQueryTranslatesMultipleIsMemberRestrictionsForRdfContainer() {
            final CriteriaQueryImpl<OWLClassC> query = cb.createQuery(OWLClassC.class);
            final Root<OWLClassC> root = query.from(OWLClassC.class);
            final List<URI> values = List.of(Generators.createIndividualIdentifier(), Generators.createIndividualIdentifier());
            final List<Predicate> predicates = values.stream().map(elem -> cb.isMember(elem, root.getAttr("rdfSeq")))
                                                     .toList();
            query.select(root).where(predicates.toArray(new Predicate[0]));
            final String expectedSoql = "SELECT owlclassc FROM OWLClassC owlclassc WHERE :generatedName0 MEMBER OF owlclassc.rdfSeq AND :generatedName1 MEMBER OF owlclassc.rdfSeq";
            assertEquals(expectedSoql, query.translateQuery(criteriaParameterFiller));
        }

        @Test
        public void testTranslateQueryWithRegexLiteralPattern() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(cb.regex(root.getAttr("stringAttribute"), ".*@example\\\\.(com|org)"));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassa FROM OWLClassA owlclassa WHERE REGEX(owlclassa.stringAttribute, :generatedName0)";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryWithRegexLiteralParameter() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            ParameterExpression<String> patternParam = cb.parameter(String.class);
            query.select(root).where(cb.regex(root.getAttr("stringAttribute"), patternParam, "g"));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassa FROM OWLClassA owlclassa WHERE REGEX(owlclassa.stringAttribute, :generatedName0, :generatedName1)";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }
    }

    @Nested
    class StaticMetamodelBasedPropertyQueryTests {
        @Test
        public void testTranslateQuerySelectProperty() {
            CriteriaQueryImpl<String> query = cb.createQuery(String.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root.getAttr(OWLClassA_.stringAttribute));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery = "SELECT owlclassa.stringAttribute FROM OWLClassA owlclassa";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQuerySelectPropertyPath() {
            CriteriaQueryImpl<String> query = cb.createQuery(String.class);
            Root<OWLClassD> root = query.from(OWLClassD.class);
            query.select(root.getAttr(OWLClassD_.owlClassA).getAttr(OWLClassA_.stringAttribute));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery = "SELECT owlclassd.owlClassA.stringAttribute FROM OWLClassD owlclassd";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryRestrictionWithLiteral() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root).where(cb.equal(root.getAttr(OWLClassA_.stringAttribute), cb.literal("value")));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassa FROM OWLClassA owlclassa WHERE owlclassa.stringAttribute = :generatedName0";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryRestrictionWithParameterExpression() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            ParameterExpression<String> parameter = cb.parameter(String.class);
            query.select(root).where(cb.equal(root.getAttr(OWLClassA_.stringAttribute), parameter));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery =
                    "SELECT owlclassa FROM OWLClassA owlclassa WHERE owlclassa.stringAttribute = :generatedName0";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        public void testTranslateQueryRestrictionWithTypesSpecification() {
            CriteriaQueryImpl<OWLClassA> query = cb.createQuery(OWLClassA.class);
            Root<OWLClassA> root = query.from(OWLClassA.class);
            query.select(root)
                 .where(cb.isMember(Generators.createIndividualIdentifier(), root.getAttr(OWLClassA_.types)));

            final String expectedSoql = "SELECT owlclassa FROM OWLClassA owlclassa WHERE :generatedName0 MEMBER OF owlclassa.types";
            assertEquals(expectedSoql, query.translateQuery(criteriaParameterFiller));
        }
    }

    @Nested
    class AskQueryTests {

        @Test
        void testTranslateAskQuery() {
            CriteriaQueryImpl<Boolean> query = cb.createQuery(Boolean.class);
            Root<Person> root = query.from(Person.class);
            query.ask().where(cb.greaterThan(root.getAttr("age"), cb.literal(18)));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery = "ASK FROM Person person WHERE person.age > :generatedName0";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        void askOverridesSelection() {
            CriteriaQueryImpl<Boolean> query = cb.createQuery(Boolean.class);
            Root<OWLClassM> root = query.from(OWLClassM.class);
            query.select(root.getAttr("booleanAttribute")).ask()
                 .where(cb.lessThan(root.getAttr("intAttribute"), cb.literal(100)));

            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery = "ASK FROM OWLClassM owlclassm WHERE owlclassm.intAttribute < :generatedName0";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }
    }

    @Test
    public void testNestedIdentifierReference() {
        CriteriaQueryImpl<OWLClassG> query = cb.createQuery(OWLClassG.class);
        Root<OWLClassG> root = query.from(OWLClassG.class);
        final Path<OWLClassH> hPath = root.getAttr("owlClassH");
        final Path<URI> idAPath = hPath.getAttr("owlClassA").getAttr("uri");

        query.select(root).where(
                cb.equal(
                        idAPath,
                        Generators.createIndividualIdentifier()
                )
        );
        final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
        final String expectedSoqlQuery = "SELECT owlclassg FROM OWLClassG owlclassg WHERE owlclassg.owlClassH.owlClassA.uri = :generatedName0";
        assertEquals(expectedSoqlQuery, generatedSoqlQuery);
    }

    @Nested
    class JoinTests {

        @Test
        void testTranslateQueryWithJoinOnSingularAttribute() {
            CriteriaQueryImpl<OWLClassD> query = cb.createQuery(OWLClassD.class);
            Root<OWLClassD> root = query.from(OWLClassD.class);
            Join<OWLClassD, OWLClassA> join = root.join("owlClassA");

            query.select(root).where(cb.equal(
                    join.getAttr("stringAttribute"), "testValue"
            ));
            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery = "SELECT owlclassd FROM OWLClassD owlclassd JOIN owlclassd.owlClassA owlclassa_0 WHERE owlclassa_0.stringAttribute = :generatedName0";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        void testTranslateQueryWithJoinOnPluralAttribute() {
            CriteriaQueryImpl<OWLClassJ> query = cb.createQuery(OWLClassJ.class);
            Root<OWLClassJ> root = query.from(OWLClassJ.class);
            Join<OWLClassJ, OWLClassA> join = root.join("owlClassA");

            query.select(root).where(cb.equal(
                    join.getAttr("stringAttribute"), "testValue"
            ));
            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery = "SELECT owlclassj FROM OWLClassJ owlclassj JOIN owlclassj.owlClassA owlclassa_0 WHERE owlclassa_0.stringAttribute = :generatedName0";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        void testTranslateQueryWithMultipleJoinsOnSameAttributeGeneratesSeparateJoins() {
            CriteriaQueryImpl<OWLClassJ> query = cb.createQuery(OWLClassJ.class);
            Root<OWLClassJ> root = query.from(OWLClassJ.class);
            Join<OWLClassJ, OWLClassA> joinOne = root.join("owlClassA");
            Join<OWLClassJ, OWLClassA> joinTwo = root.join("owlClassA");

            query.select(root).where(cb.equal(
                            joinOne.getAttr("stringAttribute"), "testValueOne"
                    ),
                    cb.equal(joinTwo.getAttr("stringAttribute"), "testValueTwo"));
            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery = "SELECT owlclassj FROM OWLClassJ owlclassj " +
                    "JOIN owlclassj.owlClassA owlclassa_0 JOIN owlclassj.owlClassA owlclassa_1 WHERE " +
                    "owlclassa_0.stringAttribute = :generatedName0 AND owlclassa_1.stringAttribute = :generatedName1";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }

        @Test
        void translateQueryWithNestedJoins() {
            CriteriaQueryImpl<OWLClassG> query = cb.createQuery(OWLClassG.class);
            Root<OWLClassG> root = query.from(OWLClassG.class);
            Join<OWLClassG, OWLClassH> rootJoin = root.join("owlClassH");
            Join<OWLClassH, OWLClassA> embeddedJoin = rootJoin.join("owlClassA");

            query.select(root).where(cb.equal(rootJoin.getAttr("name"), "test"),
                    cb.equal(embeddedJoin.getAttr("stringAttribute"), "test"));
            final String generatedSoqlQuery = query.translateQuery(criteriaParameterFiller);
            final String expectedSoqlQuery = "SELECT owlclassg FROM OWLClassG owlclassg " +
                    "JOIN owlclassg.owlClassH owlclassh_0 JOIN owlclassh_0.owlClassA owlclassa_1 WHERE " +
                    "owlclassh_0.name = :generatedName0 AND owlclassa_1.stringAttribute = :generatedName1";
            assertEquals(expectedSoqlQuery, generatedSoqlQuery);
        }
    }
}
