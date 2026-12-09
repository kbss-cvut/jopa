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
package cz.cvut.kbss.jopa.test.query.runner;

import cz.cvut.kbss.jopa.test.OWLClassA;
import cz.cvut.kbss.jopa.test.OWLClassC;
import cz.cvut.kbss.jopa.test.OWLClassD;
import cz.cvut.kbss.jopa.test.OWLClassJ;
import cz.cvut.kbss.jopa.test.OWLClassM;
import cz.cvut.kbss.jopa.test.OWLClassT;
import cz.cvut.kbss.jopa.test.Vocabulary;
import cz.cvut.kbss.jopa.test.environment.DataAccessor;
import cz.cvut.kbss.jopa.test.environment.Generators;
import cz.cvut.kbss.jopa.test.environment.Quad;
import cz.cvut.kbss.jopa.test.environment.TestEnvironment;
import cz.cvut.kbss.jopa.test.query.QueryTestEnvironment;
import cz.cvut.kbss.jopa.vocabulary.RDF;
import cz.cvut.kbss.ontodriver.model.LangString;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.slf4j.Logger;

import java.net.URI;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.Locale;
import java.util.Set;
import java.util.stream.Collectors;

import static cz.cvut.kbss.jopa.test.environment.util.ContainsSameEntities.containsSameEntities;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.hasItem;
import static org.hamcrest.Matchers.lessThanOrEqualTo;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

public abstract class SoqlRunner extends BaseQueryRunner {

    protected SoqlRunner(Logger logger, DataAccessor dataAccessor) {
        super(logger, dataAccessor);
    }

    @Test
    public void testSimpleFindAll() {
        final List<OWLClassA> expected = QueryTestEnvironment.getData(OWLClassA.class);
        final List<OWLClassA> result = getEntityManager().createQuery("SELECT a FROM OWLClassA a", OWLClassA.class)
                                                         .getResultList();
        assertEquals(expected.size(), result.size());
        for (OWLClassA a : result) {
            assertNotNull(a.getStringAttribute());
            assertTrue(expected.stream().anyMatch(aa -> aa.getUri().equals(a.getUri())));
        }
    }

    @Test
    public void testSimpleCount() {
        final List<OWLClassA> expected = QueryTestEnvironment.getData(OWLClassA.class);
        final Object result = getEntityManager().createQuery("SELECT DISTINCT COUNT(a) FROM OWLClassA a", Integer.class)
                                                .getSingleResult();
        assertEquals(expected.size(), result);
    }

    @Test
    public void testFindByDataPropertyAttribute() {
        final OWLClassA expected = Generators.getRandomItem(QueryTestEnvironment.getData(OWLClassA.class));
        final OWLClassA result = getEntityManager()
                .createQuery("SELECT a FROM OWLClassA a WHERE a.stringAttribute = :str", OWLClassA.class)
                .setParameter("str", expected.getStringAttribute(), "en").getSingleResult();
        assertEquals(expected.getUri(), result.getUri());
        assertEquals(expected.getStringAttribute(), result.getStringAttribute());
        assertEquals(expected.getTypes(), result.getTypes());
    }

    @Test
    public void testFindByDataNotPropertyAttribute() {
        final OWLClassA unexpected = Generators.getRandomItem(QueryTestEnvironment.getData(OWLClassA.class));
        final List<OWLClassA> result = getEntityManager()
                .createQuery("SELECT a FROM OWLClassA a WHERE NOT a.stringAttribute = :str", OWLClassA.class)
                .setParameter("str", unexpected.getStringAttribute(), "en").getResultList();
        for (OWLClassA item : result) {
            assertNotEquals(unexpected.getUri(), item.getUri());
            assertNotEquals(unexpected.getStringAttribute(), item.getStringAttribute());
        }
    }

    @Test
    public void testFindByDataNotPropertyAttributeAndPropertyAttribute() {
        final OWLClassT unexpected = Generators.getRandomItem(QueryTestEnvironment.getData(OWLClassT.class));
        final int intThreshold = QueryTestEnvironment.getData(OWLClassT.class).size() / 2;
        final List<OWLClassT> result = getEntityManager()
                .createQuery("SELECT t FROM OWLClassT t WHERE NOT t.owlClassA = :a AND t.intAttribute < :intAtt",
                        OWLClassT.class)
                .setParameter("a", unexpected.getOwlClassA().getUri())
                .setParameter("intAtt", intThreshold).getResultList();
        assertFalse(result.isEmpty());
        for (OWLClassT item : result) {
            assertNotEquals(unexpected.getUri(), item.getUri());
            assertTrue(intThreshold > item.getIntAttribute());
        }
    }

    @Test
    public void testFindByObjectPropertyAttribute() {
        final OWLClassD expected = Generators.getRandomItem(QueryTestEnvironment.getData(OWLClassD.class));
        final OWLClassD result = getEntityManager()
                .createQuery("SELECT d FROM OWLClassD d WHERE d.owlClassA = :a", OWLClassD.class)
                .setParameter("a", expected.getOwlClassA().getUri()).getSingleResult();
        assertEquals(expected.getUri(), result.getUri());
        assertEquals(expected.getOwlClassA().getUri(), result.getOwlClassA().getUri());
    }

    @Test
    public void testFindByConjunctionOfAttributes() {
        final OWLClassT sample = Generators.getRandomItem(QueryTestEnvironment.getData(OWLClassT.class));
        final List<OWLClassT> result = getEntityManager()
                .createQuery("SELECT t FROM OWLClassT t WHERE t.owlClassA = :a AND t.intAttribute <= :intAtt",
                        OWLClassT.class)
                .setParameter("a", sample.getOwlClassA().getUri())
                .setParameter("intAtt", sample.getIntAttribute()).getResultList();
        assertFalse(result.isEmpty());
        for (OWLClassT item : result) {
            assertEquals(sample.getOwlClassA().getUri(), item.getOwlClassA().getUri());
            assertThat(item.getIntAttribute(), lessThanOrEqualTo(sample.getIntAttribute()));
        }
    }

    @Test
    public void testOrderBy() {
        final List<OWLClassT> expected = QueryTestEnvironment.getData(OWLClassT.class);
        expected.sort(Comparator.comparing(OWLClassT::getIntAttribute));
        final List<OWLClassT> result = getEntityManager()
                .createQuery("SELECT t FROM OWLClassT t ORDER BY t.intAttribute", OWLClassT.class).getResultList();
        assertEquals(expected.size(), result.size());
        for (OWLClassT t : result) {
            assertTrue(expected.stream().anyMatch(tt -> tt.getUri().equals(t.getUri())));
        }
    }

    @Test
    public void testFindByDisjunctionOfAttributes() {
        final OWLClassT sample = Generators.getRandomItem(QueryTestEnvironment.getData(OWLClassT.class));
        final List<OWLClassT> result = getEntityManager()
                .createQuery("SELECT t FROM OWLClassT t WHERE t.owlClassA = :a OR t.intAttribute <= :intAtt",
                        OWLClassT.class)
                .setParameter("a", sample.getOwlClassA().getUri())
                .setParameter("intAtt", sample.getIntAttribute()).getResultList();
        assertFalse(result.isEmpty());
        for (OWLClassT item : result) {
            boolean matches = item.getOwlClassA().getUri().equals(sample.getOwlClassA().getUri());
            matches |= item.getIntAttribute() <= sample.getIntAttribute();
            assertTrue(matches);
        }
    }

    @ParameterizedTest
    @CsvSource({"false,false", "true,false", "false,true", "true,true"})
    public void testAndPrecedesOrWithNegatedPredicates(boolean negateFirst, boolean negateSecond) {
        final List<OWLClassT> expected = QueryTestEnvironment.getData(OWLClassT.class).stream()
                                                             .filter(t -> (negateFirst != (t.getIntAttribute() > 8)) ||
                                                                     (negateSecond != (t.getIntAttribute() > 2)) && t.getIntAttribute() < 5)
                                                             .toList();
        final String soql = "SELECT DISTINCT t FROM OWLClassT t WHERE " + (negateFirst ? "NOT " : "") +
                "t.intAttribute > :first OR " + (negateSecond ? "NOT " : "") +
                "t.intAttribute > :second AND t.intAttribute < :upper";
        final List<OWLClassT> result = getEntityManager().createQuery(soql, OWLClassT.class)
                                                         .setParameter("first", 8).setParameter("second", 2)
                                                         .setParameter("upper", 5)
                                                         .getResultList();
        assertEquals(expected.size(), result.size());
        assertThat(result, containsSameEntities(expected));
    }

    @Test
    public void testParenthesesOverrideDefaultBooleanPrecedence() {
        // (int > :a OR int > :b) AND int > :c resolves to int > :c (c > a, b),
        // which differs from the default grouping int > :a OR (int > :b AND int > :c) == int > :a.
        final int a = 5;
        final int b = 2;
        final int c = 7;
        final List<OWLClassT> expected = QueryTestEnvironment.getData(OWLClassT.class).stream()
                                                             .filter(t -> (t.getIntAttribute() > a ||
                                                                     t.getIntAttribute() > b) &&
                                                                     t.getIntAttribute() > c)
                                                             .toList();
        final List<OWLClassT> result = getEntityManager().createQuery(
                                                                 "SELECT DISTINCT t FROM OWLClassT t WHERE (t.intAttribute > :a OR t.intAttribute > :b) AND t.intAttribute > :c",
                                                                 OWLClassT.class)
                                                         .setParameter("a", a)
                                                         .setParameter("b", b)
                                                         .setParameter("c", c)
                                                         .getResultList();
        assertEquals(expected.size(), result.size());
        assertThat(result, containsSameEntities(expected));
    }

    @Test
    public void testDisjunctionOverSameAttributeReturnsEachMatchingEntityOnce() {
        // Overlapping ranges, so entities in [b, a] match both branches
        final int a = 6;
        final int b = 3;
        final List<OWLClassT> expected = QueryTestEnvironment.getData(OWLClassT.class).stream()
                                                             .filter(t -> t.getIntAttribute() < a ||
                                                                     t.getIntAttribute() > b)
                                                             .toList();
        final List<OWLClassT> result = getEntityManager().createQuery(
                                                                 "SELECT t FROM OWLClassT t WHERE t.intAttribute < :a OR t.intAttribute > :b",
                                                                 OWLClassT.class)
                                                         .setParameter("a", a)
                                                         .setParameter("b", b)
                                                         .getResultList();
        assertEquals(expected.size(), result.size());
        assertThat(result, containsSameEntities(expected));
    }

    @ParameterizedTest
    @CsvSource(value = {
            "OPTIONAL (t.intAttribute > :limit)|0",
            "OPTIONAL (t.intAttribute > :limit AND t.intAttribute > 100)|0",
            "OPTIONAL (t.intAttribute > :limit OR t.intAttribute > 100)|0",
            "OPTIONAL (OPTIONAL (t.intAttribute > :limit))|0",
            "OPTIONAL (t.intAttribute > :limit) OR t.intAttribute > 100|0",
            "t.intAttribute > :limit AND OPTIONAL (t.intAttribute > 100)|6",
            "OPTIONAL (t.intAttribute > 100) AND t.intAttribute > :limit|6"
    }, delimiter = '|')
    public void testOptionalPreservesRequiredMatches(String condition, int minimum) {
        final List<OWLClassT> expected = QueryTestEnvironment.getData(OWLClassT.class).stream()
                                                             .filter(t -> t.getIntAttribute() >= minimum).toList();
        final List<OWLClassT> result = getEntityManager().createQuery(
                "SELECT DISTINCT t FROM OWLClassT t WHERE " + condition, OWLClassT.class)
                                                         .setParameter("limit", 5).getResultList();
        assertEquals(expected.size(), result.size());
        assertThat(result, containsSameEntities(expected));
    }

    @Test
    public void testOptionalIncludesEntitiesWithMissingProperty() throws Exception {
        final URI subject = Generators.generateUri();
        persistTestData(Set.of(new Quad(subject, URI.create(RDF.TYPE),
                URI.create(Vocabulary.C_OWL_CLASS_A))), getEntityManager());
        final Set<URI> expected = getEntityManager().createQuery("SELECT a FROM OWLClassA a", OWLClassA.class)
                                                     .getResultStream().map(OWLClassA::getUri).collect(Collectors.toSet());
        final List<OWLClassA> result = getEntityManager().createQuery(
                "SELECT a FROM OWLClassA a WHERE OPTIONAL (a.stringAttribute = :value)", OWLClassA.class)
                                                       .setParameter("value", "unmatched-value", "en").getResultList();
        assertEquals(expected.size(), result.size());
        assertEquals(expected, result.stream().map(OWLClassA::getUri).collect(Collectors.toSet()));
        assertTrue(result.stream().anyMatch(a -> a.getUri().equals(subject)));
    }

    @Test
    public void testOptionalGraphPreservesEntitiesWithoutNamedGraphMatch() throws Exception {
        final URI graph = Generators.generateUri();
        final OWLClassA sample = QueryTestEnvironment.getData(OWLClassA.class).getFirst();
        persistTestData(Set.of(new Quad(sample.getUri(), URI.create(Vocabulary.P_A_STRING_ATTRIBUTE),
                sample.getStringAttribute(), "en", graph)), getEntityManager());
        try {
            final List<OWLClassA> expected = getEntityManager().createQuery("SELECT a FROM OWLClassA a", OWLClassA.class)
                                                             .getResultList();
            final List<OWLClassA> result = getEntityManager().createQuery(
                    "SELECT a FROM OWLClassA a WHERE OPTIONAL (GRAPH :graph (a.stringAttribute = :value))",
                    OWLClassA.class).setParameter("graph", graph)
                                                           .setParameter("value", sample.getStringAttribute(), "en")
                                                           .getResultList();
            assertEquals(expected.size(), result.size());
            assertThat(result, containsSameEntities(expected));
        } finally {
            dataAccessor.clear(Set.of(graph), getEntityManager());
        }
    }

    @Test
    public void testFindByAttributeMatchedInNamedGraph() throws Exception {
        // A fresh instance whose type is in the default graph but whose attribute lives only in the named graph
        final URI subject = Generators.generateUri();
        final URI graph = Generators.generateUri();
        final String graphValue = "named-graph-only-value";
        persistTestData(Set.of(
                new Quad(subject, URI.create(RDF.TYPE), URI.create(Vocabulary.C_OWL_CLASS_A)),
                new Quad(subject, URI.create(Vocabulary.P_A_STRING_ATTRIBUTE), graphValue, "en", graph)
        ), getEntityManager());

        final List<OWLClassA> result = getEntityManager().createQuery(
                                                                 "SELECT a FROM OWLClassA a WHERE GRAPH <" + graph + "> (a.stringAttribute = :value)",
                                                                 OWLClassA.class)
                                                         .setParameter("value", graphValue, "en")
                                                         .getResultList();
        assertEquals(1, result.size());
        assertEquals(subject, result.getFirst().getUri());

        // The value is only present in the named graph, so targeting a different graph yields nothing
        final List<OWLClassA> otherGraphResult = getEntityManager().createQuery(
                                                                           "SELECT a FROM OWLClassA a WHERE GRAPH <" + Generators.generateUri() + "> (a.stringAttribute = :value)",
                                                                           OWLClassA.class)
                                                                   .setParameter("value", graphValue, "en")
                                                                   .getResultList();
        assertTrue(otherGraphResult.isEmpty());
    }

    @Test
    public void testRepeatedPathRangeAndNestedPathWithOrdering() {
        final List<OWLClassT> instances = QueryTestEnvironment.getData(OWLClassT.class);
        final OWLClassA sample = instances.get(2).getOwlClassA();
        final List<OWLClassT> expected = instances.stream()
                                                  .filter(t -> t.getIntAttribute() >= 2 && t.getIntAttribute() < 8 &&
                                                          t.getOwlClassA().getUri().equals(sample.getUri()))
                                                  .sorted(Comparator.comparing(OWLClassT::getIntAttribute).reversed())
                                                  .toList();
        final List<OWLClassT> result = getEntityManager().createQuery(
                                                                 "SELECT t FROM OWLClassT t WHERE t.intAttribute >= :lower AND t.intAttribute < :upper " +
                                                                         "AND t.owlClassA.stringAttribute = :value ORDER BY t.intAttribute DESC", OWLClassT.class)
                                                         .setParameter("lower", 2).setParameter("upper", 8)
                                                         .setParameter("value", sample.getStringAttribute(), "en")
                                                         .getResultList();
        assertEquals(expected.stream().map(OWLClassT::getUri).toList(),
                result.stream().map(OWLClassT::getUri).toList());
    }

    @Test
    public void testNegationIncludesEntitiesWithMissingProperty() throws Exception {
        final URI missingPropertySubject = Generators.generateUri();
        persistTestData(Set.of(new Quad(missingPropertySubject, URI.create(RDF.TYPE),
                URI.create(Vocabulary.C_OWL_CLASS_A))), getEntityManager());
        final List<OWLClassA> instances = QueryTestEnvironment.getData(OWLClassA.class);
        final OWLClassA excluded = instances.getFirst();
        final Set<URI> expected = instances.stream().map(OWLClassA::getUri)
                                           .filter(uri -> !uri.equals(excluded.getUri())).collect(Collectors.toSet());
        expected.add(missingPropertySubject);
        final List<OWLClassA> result = getEntityManager().createQuery(
                                                                 "SELECT a FROM OWLClassA a WHERE NOT a.stringAttribute = :excluded", OWLClassA.class)
                                                         .setParameter("excluded", excluded.getStringAttribute(), "en")
                                                         .getResultList();
        assertEquals(expected.size(), result.size());
        assertEquals(expected, result.stream().map(OWLClassA::getUri).collect(Collectors.toSet()));
    }

    @Test
    public void testMultipleNegationsAreEvaluatedIndependently() {
        // NOT int > :first AND NOT int > :second must mean (int <= first AND int <= second),
        // i.e. two independent FILTER NOT EXISTS, not NOT(int > first AND int > second).
        final int first = 2;
        final int second = 8;
        final List<OWLClassT> expected = QueryTestEnvironment.getData(OWLClassT.class).stream()
                                                             .filter(t -> t.getIntAttribute() <= first &&
                                                                     t.getIntAttribute() <= second)
                                                             .toList();
        final List<OWLClassT> result = getEntityManager().createQuery(
                                                                 "SELECT t FROM OWLClassT t WHERE NOT t.intAttribute > :first AND NOT t.intAttribute > :second",
                                                                 OWLClassT.class)
                                                         .setParameter("first", first)
                                                         .setParameter("second", second)
                                                         .getResultList();
        assertEquals(expected.size(), result.size());
        assertThat(result, containsSameEntities(expected));
    }

    @Test
    public void testJoinAndNestedPathNegationReturnCompleteResultSet() {
        final List<OWLClassT> instances = QueryTestEnvironment.getData(OWLClassT.class);
        final OWLClassA excluded = instances.getFirst().getOwlClassA();
        final List<OWLClassT> expected = instances.stream()
                                                  .filter(t -> t.getIntAttribute() < 5 && !t.getOwlClassA().getUri()
                                                                                            .equals(excluded.getUri()))
                                                  .toList();
        final List<OWLClassT> result = getEntityManager().createQuery(
                                                                 "SELECT t FROM OWLClassT t JOIN t.owlClassA a WHERE t.intAttribute < :upper " +
                                                                         "AND NOT a.stringAttribute = :excluded", OWLClassT.class)
                                                         .setParameter("upper", 5)
                                                         .setParameter("excluded", excluded.getStringAttribute(), "en")
                                                         .getResultList();
        assertEquals(expected.size(), result.size());
        assertThat(result, containsSameEntities(expected));
    }

    @Test
    public void testFindByTransitiveAttributeValue() {
        final OWLClassD expected = Generators.getRandomItem(QueryTestEnvironment.getData(OWLClassD.class));
        final OWLClassD result = getEntityManager()
                .createQuery("SELECT d FROM OWLClassD d WHERE d.owlClassA.stringAttribute = :stringAtt",
                        OWLClassD.class)
                .setParameter("stringAtt", expected.getOwlClassA().getStringAttribute(), "en").getSingleResult();
        assertEquals(expected.getUri(), result.getUri());
        assertEquals(expected.getOwlClassA().getUri(), result.getOwlClassA().getUri());
    }

    @Test
    public void testFindByAttributeInValues() {
        final List<OWLClassA> aInstances = QueryTestEnvironment.getData(OWLClassA.class);
        final List<OWLClassA> matching;
        if (Generators.randomBoolean()) {
            matching = aInstances.subList(0, aInstances.size() / 2);
        } else {
            matching = aInstances.subList(aInstances.size() / 2, aInstances.size());
        }
        final List<OWLClassD> expected = QueryTestEnvironment.getData(OWLClassD.class).stream()
                                                             .filter(d -> matching.stream().anyMatch(
                                                                     a -> d.getOwlClassA().getUri().equals(a.getUri())))
                                                             .collect(Collectors.toList());
        final List<OWLClassD> result =
                getEntityManager().createQuery("SELECT d FROM OWLClassD d WHERE d.owlClassA IN :aInstances",
                                          OWLClassD.class)
                                  .setParameter("aInstances", matching)
                                  .getResultList();
        assertThat(result, containsSameEntities(expected));
    }

    /**
     * Bug #135
     */
    @Test
    public void testJoinOnPluralAttribute() {
        final List<OWLClassJ> jInstances = QueryTestEnvironment.getData(OWLClassJ.class);
        final OWLClassJ matching = Generators.getRandomItem(jInstances);
        final Set<LangString> stringSet =
                matching.getOwlClassA().stream()
                        .map(a -> new LangString(a.getStringAttribute(), TestEnvironment.PERSISTENCE_LANGUAGE))
                        .collect(Collectors.toSet());

        final List<OWLClassJ> result = getEntityManager().createQuery(
                                                                 "SELECT j FROM OWLClassJ j WHERE j.owlClassA.stringAttribute IN :stringSet", OWLClassJ.class)
                                                         .setParameter("stringSet", stringSet).getResultList();
        assertFalse(result.isEmpty());
        assertTrue(result.stream().anyMatch(j -> j.getUri().equals(matching.getUri())));
    }

    /**
     * Enhancement #138
     */
    @Test
    public void testSelectByIdentifier() {
        final OWLClassA instance = Generators.getRandomItem(QueryTestEnvironment.getData(OWLClassA.class));
        final OWLClassA result =
                getEntityManager().createQuery("SELECT a FROM OWLClassA a WHERE a.uri = :uri", OWLClassA.class)
                                  .setParameter("uri", instance.getUri())
                                  .getSingleResult();
        assertNotNull(result);
        assertEquals(instance.getUri(), result.getUri());
    }

    @Test
    public void testSelectByLikeWithUppercase() {
        final OWLClassA instance = Generators.getRandomItem(QueryTestEnvironment.getData(OWLClassA.class));
        final List<OWLClassA> result =
                getEntityManager().createQuery("SELECT a FROM OWLClassA a WHERE UPPER(a.stringAttribute) LIKE :value",
                                          OWLClassA.class)
                                  .setParameter("value", instance.getStringAttribute().substring(0, 3)
                                                                 .toUpperCase(Locale.ROOT) + "%")
                                  .getResultList();
        assertFalse(result.isEmpty());
        assertThat(result, hasItem(instance));
    }

    @Test
    public void testSelectByAbsoluteValueOfAnInteger() {
        final List<OWLClassM> instances = QueryTestEnvironment.getData(OWLClassM.class);
        final int value = Math.abs(Generators.randomInt());
        final List<OWLClassM> matching = instances.stream().filter(m -> Math.abs(m.getIntAttribute()) <= value)
                                                  .toList();
        final List<OWLClassM> result = getEntityManager().createQuery("SELECT m FROM OWLClassM m WHERE ABS(m.intAttribute) <= :value", OWLClassM.class)
                                                         .setParameter("value", value)
                                                         .getResultList();
        assertEquals(matching.size(), result.size());
        matching.forEach(m -> assertTrue(result.stream().anyMatch(rm -> rm.getKey().equals(m.getKey()))));
    }

    /**
     * Enhancement #335
     */
    @Test
    public void testSelectByMemberOfRdfContainer() {
        final OWLClassC cInstance = new OWLClassC(Generators.generateUri());
        final List<OWLClassA> aInstances = QueryTestEnvironment.getData(OWLClassA.class);
        cInstance.setRdfBag(new ArrayList<>(aInstances.subList(2, aInstances.size() - 1)));
        getEntityManager().getTransaction().begin();
        getEntityManager().persist(cInstance);
        getEntityManager().getTransaction().commit();
        final List<OWLClassC> result = getEntityManager().createQuery("SELECT c FROM OWLClassC c WHERE :a MEMBER OF c.rdfBag", OWLClassC.class)
                                                         .setParameter("a", cInstance.getRdfBag().iterator().next())
                                                         .getResultList();
        assertFalse(result.isEmpty());
        assertTrue(result.stream().anyMatch(c -> c.getUri().equals(cInstance.getUri())));
    }

    @Test
    public void testSupportUsingToSpecifyDefaultGraph() throws Exception {
        final URI context = Generators.generateUri();
        final URI subject = Generators.generateUri();
        persistTestData(Set.of(
                new Quad(subject, URI.create(RDF.TYPE), URI.create(Vocabulary.C_OWL_CLASS_A), context),
                new Quad(subject, URI.create(Vocabulary.P_A_STRING_ATTRIBUTE), "String attribute value", context)
        ), getEntityManager());

        try {
            final List<OWLClassA> result = getEntityManager().createQuery("SELECT a FROM OWLClassA a USING :context", OWLClassA.class)
                                                             .setParameter("context", context).getResultList();
            assertEquals(1, result.size());
            assertEquals(subject, result.getFirst().getUri());
            assertEquals("String attribute value", result.getFirst().getStringAttribute());
        } finally {
            dataAccessor.clear(Set.of(context), getEntityManager());
        }
    }
}
