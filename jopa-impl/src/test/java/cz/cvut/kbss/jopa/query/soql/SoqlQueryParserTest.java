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

import cz.cvut.kbss.jopa.environment.Vocabulary;
import cz.cvut.kbss.jopa.environment.utils.MetamodelMocks;
import cz.cvut.kbss.jopa.exception.SoqlException;
import cz.cvut.kbss.jopa.model.MetamodelImpl;
import cz.cvut.kbss.jopa.model.SequencesVocabulary;
import cz.cvut.kbss.jopa.model.query.Parameter;
import cz.cvut.kbss.jopa.query.QueryHolder;
import cz.cvut.kbss.jopa.query.QueryParser;
import cz.cvut.kbss.jopa.query.parameter.ParameterValueFactory;
import cz.cvut.kbss.jopa.query.sparql.Sparql12QueryParser;
import cz.cvut.kbss.jopa.sessions.UnitOfWork;
import cz.cvut.kbss.jopa.utils.Configuration;
import cz.cvut.kbss.jopa.utils.IdentifierTransformer;
import cz.cvut.kbss.jopa.vocabulary.RDF;
import cz.cvut.kbss.jopa.vocabulary.RDFS;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.api.parallel.Execution;
import org.junit.jupiter.api.parallel.ExecutionMode;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;

import java.util.regex.Pattern;

import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.containsString;
import static org.hamcrest.Matchers.equalToCompressingWhiteSpace;
import static org.hamcrest.Matchers.matchesPattern;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
@Execution(ExecutionMode.CONCURRENT)
public class SoqlQueryParserTest {

    @Mock
    private MetamodelImpl metamodel;

    private QueryParser sut;

    @BeforeEach
    void setUp() throws Exception {
        MetamodelMocks mocks = new MetamodelMocks();
        mocks.setMocks(metamodel);
        final UnitOfWork uow = mock(UnitOfWork.class);
        when(uow.getConfiguration()).thenReturn(new Configuration());
        when(uow.getMetamodel()).thenReturn(metamodel);
        when(uow.isEntityType(any())).thenAnswer(inv -> metamodel.isEntityType(inv.getArgument(0)));
        final QueryParser qp = new Sparql12QueryParser(new ParameterValueFactory(uow));
        this.sut = new SoqlQueryParser(qp, metamodel);
    }

    @Test
    public void testParseFindAllQuery() {
        final String soqlQuery = "SELECT p FROM Person p";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(1, holder.getParameters().size());
    }

    @Test
    public void testParseDistinctFindAllQuery() {
        final String soqlQuery = "SELECT DISTINCT p FROM Person p";
        final String expectedSparqlQuery =
                "SELECT DISTINCT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(1, holder.getParameters().size());
    }

    @Test
    public void testParseCountQuery() {
        final String soqlQuery = "SELECT COUNT(p) FROM Person p";
        final String expectedSparqlQuery =
                "SELECT (COUNT(?x) AS ?count) WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(2, holder.getParameters().size());
    }

    @Test
    public void testParseDistinctCountQuery() {
        final String soqlQuery = "SELECT DISTINCT COUNT(p) FROM Person p";
        final String expectedSparqlQuery =
                "SELECT DISTINCT (COUNT(?x) AS ?count) WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(2, holder.getParameters().size());
    }

    @Test
    void testParseCountDistinctQuery() {
        final String soqlQuery = "SELECT COUNT(DISTINCT p) FROM Person p";
        final String expectedSparqlQuery =
                "SELECT (COUNT(DISTINCT ?x) AS ?count) WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(2, holder.getParameters().size());
    }

    @Test
    public void testParseFindAllOWLClassAQuery() {
        final String soqlQuery = "SELECT a FROM OWLClassA a";
        final String expectedSparqlQuery = "SELECT ?x WHERE { ?x a <" + Vocabulary.c_OwlClassA + "> . }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(1, holder.getParameters().size());
    }

    @Test
    public void testParseFindOneQuery() {
        final String soqlQuery = "SELECT p FROM Person p WHERE p.username = :uname";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x " + strUri(Vocabulary.p_p_username) + " ?uname . }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(2, holder.getParameters().size());
    }

    @Test
    public void testParseFindOneLikeQuery() {
        final String soqlQuery = "SELECT p FROM Person p WHERE p.username LIKE :username";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x " + strUri(Vocabulary.p_p_username) + " ?pUsername . FILTER (REGEX(?pUsername, ?username)) }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(3, holder.getParameters().size());
    }

    @Test
    public void testParseFindOneJoinedQuery() {
        final String soqlQuery = "SELECT p FROM Person p WHERE p.phone.number = :phoneNumber";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x <" + Vocabulary.p_p_hasPhone + "> ?phone . ?phone <" + Vocabulary.p_p_phoneNumber + "> ?phoneNumber . }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(3, holder.getParameters().size());
    }

    @Test
    public void testParseFindMultipleJoinedQuery() {
        final String soqlQuery = "SELECT g FROM OWLClassG g WHERE g.owlClassH.owlClassA.stringAttribute = :d";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a <" + Vocabulary.c_OwlClassG + "> . ?x <" + Vocabulary.p_g_hasH + "> ?owlClassH . ?owlClassH <" + Vocabulary.p_h_hasA + "> ?owlClassA . ?owlClassA <" + Vocabulary.p_a_stringAttribute + "> ?d . }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(4, holder.getParameters().size());
    }

    @Test
    public void testParseFindMultipleJoinedQueryFilter() {
        final String soqlQuery = "SELECT g FROM OWLClassG g WHERE g.owlClassH.owlClassA.stringAttribute > :str";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a <" + Vocabulary.c_OwlClassG + "> . ?x <" + Vocabulary.p_g_hasH + "> ?owlClassH . ?owlClassH <" + Vocabulary.p_h_hasA + "> ?owlClassA . ?owlClassA <" + Vocabulary.p_a_stringAttribute + "> ?gOwlClassHOwlClassAStringAttribute . FILTER (?gOwlClassHOwlClassAStringAttribute > ?str) }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(5, holder.getParameters().size());
    }

    @Test
    public void testParseFindOneOrderByQuery() {
        final String soqlQuery = "SELECT p FROM Person p WHERE p.age > :age ORDER BY p.age DESC";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } ORDER BY DESC(?pAge) ";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(3, holder.getParameters().size());
    }

    @Test
    public void testParseFindOneOrderByNotInWhereQuery() {
        final String soqlQuery = "SELECT p FROM Person p WHERE p.age > :age ORDER BY p.username DESC";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x " + strUri(Vocabulary.p_p_username) + " ?username . ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } ORDER BY DESC(?username) ";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(4, holder.getParameters().size());
    }

    @Test
    public void testParseFindOneGroupByQuery() {
        final String soqlQuery = "SELECT p FROM Person p WHERE p.age > :age GROUP BY p.age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } GROUP BY ?pAge ";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(3, holder.getParameters().size());
    }

    @Test
    public void testParseFindOneGroupByNotInWhereQuery() {
        final String soqlQuery = "SELECT p FROM Person p WHERE p.age > :age GROUP BY p.gender";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x <" + Vocabulary.p_p_gender + "> ?gender . ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } GROUP BY ?gender ";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(4, holder.getParameters().size());
    }

    @Test
    public void testParseFindByOneNotQuery() {
        final String soqlQuery = "SELECT p FROM Person p WHERE NOT p.username = :username";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(2, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleAndQuery() {
        final String soqlQuery = "SELECT p FROM Person p WHERE p.username = :username AND p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x " + strUri(Vocabulary.p_p_username) + " ?username . ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(4, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleNotAndQuery() {
        final String soqlQuery = "SELECT p FROM Person p WHERE NOT p.username = :username AND p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) FILTER NOT EXISTS { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(4, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleAndNotQuery() {
        final String soqlQuery = "SELECT p FROM Person p WHERE p.username = :username AND NOT p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x " + strUri(Vocabulary.p_p_username) + " ?username . FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(4, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleNotAndNotQuery() {
        final String soqlQuery = "SELECT p FROM Person p WHERE NOT p.username = :username AND NOT p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(4, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleOrQuery() {
        final String soqlQuery = "SELECT p FROM Person p WHERE p.phone.number = :phoneNumber OR p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . { ?x <" + Vocabulary.p_p_hasPhone + "> ?phone . ?phone <" + Vocabulary.p_p_phoneNumber + "> ?phoneNumber . } UNION { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(5, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleNotOrQuery() {
        final String soqlQuery = "SELECT p FROM Person p WHERE NOT p.username = :username OR p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } } UNION { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(4, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleOrNotQuery() {
        final String soqlQuery = "SELECT p FROM Person p WHERE p.username = :username OR NOT p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } UNION { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(4, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleNotOrNotQuery() {
        final String soqlQuery = "SELECT p FROM Person p WHERE NOT p.username = :username OR NOT p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } } UNION { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(4, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleOrOrderByNotInWhereQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE p.age > :age OR p.gender = :gender ORDER BY p.username DESC";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x " + strUri(Vocabulary.p_p_username) + " ?username . { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } UNION { ?x <" + Vocabulary.p_p_gender + "> ?gender . } } ORDER BY DESC(?username) ";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(5, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleOrGroupByNotInWhereQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE p.age > :age OR p.gender = :gender GROUP BY p.username DESC";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x " + strUri(Vocabulary.p_p_username) + " ?username . { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } UNION { ?x <" + Vocabulary.p_p_gender + "> ?gender . } } GROUP BY ?username ";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(5, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleAndOrQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE p.phone.number = :phoneNumber AND p.gender = :gender OR p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . { ?x <" + Vocabulary.p_p_hasPhone + "> ?phone . ?phone <" + Vocabulary.p_p_phoneNumber + "> ?phoneNumber . ?x <" + Vocabulary.p_p_gender + "> ?gender . } UNION { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(6, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleNotAndOrQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE NOT p.phone.number = :phoneNumber AND p.gender = :gender OR p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . { ?x <" + Vocabulary.p_p_gender + "> ?gender . FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_hasPhone + "> ?phone . ?phone <" + Vocabulary.p_p_phoneNumber + "> ?phoneNumber . } } UNION { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(6, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleAndNotOrQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE p.phone.number = :phoneNumber AND NOT p.gender = :gender OR p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . { ?x <" + Vocabulary.p_p_hasPhone + "> ?phone . ?phone <" + Vocabulary.p_p_phoneNumber + "> ?phoneNumber . FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_gender + "> ?gender . } } UNION { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(6, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleAndOrNotQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE p.phone.number = :phoneNumber AND p.gender = :gender OR NOT p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . { ?x <" + Vocabulary.p_p_hasPhone + "> ?phone . ?phone <" + Vocabulary.p_p_phoneNumber + "> ?phoneNumber . ?x <" + Vocabulary.p_p_gender + "> ?gender . } UNION { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(6, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleNotAndNotOrQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE NOT p.username = :username AND NOT p.gender = :gender OR p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_gender + "> ?gender . } } UNION { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(5, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleAndNotOrNotQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE p.username = :username AND NOT p.gender = :gender OR NOT p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . { ?x " + strUri(Vocabulary.p_p_username) + " ?username . FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_gender + "> ?gender . } } UNION { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(5, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleNotAndOrNotQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE NOT p.username = :username AND p.gender = :gender OR NOT p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . { ?x <" + Vocabulary.p_p_gender + "> ?gender . FILTER NOT EXISTS { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } } UNION { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(5, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleAndAndQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE p.username = :username AND p.gender = :gender AND p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x " + strUri(Vocabulary.p_p_username) + " ?username . ?x <" + Vocabulary.p_p_gender + "> ?gender . ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(5, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleNotAndAndQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE NOT p.username = :username AND p.gender = :gender AND p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x <" + Vocabulary.p_p_gender + "> ?gender . ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) FILTER NOT EXISTS { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(5, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleAndNotAndQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE p.username = :username AND NOT p.gender = :gender AND p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x " + strUri(Vocabulary.p_p_username) + " ?username . ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_gender + "> ?gender . } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(5, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleAndAndNotQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE p.username = :username AND p.gender = :gender AND NOT p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x " + strUri(Vocabulary.p_p_username) + " ?username . ?x <" + Vocabulary.p_p_gender + "> ?gender . FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(5, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleNotAndNotAndQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE NOT p.username = :username AND NOT p.gender = :gender AND p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x " + strUri(Vocabulary.p_p_age) + " ?pAge . FILTER (?pAge > ?age) FILTER NOT EXISTS { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_gender + "> ?gender . } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(5, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleAndNotAndNotQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE p.username = :username AND NOT p.gender = :gender AND NOT p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x " + strUri(Vocabulary.p_p_username) + " ?username . FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_gender + "> ?gender . } FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(5, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleNotAndAndNotQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE NOT p.username = :username AND p.gender = :gender AND NOT p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x <" + Vocabulary.p_p_gender + "> ?gender . FILTER NOT EXISTS { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(5, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleNotAndNotAndNotQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE NOT p.username = :username AND NOT p.gender = :gender AND NOT p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_gender + "> ?gender . } FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(5, holder.getParameters().size());
    }

    @ParameterizedTest
    @CsvSource(value = {
            "OPTIONAL (p.age > :age);OPTIONAL { AGE_BGP FILTER (?pAge > ?age) }",
            "p.age > :age AND OPTIONAL (p.age > :other);AGE_BGP OPTIONAL { AGE_BGP FILTER (?pAge > ?other) } FILTER (?pAge > ?age)",
            "OPTIONAL (p.age > :age) AND p.age > :other;OPTIONAL { AGE_BGP FILTER (?pAge > ?age) } AGE_BGP FILTER (?pAge > ?other)",
            "OPTIONAL (p.age > :age AND p.age > :other);OPTIONAL { AGE_BGP FILTER (?pAge > ?age && ?pAge > ?other) }",
            "OPTIONAL (p.age > :age OR p.age > :other);OPTIONAL { AGE_BGP FILTER (?pAge > ?age || ?pAge > ?other) }",
            "OPTIONAL (OPTIONAL (p.age > :age));OPTIONAL { OPTIONAL { AGE_BGP FILTER (?pAge > ?age) } }",
            "GRAPH :g (OPTIONAL (p.age > :age));GRAPH ?g { OPTIONAL { AGE_BGP FILTER (?pAge > ?age) } }",
            "OPTIONAL (GRAPH :g (p.age > :age));OPTIONAL { GRAPH ?g { AGE_BGP FILTER (?pAge > ?age) } }",
            "NOT OPTIONAL (p.age > :age);FILTER NOT EXISTS { OPTIONAL { AGE_BGP FILTER (?pAge > ?age) } }",
            "OPTIONAL (p.age > :age) OR p.age > :other;{ ROOT OPTIONAL { AGE_BGP FILTER (?pAge > ?age) } } UNION { AGE_BGP FILTER (?pAge > ?other) }",
            "OPTIONAL (NOT p.age > :age);OPTIONAL { FILTER NOT EXISTS { AGE_BGP FILTER (?pAge > ?age) } }"
    }, delimiter = ';')
    void parseQuerySupportsOptional(String condition, String expectedBody) {
        final String root = "?x a " + strUri(Vocabulary.c_Person) + " . ";
        final String age = "?x " + strUri(Vocabulary.p_p_age) + " ?pAge . ";
        parseAndAssertEquality("SELECT ?x WHERE { " + root + expectedBody.replace("ROOT ", root)
                                                                         .replace("AGE_BGP ", age) + " }",
                "SELECT p FROM Person p WHERE " + condition);
        assertNotNull(sut.parseQuery("SELECT p FROM Person p WHERE " + condition).getParameter("age"));
    }

    @ParameterizedTest
    @CsvSource(value = {
            "SERVICE :endpoint (p.age > :age);SERVICE ?endpoint { AGE_BGP FILTER (?pAge > ?age) }",
            "SERVICE SILENT :endpoint (p.age > :age);SERVICE SILENT ?endpoint { AGE_BGP FILTER (?pAge > ?age) }",
            "SERVICE <http://example.org/sparql> (p.age > :age);SERVICE <http://example.org/sparql> { AGE_BGP FILTER (?pAge > ?age) }",
            "SERVICE SILENT <http://example.org/sparql> (p.age > :age);SERVICE SILENT <http://example.org/sparql> { AGE_BGP FILTER (?pAge > ?age) }",
            "p.age > :age AND SERVICE :endpoint (p.age > :other);AGE_BGP SERVICE ?endpoint { AGE_BGP FILTER (?pAge > ?other) } FILTER (?pAge > ?age)",
            "SERVICE :endpoint (p.age > :age) AND p.age > :other;SERVICE ?endpoint { AGE_BGP FILTER (?pAge > ?age) } AGE_BGP FILTER (?pAge > ?other)",
            "SERVICE :endpoint (p.age > :age AND p.age > :other);SERVICE ?endpoint { AGE_BGP FILTER (?pAge > ?age && ?pAge > ?other) }",
            "SERVICE SILENT :endpoint (p.age > :age OR p.age > :other);SERVICE SILENT ?endpoint { AGE_BGP FILTER (?pAge > ?age || ?pAge > ?other) }",
            "SERVICE :endpoint (SERVICE SILENT :inner (p.age > :age));SERVICE ?endpoint { SERVICE SILENT ?inner { AGE_BGP FILTER (?pAge > ?age) } }",
            "SERVICE :endpoint (GRAPH :g (p.age > :age));SERVICE ?endpoint { GRAPH ?g { AGE_BGP FILTER (?pAge > ?age) } }",
            "GRAPH :g (SERVICE SILENT :endpoint (p.age > :age));GRAPH ?g { SERVICE SILENT ?endpoint { AGE_BGP FILTER (?pAge > ?age) } }",
            "OPTIONAL (SERVICE :endpoint (p.age > :age));OPTIONAL { SERVICE ?endpoint { AGE_BGP FILTER (?pAge > ?age) } }",
            "SERVICE :endpoint (OPTIONAL (p.age > :age));SERVICE ?endpoint { OPTIONAL { AGE_BGP FILTER (?pAge > ?age) } }",
            "NOT SERVICE SILENT :endpoint (p.age > :age);FILTER NOT EXISTS { SERVICE SILENT ?endpoint { AGE_BGP FILTER (?pAge > ?age) } }",
            "SERVICE :endpoint (p.age > :age) OR p.age > :other;{ SERVICE ?endpoint { AGE_BGP FILTER (?pAge > ?age) } } UNION { AGE_BGP FILTER (?pAge > ?other) }"
    }, delimiter = ';')
    void parseQuerySupportsService(String condition, String expectedBody) {
        final String root = "?x a " + strUri(Vocabulary.c_Person) + " . ";
        final String age = "?x " + strUri(Vocabulary.p_p_age) + " ?pAge . ";
        parseAndAssertEquality("SELECT ?x WHERE { " + root + expectedBody.replace("AGE_BGP ", age) + " }",
                "SELECT p FROM Person p WHERE " + condition);
        final QueryHolder holder = sut.parseQuery("SELECT p FROM Person p WHERE " + condition);
        assertNotNull(holder.getParameter("age"));
        if (condition.contains(":endpoint")) {
            assertNotNull(holder.getParameter("endpoint"));
        }
    }

    @ParameterizedTest
    @CsvSource(value = {
            "SERVICE (p.age > :age)",
            "SERVICE :endpoint ()",
            "SERVICE SILENT SILENT :endpoint (p.age > :age)",
            "SERVICE p.age (p.age > :age)"
    })
    void parseQueryRejectsInvalidService(String condition) {
        assertThrows(SoqlException.class, () -> sut.parseQuery("SELECT p FROM Person p WHERE " + condition));
    }

    @Test
    public void testParseFindByGraphWithParameterTarget() {
        final String soqlQuery = "SELECT p FROM Person p WHERE GRAPH :g (p.username = :username)";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . GRAPH ?g { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertNotNull(holder.getParameter("g"));
        assertNotNull(holder.getParameter("username"));
    }

    @Test
    public void testParseFindByGraphWithIriTarget() {
        final String soqlQuery = "SELECT p FROM Person p WHERE GRAPH <http://example.org/graph> (p.age > :age)";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . GRAPH <http://example.org/graph> { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } }";
        parseAndAssertEquality(expectedSparqlQuery, soqlQuery);
    }

    @Test
    public void testParseFindByPredicateConjoinedWithGraph() {
        final String soqlQuery = "SELECT p FROM Person p WHERE p.gender = :gender AND GRAPH :g (p.username = :username)";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x <" + Vocabulary.p_p_gender + "> ?gender . GRAPH ?g { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } }";
        parseAndAssertEquality(expectedSparqlQuery, soqlQuery);
    }

    @Test
    public void testParseFindByGraphAsDisjunctionBranch() {
        final String soqlQuery = "SELECT p FROM Person p WHERE p.gender = :gender OR GRAPH :g (p.username = :username)";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . { ?x <" + Vocabulary.p_p_gender + "> ?gender . } UNION { GRAPH ?g { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } } }";
        parseAndAssertEquality(expectedSparqlQuery, soqlQuery);
    }

    @Test
    public void testParseFindByGraphWithCompoundBody() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE GRAPH :g (p.username = :username AND p.age > :age)";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . GRAPH ?g { ?x " + strUri(Vocabulary.p_p_username) + " ?username . ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } }";
        parseAndAssertEquality(expectedSparqlQuery, soqlQuery);
    }

    @Test
    public void testParseFindByGraphWithDisjunctiveBody() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE GRAPH :g (p.gender = :gender OR p.age > :age)";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . GRAPH ?g { { ?x <" + Vocabulary.p_p_gender + "> ?gender . } UNION { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } } }";
        parseAndAssertEquality(expectedSparqlQuery, soqlQuery);
    }

    @Test
    public void testParseFindByNestedGraph() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE GRAPH :g (GRAPH :g2 (p.username = :username))";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . GRAPH ?g { GRAPH ?g2 { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } } }";
        parseAndAssertEquality(expectedSparqlQuery, soqlQuery);
    }

    @Test
    public void testParseFindByNegatedGraph() {
        final String soqlQuery = "SELECT p FROM Person p WHERE NOT GRAPH :g (p.username = :username)";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { GRAPH ?g { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } } }";
        parseAndAssertEquality(expectedSparqlQuery, soqlQuery);
    }

    @Test
    public void testParseFindByConjunctionWithParenthesizedDisjunction() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE p.username = :username AND (p.gender = :gender OR p.age > :age)";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x " + strUri(Vocabulary.p_p_username) + " ?username . { ?x <" + Vocabulary.p_p_gender + "> ?gender . } UNION { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } }";
        parseAndAssertEquality(expectedSparqlQuery, soqlQuery);
    }

    @Test
    public void testParseFindByParenthesizedDisjunctionConjoinedWithPredicate() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE (p.username = :username OR p.gender = :gender) AND p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } UNION { ?x <" + Vocabulary.p_p_gender + "> ?gender . } ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) }";
        parseAndAssertEquality(expectedSparqlQuery, soqlQuery);
    }

    @Test
    public void testParseFindByNegatedParenthesizedDisjunction() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE NOT (p.username = :username OR p.gender = :gender)";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } UNION { ?x <" + Vocabulary.p_p_gender + "> ?gender . } } }";
        parseAndAssertEquality(expectedSparqlQuery, soqlQuery);
    }

    @Test
    public void testParseFindByRedundantParenthesesAroundSinglePredicate() {
        final String soqlQuery = "SELECT p FROM Person p WHERE ((p.username = :username))";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x " + strUri(Vocabulary.p_p_username) + " ?username . }";
        parseAndAssertEquality(expectedSparqlQuery, soqlQuery);
    }

    @Test
    public void testParseFindByParenthesizedDisjunctionsOnBothSidesOfConjunction() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE (p.username = :username OR p.gender = :gender) AND (p.age > :age OR p.username = :username2)";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } UNION { ?x <" + Vocabulary.p_p_gender + "> ?gender . } { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } UNION { ?x " + strUri(Vocabulary.p_p_username) + " ?username2 . } }";
        parseAndAssertEquality(expectedSparqlQuery, soqlQuery);
    }

    @Test
    public void testParseFindByMultipleOrOrQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE p.username = :username OR p.gender = :gender OR p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } UNION { ?x <" + Vocabulary.p_p_gender + "> ?gender . } UNION { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(5, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleNotOrOrQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE NOT p.username = :username OR p.gender = :gender OR p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } } UNION { ?x <" + Vocabulary.p_p_gender + "> ?gender . } UNION { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(5, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleOrNotOrQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE p.username = :username OR NOT p.gender = :gender OR p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } UNION { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_gender + "> ?gender . } } UNION { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(5, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleOrOrNotQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE p.username = :username OR p.gender = :gender OR NOT p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } UNION { ?x <" + Vocabulary.p_p_gender + "> ?gender . } UNION { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(5, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleNotOrNotOrQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE NOT p.username = :username OR NOT p.gender = :gender OR p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } } UNION { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_gender + "> ?gender . } } UNION { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(5, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleOrNotOrNotQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE p.username = :username OR NOT p.gender = :gender OR NOT p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } UNION { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_gender + "> ?gender . } } UNION { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(5, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleNotOrOrNotQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE NOT p.username = :username OR p.gender = :gender OR NOT p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } } UNION { ?x <" + Vocabulary.p_p_gender + "> ?gender . } UNION { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(5, holder.getParameters().size());
    }

    @Test
    public void testParseFindByMultipleNotOrNotOrNotQuery() {
        final String soqlQuery =
                "SELECT p FROM Person p WHERE NOT p.username = :username OR NOT p.gender = :gender OR NOT p.age > :age";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { ?x " + strUri(Vocabulary.p_p_username) + " ?username . } } UNION { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_gender + "> ?gender . } } UNION { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } } }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(5, holder.getParameters().size());
    }

    @ParameterizedTest
    @CsvSource({"false,false", "true,false", "false,true", "true,true"})
    void parseQueryAppliesAndBeforeOrWithNegatedPredicates(boolean negateFirst, boolean negateSecond) {
        final String usernamePattern = "?x " + strUri(Vocabulary.p_p_username) + " ?username . ";
        final String genderPattern = "?x " + strUri(Vocabulary.p_p_gender) + " ?gender . ";
        final String agePattern = "?x " + strUri(Vocabulary.p_p_age) + " ?pAge . FILTER (?pAge > ?age) ";
        final String soql = "SELECT p FROM Person p WHERE " + (negateFirst ? "NOT " : "") +
                "p.username = :username OR " + (negateSecond ? "NOT " : "") +
                "p.gender = :gender AND p.age > :age";
        final String firstBranch = negateFirst ? "?x a " + strUri(Vocabulary.c_Person) +
                " . FILTER NOT EXISTS { " + usernamePattern + "} " : usernamePattern;
        final String secondBranch = negateSecond ? agePattern + "FILTER NOT EXISTS { " + genderPattern + "} " :
                genderPattern + agePattern;
        final String expected = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) +
                " . { " + firstBranch + "} UNION { " + secondBranch + "} }";
        parseAndAssertEquality(expected, soql);
    }

    @Test
    void parseQueryKeepsFiltersInTheirRespectiveDisjunctionBranches() {
        final String soql = "SELECT p FROM Person p WHERE p.age > :lower AND p.age < :upper " +
                "OR p.username LIKE :pattern AND p.gender = :gender";
        final String expected = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . { " +
                "?x " + strUri(Vocabulary.p_p_age) + " ?pAge . " +
                "FILTER (?pAge > ?lower && ?pAge < ?upper) } UNION { " +
                "?x " + strUri(Vocabulary.p_p_username) + " ?pUsername . " +
                "?x " + strUri(Vocabulary.p_p_gender) + " ?gender . " +
                "FILTER (REGEX(?pUsername, ?pattern)) } }";
        parseAndAssertEquality(expected, soql);
    }

    @ParameterizedTest
    @CsvSource({"AND", "OR"})
    void parseQueryPreservesRepeatedNestedPaths(String operator) {
        final String soql = "SELECT p FROM Person p WHERE p.phone.number > :lower " + operator +
                " p.phone.number < :upper";
        final String path = "?x " + strUri(Vocabulary.p_p_hasPhone) + " ?phone . " +
                "?phone " + strUri(Vocabulary.p_p_phoneNumber) + " ?pPhoneNumber . ";
        final String body = path + "FILTER (?pPhoneNumber > ?lower " + (operator.equals("AND") ? "&&" : "||") +
                " ?pPhoneNumber < ?upper) ";
        parseAndAssertEquality("SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . " + body + "}", soql);
    }

    @Test
    void parseQueryPreservesSharedNavigationPrefixInEachDisjunctionBranch() {
        final String soql = "SELECT p FROM Person p WHERE p.phone.number = :number OR p.phone.brand = :brand";
        final String prefix = "?x " + strUri(Vocabulary.p_p_hasPhone) + " ?phone . ";
        final String expected = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . { " +
                prefix + "?phone " + strUri(Vocabulary.p_p_phoneNumber) + " ?number . } UNION { " +
                prefix + "?phone " + strUri(Vocabulary.p_p_phoneBrand) + " ?brand . } }";
        parseAndAssertEquality(expected, soql);
    }

    @Test
    void parseQueryCombinesProjectionOrderingAndDisjunction() {
        final String soql = "SELECT p.username FROM Person p WHERE p.age > :age OR p.gender = :gender " +
                "ORDER BY p.username";
        final String expected = "SELECT ?username WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . " +
                "?x " + strUri(Vocabulary.p_p_username) + " ?username . { " +
                "?x " + strUri(Vocabulary.p_p_age) + " ?pAge . FILTER (?pAge > ?age) } UNION { " +
                "?x " + strUri(Vocabulary.p_p_gender) + " ?gender . } } ORDER BY ASC(?username)";
        parseAndAssertEquality(expected, soql);
    }

    @Test
    void parseQueryCombinesAggregateGroupingAndDisjunction() {
        final String soql = "SELECT COUNT(p) FROM Person p WHERE p.age > :age OR p.username = :username " +
                "GROUP BY p.gender";
        final String expected = "SELECT (COUNT(?x) AS ?count) WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . " +
                "?x " + strUri(Vocabulary.p_p_gender) + " ?gender . { " +
                "?x " + strUri(Vocabulary.p_p_age) + " ?pAge . FILTER (?pAge > ?age) } UNION { " +
                "?x " + strUri(Vocabulary.p_p_username) + " ?username . } } GROUP BY ?gender";
        parseAndAssertEquality(expected, soql);
    }

    @Test
    void parseQueryCombinesNestedJoinsAndNegation() {
        final String soql = "SELECT g FROM OWLClassG g JOIN g.owlClassH h JOIN h.owlClassA a " +
                "WHERE h.name = :name AND NOT a.stringAttribute = :excluded";
        final String expected = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_OwlClassG) + " . " +
                "?x " + strUri(Vocabulary.p_g_hasH) + " ?h . " +
                "?h " + strUri(Vocabulary.p_h_hasA) + " ?a . " +
                "?h " + strUri(RDFS.LABEL) + " ?name . FILTER NOT EXISTS { " +
                "?a " + strUri(Vocabulary.p_a_stringAttribute) + " ?excluded . } }";
        parseAndAssertEquality(expected, soql);
    }

    @Test
    void testParseFindByAttributeValueInVariable() {
        final String soqlQuery = "SELECT p FROM Person p WHERE p.username IN :authorizedUsers";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x " + strUri(Vocabulary.p_p_username) + " ?pUsername . FILTER (?pUsername IN (?authorizedUsers)) }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertNotNull(holder.getParameter("authorizedUsers"));
    }

    @Test
    void testParseFindByAttributeValueNotInVariable() {
        final String soqlQuery = "SELECT p FROM Person p WHERE p.username NOT IN :authorizedUsers";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x " + strUri(Vocabulary.p_p_username) + " ?pUsername . FILTER (?pUsername NOT IN (?authorizedUsers)) }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertNotNull(holder.getParameter("authorizedUsers"));
    }

    @Test
    void testParseFindByAttributeValueInVariableWrappedInParentheses() {
        final String soqlQuery = "SELECT p FROM Person p WHERE p.username IN (:authorizedUsers)";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x " + strUri(Vocabulary.p_p_username) + " ?pUsername . FILTER (?pUsername IN (?authorizedUsers)) }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertNotNull(holder.getParameter("authorizedUsers"));
    }

    @Test
    public void testParseFindOneNotLikeQuery() {
        final String soqlQuery = "SELECT p FROM Person p WHERE p.username NOT LIKE :username";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x " + strUri(Vocabulary.p_p_username) + " ?pUsername . FILTER (!REGEX(?pUsername, ?username)) }";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        assertEquals(expectedSparqlQuery, holder.getQuery());
        assertEquals(3, holder.getParameters().size());
        assertNotNull(holder.getParameter("username"));
    }

    @Test
    public void testParseInequalityOperatorQuery() {
        final String standardSoql = "SELECT p FROM Person p WHERE p.username <> :username";
        final String javaLikeSoql = "SELECT p FROM Person p WHERE p.username != :username";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x " + strUri(Vocabulary.p_p_username) + " ?pUsername . FILTER (?pUsername != ?username) }";
        parseAndAssertEquality(expectedSparqlQuery, standardSoql);
        parseAndAssertEquality(expectedSparqlQuery, javaLikeSoql);
    }

    private void parseAndAssertEquality(String expectedSparql, String soql) {
        final QueryHolder holder = sut.parseQuery(soql);
        assertThat(holder.getQuery(), equalToCompressingWhiteSpace(expectedSparql));
    }

    @Test
    void testParseQueryWithIdentifierVariableInEqualityExpression() {
        final String soql = "SELECT p FROM Person p WHERE p.uri = :pUri";
        final String expectedSparql =
                "SELECT ?pUri WHERE { ?pUri a " + strUri(Vocabulary.c_Person) + " . }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void testParseQueryWithIdentifierVariableInInExpression() {
        final String soql = "SELECT p FROM Person p WHERE p.uri IN :uris";
        final String expectedSparql = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER (?x IN (?uris)) }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void testParseQueryWithIdentifierVariableInInExpressionAccessedViaAttributeChain() {
        final String soql = "SELECT p FROM Person p WHERE p.phone.uri IN :uris";
        final String expectedSparql =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . " +
                        "?x <" + Vocabulary.p_p_hasPhone + "> ?pPhone . FILTER (?pPhone IN (?uris)) }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void testParseQueryWithIdentifierVariableAccessViaAttributeChain() {
        final String soql = "SELECT p FROM Person p WHERE p.phone.uri = :phoneUri";
        final String expectedSparql =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . " +
                        "?x <" + Vocabulary.p_p_hasPhone + "> ?phoneUri . }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @ParameterizedTest
    @CsvSource({
            "UPPER, UCASE",
            "LOWER, LCASE"
    })
    void testParseQueryWithStringCapitalizationFunctionsGeneratesFilterWithSparqlFunctions(String soqlFunction,
                                                                                           String sparqlFunction) {
        final String soql = "SELECT p FROM Person p WHERE " + soqlFunction + "(p.username) = :username";
        final String expectedSparql = "SELECT ?x WHERE { " +
                "?x a " + strUri(Vocabulary.c_Person) + " . " +
                "?x " + strUri(Vocabulary.p_p_username) + " ?pUsername . " +
                "FILTER (" + sparqlFunction + "(?pUsername) = ?username) }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void testParseQueryWithUpperAndLikeOperators() {
        final String soql = "SELECT p FROM Person p WHERE UPPER(p.username) LIKE :value";
        final String expectedSparql = "SELECT ?x WHERE { " +
                "?x a " + strUri(Vocabulary.c_Person) + " . " +
                "?x " + strUri(Vocabulary.p_p_username) + " ?pUsername . " +
                "FILTER (REGEX(UCASE(?pUsername), ?value)) }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void testParseQueryWithMultipleInequalityOperatorsOnSingleAttribute() {
        final String soql = "SELECT p FROM Person p WHERE p.age >= :minAge AND p.age < :maxAge";
        final String expectedSparql = "SELECT ?x WHERE { " +
                "?x a " + strUri(Vocabulary.c_Person) + " . " +
                "?x <" + Vocabulary.p_p_age + "> ?pAge . " +
                "FILTER (?pAge >= ?minAge && ?pAge < ?maxAge) }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void testParseQueryWithLength() {
        final String soql = "SELECT p FROM Person p WHERE LENGTH(p.username) <= :minLength";
        final String expectedSparql = "SELECT ?x WHERE { " +
                "?x a " + strUri(Vocabulary.c_Person) + " . " +
                "?x " + strUri(Vocabulary.p_p_username) + " ?pUsername . " +
                "FILTER (STRLEN(?pUsername) <= ?minLength) }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @ParameterizedTest
    @CsvSource({
            SoqlConstants.Functions.ABS + ", ABS",
            SoqlConstants.Functions.CEIL + ", CEIL",
            SoqlConstants.Functions.FLOOR + ", FLOOR",
            SoqlConstants.Functions.ROUND + ", ROUND",
    })
    void testParseQueryWithNumericFunction(String soqlFunction, String sparqlFunction) {
        final String soql = "SELECT m FROM OWLClassM m WHERE " + soqlFunction + "(m.doubleAttribute) = :value";
        final String expectedSparql = "SELECT ?x WHERE { " +
                "?x a " + strUri(Vocabulary.c_OwlClassM) + " . " +
                "?x " + strUri(Vocabulary.p_m_doubleAttribute) + " ?mDoubleAttribute . " +
                "FILTER (" + sparqlFunction + "(?mDoubleAttribute) = ?value) }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    private static String strUri(String uri) {
        return IdentifierTransformer.stringifyIri(uri);
    }

    @Test
    void parseQueryWithIdentifierAndAttributeIsCommutative() {
        final String soqlIdFirst = "SELECT p FROM Person p WHERE p.uri = :uri AND p.username = :username";
        final String soqlIdSecond = "SELECT p FROM Person p WHERE p.username = :username AND p.uri = :uri";
        final String expectedSparql = "SELECT ?uri WHERE { ?uri a " + strUri(Vocabulary.c_Person) + " . " +
                "?uri " + strUri(Vocabulary.p_p_username) + " ?username . }";
        parseAndAssertEquality(expectedSparql, soqlIdFirst);
        parseAndAssertEquality(expectedSparql, soqlIdSecond);
    }

    @Test
    void parseQueryWithTypesAndMemberOf() {
        final String soql = "SELECT p FROM Person p WHERE :type MEMBER OF p.types";
        final String expectedSparql = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x a ?type . }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQueryWithMemberOfPluralAttribute() {
        final String soql = "SELECT f FROM OWLClassF f WHERE :aInstance MEMBER OF f.simpleSet";
        final String expectedSparql = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_OwlClassF) + " . ?x " + strUri(Vocabulary.p_f_setAttribute) + " ?aInstance . }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQuerySupportsCountWithProjectedAttribute() {
        final String soqlIdFirst = "SELECT COUNT(d.owlClassA) FROM OWLClassD d WHERE d.uri = :uri";
        final String expectedSparql = "SELECT (COUNT(?owlClassA) AS ?count) WHERE { ?uri a " + strUri(Vocabulary.c_OwlClassD) + " . " +
                "?uri " + strUri(Vocabulary.p_h_hasA) + " ?owlClassA . }";
        parseAndAssertEquality(expectedSparql, soqlIdFirst);
    }

    @Test
    void parseQuerySupportsCountDistinctWithProjectedAttribute() {
        final String soqlIdFirst = "SELECT COUNT(DISTINCT d.owlClassA) FROM OWLClassD d WHERE d.uri = :uri";
        final String expectedSparql = "SELECT (COUNT(DISTINCT ?owlClassA) AS ?count) WHERE { ?uri a " + strUri(Vocabulary.c_OwlClassD) + " . " +
                "?uri " + strUri(Vocabulary.p_h_hasA) + " ?owlClassA . }";
        parseAndAssertEquality(expectedSparql, soqlIdFirst);
    }

    @Test
    void parseQueryWithProjectedAttribute() {
        final String soqlIdFirst = "SELECT d.owlClassA FROM OWLClassD d WHERE d.uri = :uri";
        final String expectedSparql = "SELECT ?owlClassA WHERE { ?uri a " + strUri(Vocabulary.c_OwlClassD) + " . " +
                "?uri " + strUri(Vocabulary.p_h_hasA) + " ?owlClassA . }";
        parseAndAssertEquality(expectedSparql, soqlIdFirst);
    }

    @Test
    void parseQueryWithProjectedAttributeAndRelatedAttribute() {
        final String soqlIdFirst = "SELECT d.owlClassA FROM OWLClassD d WHERE d.uri = :uri AND d.owlClassA.stringAttribute = :stringAtt";
        final String expectedSparql = "SELECT ?owlClassA WHERE { ?uri a " + strUri(Vocabulary.c_OwlClassD) + " . " +
                "?uri " + strUri(Vocabulary.p_h_hasA) + " ?owlClassA . " +
                "?owlClassA " + strUri(Vocabulary.p_a_stringAttribute) + " ?stringAtt . }";
        parseAndAssertEquality(expectedSparql, soqlIdFirst);
    }

    @Test
    void parseQueryWithDistinctProjectedAttributeAndRelatedAttribute() {
        final String soqlIdFirst = "SELECT DISTINCT d.owlClassA FROM OWLClassD d WHERE d.uri = :uri AND d.owlClassA.stringAttribute = :stringAtt";
        final String expectedSparql = "SELECT DISTINCT ?owlClassA WHERE { ?uri a " + strUri(Vocabulary.c_OwlClassD) + " . " +
                "?uri " + strUri(Vocabulary.p_h_hasA) + " ?owlClassA . " +
                "?owlClassA " + strUri(Vocabulary.p_a_stringAttribute) + " ?stringAtt . }";
        parseAndAssertEquality(expectedSparql, soqlIdFirst);
    }

    /**
     * Bug #178
     */
    @Test
    void parseQueryWithRelatedAttributeAndIdentifierIsCommutative() {
        final String soqlIdFirst = "SELECT d FROM OWLClassD d WHERE d.uri = :uri AND d.owlClassA.stringAttribute = :stringAtt";
        final String soqlIdSecond = "SELECT d FROM OWLClassD d WHERE d.owlClassA.stringAttribute = :stringAtt AND d.uri = :uri";
        final String expectedSparql = "SELECT ?uri WHERE { ?uri a " + strUri(Vocabulary.c_OwlClassD) + " . " +
                "?uri " + strUri(Vocabulary.p_h_hasA) + " ?owlClassA . " +
                "?owlClassA " + strUri(Vocabulary.p_a_stringAttribute) + " ?stringAtt . }";
        parseAndAssertEquality(expectedSparql, soqlIdFirst);
        parseAndAssertEquality(expectedSparql, soqlIdSecond);
    }

    @Test
    void parseQuerySupportsLangExtractionAndComparison() {
        final String soql = "SELECT u FROM OWLClassU u WHERE LANG(u.singularStringAtt) = :language";
        final String expectedSparql = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_OwlClassU) + " . " +
                "?x " + strUri(Vocabulary.P_U_SINGULAR_MULTILINGUAL_ATTRIBUTE) + " ?uSingularStringAtt . " +
                "FILTER (lang(?uSingularStringAtt) = ?language) }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQuerySupportsCountById() {
        final String soql = "SELECT COUNT(a) FROM OWLClassA a WHERE a.uri = :id";
        final String expectedSparql = "SELECT (COUNT(?id) AS ?count) WHERE { ?id a " + strUri(Vocabulary.c_OwlClassA) + " . }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQueryThrowsSoqlExceptionWhenUnknownAttributeNameIsUsed() {
        final String soql = "SELECT p FROM Person p WHERE p.unknownAttribute = :param";
        final SoqlException ex = assertThrows(SoqlException.class, () -> sut.parseQuery(soql));
        assertThat(ex.getMessage(), containsString("No matching attribute"));
    }

    @Test
    void parseQueryTranslatesNotMemberOfToFilterNotExists() {
        final String soql = "SELECT p FROM Person p WHERE :disabledType NOT MEMBER OF p.types";
        final String expectedSparql = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . FILTER NOT EXISTS { ?x a ?disabledType . } }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    /**
     * Bug #234
     */
    @Test
    void parseQueryTranslatesQueryUsingRootIdentifierAfterReferenceIdentifier() {
        final String soql = "SELECT DISTINCT h FROM OWLClassH h WHERE h.owlClassA.uri = :aUri AND h.owlClassG.uri = :gUri AND h.uri = :hUri";
        final String expectedSparql = "SELECT DISTINCT ?hUri WHERE { ?hUri a " + strUri(Vocabulary.c_OwlClassH) + " . ?hUri " + strUri(Vocabulary.p_h_hasA) + " ?aUri . ?hUri " + strUri(Vocabulary.p_h_hasG) + " ?gUri . }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQueryDoesNotGenerateDuplicateTriplePatterns() {
        final String soql = "SELECT p FROM Person p WHERE p.phone.number = :phoneNumber AND p.phone.brand = :brand";
        final String expectedSparql = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . " +
                "?x " + strUri(Vocabulary.p_p_hasPhone) + " ?phone . " +
                "?phone " + strUri(Vocabulary.p_p_phoneNumber) + " ?phoneNumber . " +
                "?phone " + strUri(Vocabulary.p_p_phoneBrand) + " ?brand . }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQueryExtractsItemsFromRdfContainer() {
        final String soql = "SELECT c FROM OWLClassC c WHERE :param MEMBER OF c.rdfSeq";
        final int hashCode = Math.abs(strUri(Vocabulary.P_HAS_RDF_SEQ).hashCode());
        final String containerVariable = "?rdfContainer" + hashCode;
        final String hasElementVariable = "?hasElement" + hashCode;
        final String expectedSparql = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_OwlClassC) + " . " +
                "?x " + strUri(Vocabulary.P_HAS_RDF_SEQ) + " " + containerVariable + " . " +
                containerVariable + " " + hasElementVariable + " ?param . " +
                "FILTER (STRSTARTS(STR(" + hasElementVariable + "), \"" + RDF.NAMESPACE + "_\")) }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQueryUsesDefaultAscendingOrdering() {
        final String soql = "SELECT p FROM Person p WHERE p.age > :age ORDER BY p.age";
        final String expectedSparql =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } ORDER BY ASC(?pAge)";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQueryCorrectlyInterpretsOrdering() {
        final String soql = "SELECT p FROM Person p ORDER BY p.age ASC";
        final String expectedSparql =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x <" + Vocabulary.p_p_age + "> ?age . } ORDER BY ASC(?age)";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQueryExtractsItemsFromRdfList() {
        final String soql = "SELECT c FROM OWLClassC c WHERE :param MEMBER OF c.rdfCollection";
        final String expectedSparql = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_OwlClassC) + " . " +
                "?x " + strUri(Vocabulary.P_HAS_RDF_COLLECTION) + "/(" + strUri(RDF.REST) + "*/" + strUri(RDF.FIRST) + ")* ?param . " +
                "FILTER (!isBlank(?param)) }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQueryExtractsItemsFromOwlSimpleList() {
        final String soql = "SELECT c FROM OWLClassC c WHERE :param MEMBER OF c.simpleList";
        final String expectedSparql = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_OwlClassC) + " . " +
                "?x " + strUri(Vocabulary.P_HAS_SIMPLE_LIST) + "/" + strUri(SequencesVocabulary.s_p_hasNext) + "* ?param . " +
                "}";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQueryExtractsItemsFromOwlReferencedList() {
        final String soql = "SELECT c FROM OWLClassC c WHERE :param MEMBER OF c.referencedList";
        final String expectedSparql = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_OwlClassC) + " . " +
                "?x " + strUri(Vocabulary.P_HAS_REFERENCED_LIST) +
                "/(" + strUri(SequencesVocabulary.s_p_hasNext) + "*/" + strUri(SequencesVocabulary.s_p_hasContents) + ") ?param . " +
                "FILTER (!isBlank(?param)) }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQueryExtractsMultipleItemsFromRdfContainer() {
        final String soql = "SELECT owlclassc FROM OWLClassC owlclassc WHERE :generatedName0 MEMBER OF owlclassc.rdfSeq AND :generatedName1 MEMBER OF owlclassc.rdfSeq";
        final String result = sut.parseQuery(soql).getQuery();
        assertThat(result, matchesPattern("(.*FILTER.*){2}"));
    }

    @Test
    void parseQuerySupportsMultiParameterFunctions() {
        final String soql = "SELECT p FROM Person p WHERE CONCAT(p.firstName, p.lastName) = :name";
        final String expectedSparql = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . " +
                "?x " + strUri(Vocabulary.p_p_firstName) + " ?pFirstName . " +
                "?x " + strUri(Vocabulary.p_p_lastName) + " ?pLastName . " +
                "FILTER (CONCAT(?pFirstName, ?pLastName) = ?name) }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQuerySupportsLangMatchesFunction() {
        final String soql = "SELECT u FROM OWLClassU u WHERE LANGMATCHES(LANG(u.singularStringAtt), :language)";
        final String expectedSparql = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_OwlClassU) + " . " +
                "?x " + strUri(Vocabulary.P_U_SINGULAR_MULTILINGUAL_ATTRIBUTE) + " ?uSingularStringAtt . " +
                "FILTER (langMatches(lang(?uSingularStringAtt), ?language)) }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQuerySupportsReferencingAttributeInMultipleFunctions() {
        final String soql = "SELECT a FROM OWLClassA a WHERE LENGTH(a.stringAttribute) < :minLength AND LANG(a.stringAttribute) = :lang";
        final String expectedSparql = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_OwlClassA) + " . " +
                "?x " + strUri(Vocabulary.p_a_stringAttribute) + " ?aStringAttribute . " +
                "FILTER (STRLEN(?aStringAttribute) < ?minLength && lang(?aStringAttribute) = ?lang) }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQuerySupportsLangMatchesWithLanguageArgumentValueOfAnotherAttribute() {
        final String soql = "SELECT q FROM OWLClassQ q WHERE LANGMATCHES(LANG(q.label), q.parentString)";
        final String expectedSparql = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_OwlClassQ) + " . " +
                "?x " + strUri(RDFS.LABEL) + " ?qLabel . " +
                "?x " + strUri(Vocabulary.p_q_parentStringAttribute) + " ?qParentString . " +
                "FILTER (langMatches(lang(?qLabel), ?qParentString)) }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQuerySupportsSelectionByIdentifierInCollection() {
        final String soql = "SELECT m FROM OWLClassM m WHERE m.key IN :collection";
        final String expectedSparql = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_OwlClassM) + " . " +
                "FILTER (?x IN (?collection)) }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    /**
     * Bug #400
     */
    @Test
    void parseQueryCorrectlyHandlesIdentifierReferencesRegardlessOfItsPositionInOtherAttributeReferences() {
        final String soql = "SELECT m FROM OWLClassM m WHERE m.enumAttribute = :enum AND m.key IN :collection";
        final String expectedSparql = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_OwlClassM) + " . " +
                "?x " + strUri(Vocabulary.p_m_enumAttribute) + " ?enum . " +
                "FILTER (?x IN (?collection)) }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    /**
     * Bug #407
     */
    @Test
    void parseQueryHandlesVariableCorrespondingToEntityIdentifier() {
        final String soql = "SELECT p.username FROM Person p WHERE p.uri = :personUri";
        final String expectedSparql = "SELECT ?username WHERE { ?personUri a " + strUri(Vocabulary.c_Person) +
                " . ?personUri " + strUri(Vocabulary.p_p_username) + " ?username . }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    /**
     * Bug #439
     */
    @Test
    void parseQuerySupportsOrderingByEntityIdentifier() {
        final String soql = "SELECT p FROM Person p ORDER BY p.uri";
        final String expectedSparql = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . } ORDER BY ?x";
        parseAndAssertEquality(expectedSparql, soql);
    }

    /**
     * Bug #439 - alternative syntax
     */
    @Test
    void parseQuerySupportsOrderingByEntity() {
        final String soql = "SELECT p FROM Person p ORDER BY p";
        final String expectedSparql = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . } ORDER BY ?x";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQuerySupportsBasicAskQueries() {
        final String soql = "ASK FROM Person p WHERE p.age > :age";
        final String expectedSparql = "ASK WHERE { ?x a " + strUri(Vocabulary.c_Person) +
                " . ?x " + strUri(Vocabulary.p_p_age) + " ?pAge . FILTER (?pAge > ?age) }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQuerySupportsMoreComplexAskQueries() {
        final String soql = "ASK FROM Person p WHERE p.age > :age AND p.gender = :gender";
        final String expectedSparql = "ASK WHERE { ?x a " + strUri(Vocabulary.c_Person) +
                " . ?x " + strUri(Vocabulary.p_p_age) + " ?pAge . ?x " + strUri(Vocabulary.p_p_gender) + " ?gender . " +
                "FILTER (?pAge > ?age) }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQueryThrowsWhenOrderingByNonExistingAttribute() {
        final String soql = "SELECT p FROM Person p ORDER BY p.NON_EXISTING";
        final SoqlException ex = assertThrows(SoqlException.class, () -> sut.parseQuery(soql));
        assertThat(ex.getMessage(), containsString("No matching attribute with name 'NON_EXISTING'"));
    }

    @Test
    void parseQueryThrowsWhenOrderingByNonExistingNestedAttribute() {
        final String soql = "SELECT p FROM Person p ORDER BY p.phone.NON_EXISTING";
        final SoqlException ex = assertThrows(SoqlException.class, () -> sut.parseQuery(soql));
        assertThat(ex.getMessage(), containsString("No matching attribute with name 'NON_EXISTING'"));
    }

    @Test
    void parseQuerySupportsOrderingByNestedAttribute() {
        final String soql = "SELECT p FROM Person p ORDER BY p.phone.number";
        final String expectedSparql = "SELECT ?x WHERE { " +
                "?x a " + strUri(Vocabulary.c_Person) + " . " +
                "?x " + strUri(Vocabulary.p_p_hasPhone) + " ?phone . " +
                "?phone " + strUri(Vocabulary.p_p_phoneNumber) + " ?phoneNumber . } ORDER BY ASC(?phoneNumber)";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQuerySupportsOrderingByNestedAttributeWhenSelectingNestedEntity() {
        final String soql = "SELECT p.phone FROM Person p ORDER BY p.phone.number";
        final String expectedSparql = "SELECT ?phone WHERE { " +
                "?x a " + strUri(Vocabulary.c_Person) + " . " +
                "?x " + strUri(Vocabulary.p_p_hasPhone) + " ?phone . " +
                "?phone " + strUri(Vocabulary.p_p_phoneNumber) + " ?phoneNumber . } ORDER BY ASC(?phoneNumber)";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    public void parseQuerySupportsGroupByNestedAttribute() {
        final String soql = "SELECT COUNT(p) FROM Person p GROUP BY p.phone.brand";
        final String expectedSparqlQuery =
                "SELECT (COUNT(?x) AS ?count) WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . " +
                        "?x " + strUri(Vocabulary.p_p_hasPhone) + " ?phone . " +
                        "?phone " + strUri(Vocabulary.p_p_phoneBrand) + " ?phoneBrand . } GROUP BY ?phoneBrand ";
        parseAndAssertEquality(expectedSparqlQuery, soql);
    }

    @Test
    public void parseQuerySupportsNestedIdentifierAccess() {
        final String soql = "SELECT owlclassg FROM OWLClassG owlclassg WHERE owlclassg.owlClassH.owlClassA.uri = :generatedName0";
        final String expectedSparql = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_OwlClassG) + " . " +
                "?x " + strUri(Vocabulary.p_g_hasH) + " ?owlClassH . " +
                "?owlClassH " + strUri(Vocabulary.p_h_hasA) + " ?generatedName0 . }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQuerySupportsMultipleJoinsOnSameAttribute() {
        final String soql = "SELECT j FROM OWLClassJ j JOIN j.owlClassA a1 JOIN j.owlClassA a2 WHERE a1.stringAttribute = :paramOne AND a2.stringAttribute = :paramTwo";
        final String expectedSparql = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_OwlClassJ) + " . " +
                "?x " + strUri(Vocabulary.P_HAS_A) + " ?a1 . " +
                "?x " + strUri(Vocabulary.P_HAS_A) + " ?a2 . " +
                "?a1 " + strUri(Vocabulary.p_a_stringAttribute) + " ?paramOne . " +
                "?a2 " + strUri(Vocabulary.p_a_stringAttribute) + " ?paramTwo . }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQuerySupportsNestedJoins() {
        final String soql = "SELECT g FROM OWLClassG g JOIN g.owlClassH h JOIN h.owlClassA a WHERE h.name = :hName AND a.stringAttribute = :aStringAtt";
        final String expectedSparql = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_OwlClassG) + " . " +
                "?x " + strUri(Vocabulary.p_g_hasH) + " ?h . " +
                "?h " + strUri(Vocabulary.p_h_hasA) + " ?a . " +
                "?h " + strUri(RDFS.LABEL) + " ?hName . " +
                "?a " + strUri(Vocabulary.p_a_stringAttribute) + " ?aStringAtt . }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQueryReplacesPercentInLikeWithCorrectRegexAlternatives() {
        final String soqlQuery = "SELECT p FROM Person p WHERE p.username LIKE '%@example.com'";
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x " + strUri(Vocabulary.p_p_username) + " ?pUsername . FILTER (REGEX(?pUsername, '.*@example\\\\.com')) }";
        parseAndAssertEquality(expectedSparqlQuery, soqlQuery);
    }

    @Test
    void parseQuerySupportsEscapingRegexCharactersInLikeOperatorWhenValueIsPassedAsVariable() {
        final String soqlQuery = "SELECT p FROM Person p WHERE p.username LIKE :pattern";
        final QueryHolder holder = sut.parseQuery(soqlQuery);
        final Parameter<?> p = holder.getParameter("pattern");
        holder.setParameter(p, "%@example.com");
        final String expectedSparqlQuery =
                "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x " + strUri(Vocabulary.p_p_username) + " ?pUsername . FILTER (REGEX(?pUsername, \".*@example\\\\.com\")) }";
        assertThat(holder.assembleQuery(), equalToCompressingWhiteSpace(expectedSparqlQuery));
    }

    @Test
    void parseQuerySupportsRegexFunction() {
        Pattern p = Pattern.compile(".*@example\\.(com|org)");
        assertTrue(p.matcher("test@example.com").matches());
        final String soql = "SELECT p FROM Person p WHERE REGEX(p.username, '.*@example\\\\.(com|org)')";
        final String expectedSparql = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x " + strUri(Vocabulary.p_p_username) + " ?pUsername . FILTER (REGEX(?pUsername, '.*@example\\\\.(com|org)')) }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQuerySupportsRegexFunctionWithFlags() {
        final String soql = "SELECT p FROM Person p WHERE REGEX(p.username, '.*@example\\\\.(com|org)', 'i')";
        final String expectedSparql = "SELECT ?x WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x " + strUri(Vocabulary.p_p_username) + " ?pUsername . FILTER (REGEX(?pUsername, '.*@example\\\\.(com|org)', 'i')) }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQuerySupportsUsingDefaultGraph() {
        final String soql = "SELECT p FROM Person p USING <http://example.org/people>";
        final String expectedSparql = "SELECT ?x FROM <http://example.org/people> WHERE { ?x a " + strUri(
                Vocabulary.c_Person) + " . }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQuerySupportsUsingNamedGraph() {
        final String soql = "SELECT p FROM Person p USING NAMED <http://example.org/people>";
        final String expectedSparql = "SELECT ?x FROM NAMED <http://example.org/people> WHERE { ?x a " + strUri(
                Vocabulary.c_Person) + " . }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQuerySupportsMultipleUsingAndUsingNamedGraphs() {
        final String soql =
                "SELECT p FROM Person p USING <http://example.org/g1> USING <http://example.org/g2> USING NAMED <http://example.org/g3>";
        final String expectedSparql =
                "SELECT ?x FROM <http://example.org/g1> FROM <http://example.org/g2> FROM NAMED <http://example.org/g3> WHERE { ?x a " +
                        strUri(Vocabulary.c_Person) + " . }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQuerySupportsUsingGraphWithWhereAndOrderBy() {
        final String soql =
                "SELECT p FROM Person p USING <http://example.org/people> WHERE p.age > :age ORDER BY p.age DESC";
        final String expectedSparql =
                "SELECT ?x FROM <http://example.org/people> WHERE { ?x a " + strUri(Vocabulary.c_Person) +
                        " . ?x <" + Vocabulary.p_p_age + "> ?pAge . FILTER (?pAge > ?age) } ORDER BY DESC(?pAge) ";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQuerySupportsUsingDefaultGraphVariable() {
        final String soql = "SELECT p FROM Person p USING :graph";
        final String expectedSparql = "SELECT ?x FROM ?graph WHERE { ?x a " + strUri(
                Vocabulary.c_Person) + " . }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQuerySupportsUsingNamedGraphVariable() {
        final String soql = "SELECT p FROM Person p USING NAMED :graph";
        final String expectedSparql = "SELECT ?x FROM NAMED ?graph WHERE { ?x a " + strUri(
                Vocabulary.c_Person) + " . }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQuerySupportsUsingGraphInAskQuery() {
        final String soql = "ASK FROM Person p USING <http://example.org/people> WHERE p.username = :uname";
        final String expectedSparql =
                "ASK FROM <http://example.org/people> WHERE { ?x a " + strUri(Vocabulary.c_Person) +
                        " . ?x " + strUri(Vocabulary.p_p_username) + " ?uname . }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @Test
    void parseQueryHandlesLessThanAndGreaterThan() {
        final String soql = "ASK FROM Person p WHERE p.age < :min OR p.age > :max";
        final String expectedSparql = "ASK WHERE { ?x a " + strUri(Vocabulary.c_Person) + " . ?x " + strUri(
                Vocabulary.p_p_age) + " ?pAge . FILTER (?pAge < ?min || ?pAge > ?max) }";
        parseAndAssertEquality(expectedSparql, soql);
    }

    @ParameterizedTest
    @CsvSource(value = {
            "p.age > :a OR p.age < :b;AGE_BGP FILTER (?pAge > ?a || ?pAge < ?b)",
            "p.age > :a OR p.age < :b OR p.age = 5;AGE_BGP FILTER (?pAge > ?a || ?pAge < ?b || ?pAge = 5)",
            "p.age > :a AND (p.age < :b OR p.age > :c);AGE_BGP FILTER (?pAge > ?a && (?pAge < ?b || ?pAge > ?c))",
            "(p.age < :b OR p.age > :c) AND p.age > :a;AGE_BGP FILTER ((?pAge < ?b || ?pAge > ?c) && ?pAge > ?a)",
            "(p.age > :a AND p.age < :b) OR p.age > :c;AGE_BGP FILTER ((?pAge > ?a && ?pAge < ?b) || ?pAge > ?c)",
            "(p.age < :a OR p.age > :b) AND (p.age < :c OR p.age > :d);AGE_BGP FILTER ((?pAge < ?a || ?pAge > ?b) && (?pAge < ?c || ?pAge > ?d))",
            "NOT (p.age < :a OR p.age > :b);FILTER NOT EXISTS { AGE_BGP FILTER (?pAge < ?a || ?pAge > ?b) }",
            "GRAPH :g (p.age < :a OR p.age > :b);GRAPH ?g { AGE_BGP FILTER (?pAge < ?a || ?pAge > ?b) }",
            "p.age > :a OR p.username = :u;{ AGE_BGP FILTER (?pAge > ?a) } UNION { USERNAME_BGP }",
            "p.age > :a OR NOT p.age < :b;{ AGE_BGP FILTER (?pAge > ?a) } UNION { ROOT FILTER NOT EXISTS { AGE_BGP FILTER (?pAge < ?b) } }",
            "p.age > :a OR GRAPH :g (p.age < :b);{ AGE_BGP FILTER (?pAge > ?a) } UNION { GRAPH ?g { AGE_BGP FILTER (?pAge < ?b) } }",
            "p.age > :a OR (p.age < :b AND p.username = :u);{ AGE_BGP FILTER (?pAge > ?a) } UNION { AGE_BGP USERNAME_BGP FILTER (?pAge < ?b) }"
    }, delimiter = ';')
    void parseQueryFoldsDisjunctionOfFiltersOverSharedPatterns(String condition, String expectedBody) {
        final String root = "?x a " + strUri(Vocabulary.c_Person) + " . ";
        final String age = "?x " + strUri(Vocabulary.p_p_age) + " ?pAge . ";
        final String username = "?x " + strUri(Vocabulary.p_p_username) + " ?u . ";
        parseAndAssertEquality("SELECT ?x WHERE { " + root + expectedBody.replace("ROOT ", root)
                                                                         .replace("AGE_BGP ", age)
                                                                         .replace("USERNAME_BGP ", username) + " }",
                "SELECT p FROM Person p WHERE " + condition);
    }
}
