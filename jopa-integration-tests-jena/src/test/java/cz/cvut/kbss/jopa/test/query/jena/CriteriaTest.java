package cz.cvut.kbss.jopa.test.query.jena;

import cz.cvut.kbss.jopa.model.EntityManager;
import cz.cvut.kbss.jopa.test.environment.JenaDataAccessor;
import cz.cvut.kbss.jopa.test.environment.JenaPersistenceFactory;
import cz.cvut.kbss.jopa.test.query.QueryTestEnvironment;
import cz.cvut.kbss.jopa.test.query.runner.CriteriaRunner;
import cz.cvut.kbss.ontodriver.jena.config.JenaOntoDriverProperties;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.Map;

public class CriteriaTest {

    private static final Logger LOG = LoggerFactory.getLogger(CriteriaTest.class);

    private EntityManager em;

    private final CriteriaRunner runner = new CriteriaRunner(LOG, new JenaDataAccessor()) {
        @Override
        protected EntityManager getEntityManager() {
            return em;
        }
    };

    @BeforeEach
    void setUp() {
        final JenaPersistenceFactory persistenceFactory = new JenaPersistenceFactory();
        em = persistenceFactory.getEntityManager("CriteriaTests", false, Map.of(
                JenaOntoDriverProperties.JENA_STORAGE_TYPE, JenaOntoDriverProperties.IN_MEMORY,
                JenaOntoDriverProperties.JENA_TREAT_DEFAULT_GRAPH_AS_UNION, Boolean.toString(true)));
        QueryTestEnvironment.generateTestData(em);
        em.clear();
        em.getEntityManagerFactory().getCache().evictAll();
    }

    @AfterEach
    void tearDown() {
        em.close();
        em.getEntityManagerFactory().close();
    }

    @Test
    void optionalPreservesMatchesAndNonMatches() {
        runner.testOptionalPreservesMatchesAndNonMatches();
    }

    @Test
    void optionalKeepsRequiredRestriction() {
        runner.testOptionalKeepsRequiredRestriction();
    }

    @Test
    void nestedOptionalAsDisjunctionBranchPreservesNonMatches() {
        runner.testNestedOptionalAsDisjunctionBranchPreservesNonMatches();
    }

    @Test
    void optionalIncludesEntityWithMissingProperty() throws Exception {
        runner.testOptionalIncludesEntityWithMissingProperty();
    }

    @Test
    void optionalGraphPreservesEntitiesWithoutGraphMatch() throws Exception {
        runner.testOptionalGraphPreservesEntitiesWithoutGraphMatch();
    }
}
