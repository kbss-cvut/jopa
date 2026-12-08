package cz.cvut.kbss.jopa.query.criteria;

import cz.cvut.kbss.jopa.model.query.criteria.Predicate;
import cz.cvut.kbss.jopa.query.soql.SoqlConstants;

import java.util.Objects;

public class ServicePredicateImpl extends AbstractGroupPatternPredicate {

    private final Object endpoint;
    private final boolean silent;

    public ServicePredicateImpl(Object endpoint, boolean silent, Predicate pattern, CriteriaBuilderImpl cb) {
        super(pattern, cb);
        this.endpoint = Objects.requireNonNull(endpoint);
        this.silent = silent;
    }

    @Override
    protected void appendHeader(StringBuilder query, CriteriaParameterFiller parameterFiller) {
        query.append(SoqlConstants.SERVICE).append(' ');
        if (silent) {
            query.append(SoqlConstants.SILENT).append(' ');
        }
        appendIriReference(endpoint, query, parameterFiller);
    }
}
