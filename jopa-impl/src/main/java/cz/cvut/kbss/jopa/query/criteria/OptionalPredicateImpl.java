package cz.cvut.kbss.jopa.query.criteria;

import cz.cvut.kbss.jopa.model.query.criteria.Predicate;
import cz.cvut.kbss.jopa.query.soql.SoqlConstants;

public class OptionalPredicateImpl extends AbstractGroupPatternPredicate {

    public OptionalPredicateImpl(Predicate pattern, CriteriaBuilderImpl cb) {
        super(pattern, cb);
    }

    @Override
    protected void appendHeader(StringBuilder query, CriteriaParameterFiller parameterFiller) {
        query.append(SoqlConstants.OPTIONAL);
    }
}
