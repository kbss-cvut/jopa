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
import cz.cvut.kbss.jopa.query.QueryHolder;
import cz.cvut.kbss.jopa.query.QueryParameter;
import cz.cvut.kbss.jopa.query.QueryParser;
import org.antlr.v4.runtime.CharStream;
import org.antlr.v4.runtime.CharStreams;
import org.antlr.v4.runtime.CommonTokenStream;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class SoqlQueryParser implements QueryParser {

    private static final Logger LOG = LoggerFactory.getLogger(SoqlQueryParser.class);

    private final QueryParser sparqlParser;
    private final MetamodelImpl metamodel;

    public SoqlQueryParser(QueryParser sparqlParser, MetamodelImpl metamodel) {
        this.sparqlParser = sparqlParser;
        this.metamodel = metamodel;
    }


    @Override
    public QueryHolder parseQuery(String query) {
        CharStream cs = CharStreams.fromString(query);
        SoqlLexer lexer = new SoqlLexer(cs);
        final CommonTokenStream tokens = new CommonTokenStream(lexer);
        SoqlParser parser = new SoqlParser(tokens);

        final SoqlParser.QuerySentenceContext sentence = parser.querySentence();
        if (parser.getNumberOfSyntaxErrors() > 0) {
            throw new SoqlException("Unable to parse SOQL query.");
        }
        final SoqlQuery syntax = new SoqlAstBuilder().build(sentence);
        final SoqlQueryModel model = new SoqlQueryResolver(metamodel).resolve(syntax);
        final String sparql = new SoqlSparqlTranslator(model).translate();
        LOG.trace("Translated SOQL query '{}' to SPARQL '{}'.", query, sparql);
        final QueryHolder result = sparqlParser.parseQuery(sparql);
        for (String patternVar: model.likePatternParameters()) {
            if (result.hasParameter(patternVar)) {
                ((QueryParameter<?>) result.getParameter(patternVar)).markAsLikePattern();
            }
        }
        return result;
    }
}
