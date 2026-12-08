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
import cz.cvut.kbss.jopa.query.QueryType;
import cz.cvut.kbss.jopa.query.soql.SoqlExpression.Path;
import org.antlr.v4.runtime.ParserRuleContext;
import org.antlr.v4.runtime.tree.ParseTree;
import org.antlr.v4.runtime.tree.TerminalNode;

import java.util.ArrayList;
import java.util.List;

/**
 * Builds a {@link SoqlQuery} syntax tree from the ANTLR parse tree.
 * <p>
 * The builder is purely syntactic, it does not access the metamodel.
 */
final class SoqlAstBuilder {

    SoqlQuery build(SoqlParser.QuerySentenceContext ctx) {
        final SoqlParser.SelectStatementContext select = ctx.selectStatement();
        if (select != null) {
            final SoqlParser.SelectClauseContext clause = required(select.selectClause(), ctx);
            SelectProjection projection = new SelectProjection(null, clause.DISTINCT() != null, false);
            final List<Path> selection = new ArrayList<>();
            for (SoqlParser.SelectItemContext item : clause.selectItem()) {
                final SoqlParser.SelectExpressionContext expression = required(item.selectExpression(), item);
                final SoqlParser.AggregateExpressionContext aggregate = expression.aggregateExpression();
                if (aggregate != null) {
                    projection = new SelectProjection(AggregateFunction.COUNT, projection.distinct(),
                            aggregate.DISTINCT() != null);
                    selection.add(path(aggregate.simpleSubpath()));
                } else {
                    selection.add(path(expression.simpleSubpath()));
                }
            }
            return query(QueryType.SELECT, projection, selection, required(select.fromClause(), ctx),
                    select.datasetClause(), select.whereClause(), select.groupByClause(), select.orderByClause());
        }
        final SoqlParser.AskStatementContext ask = required(ctx.askStatement(), ctx);
        return query(QueryType.ASK, new SelectProjection(null, false, false), List.of(),
                required(ask.fromClause(), ctx), ask.datasetClause(), ask.whereClause(), null, null);
    }

    private SoqlQuery query(QueryType type, SelectProjection projection, List<Path> selection,
                            SoqlParser.FromClauseContext from, SoqlParser.DatasetClauseContext dataset,
                            SoqlParser.WhereClauseContext where, SoqlParser.GroupByClauseContext groupBy,
                            SoqlParser.OrderByClauseContext orderBy) {
        final List<SoqlQuery.Join> joins = from.joinClause().stream()
                                               .map(j -> new SoqlQuery.Join(path(j.simpleSubpath()),
                                                       required(j.IDENTIFICATION_VARIABLE(), j).getText()))
                                               .toList();
        final List<String> defaultGraphs = new ArrayList<>();
        final List<String> namedGraphs = new ArrayList<>();
        if (dataset != null) {
            for (SoqlParser.GraphClauseContext graph : dataset.graphClause()) {
                final String iriOrVariable = graph.iri() != null ? graph.iri().getText() :
                                             SoqlVariables.parameter(parameterName(required(graph.inputParameter(), graph)));
                (graph.NAMED() != null ? namedGraphs : defaultGraphs).add(iriOrVariable);
            }
        }
        final SoqlCondition<SoqlPredicate> condition =
                where != null ? condition(required(where.conditionalExpression(), where)) : SoqlCondition.empty();
        final List<Path> grouping = groupBy != null ? groupBy.groupByItem().stream().map(SoqlAstBuilder::path)
                                                             .toList() : List.of();
        final List<SoqlQuery.Ordering> ordering = orderBy != null ? orderBy.orderByItem().stream()
                                                                           .map(o -> new SoqlQuery.Ordering(path(o), o.DESC() != null))
                                                                           .toList() : List.of();
        return new SoqlQuery(type, projection, selection, required(from.entityName(), from).getText(),
                required(from.IDENTIFICATION_VARIABLE(), from).getText(), joins, defaultGraphs, namedGraphs,
                condition, grouping, ordering);
    }

    private SoqlCondition<SoqlPredicate> condition(SoqlParser.ConditionalExpressionContext ctx) {
        return SoqlCondition.or(ctx.conditionalTerm().stream().map(this::term).toList());
    }

    private SoqlCondition<SoqlPredicate> term(SoqlParser.ConditionalTermContext ctx) {
        return SoqlCondition.and(ctx.conditionalFactor().stream().map(this::factor).toList());
    }

    private SoqlCondition<SoqlPredicate> factor(SoqlParser.ConditionalFactorContext ctx) {
        final SoqlCondition<SoqlPredicate> condition = primary(required(ctx.conditionalPrimary(), ctx));
        return ctx.NOT() != null ? SoqlCondition.not(condition) : condition;
    }

    private SoqlCondition<SoqlPredicate> primary(SoqlParser.ConditionalPrimaryContext ctx) {
        if (ctx.serviceExpression() != null) {
            return service(ctx.serviceExpression());
        }
        if (ctx.optionalExpression() != null) {
            return new SoqlCondition.Optional<>(condition(required(ctx.optionalExpression().conditionalExpression(), ctx)));
        }
        if (ctx.graphExpression() != null) {
            return graph(ctx.graphExpression());
        }
        if (ctx.conditionalExpression() != null) {
            return condition(ctx.conditionalExpression());
        }
        return predicate(required(ctx.simpleConditionalExpression(), ctx));
    }

    private SoqlCondition<SoqlPredicate> service(SoqlParser.ServiceExpressionContext ctx) {
        final String target = ctx.iri() != null ? ctx.iri().getText() :
                              SoqlVariables.parameter(parameterName(required(ctx.inputParameter(), ctx)));
        return new SoqlCondition.Service<>(target, ctx.SILENT() != null,
                condition(required(ctx.conditionalExpression(), ctx)));
    }

    private SoqlCondition<SoqlPredicate> graph(SoqlParser.GraphExpressionContext ctx) {
        final String target = ctx.iri() != null ? ctx.iri().getText() :
                              SoqlVariables.parameter(parameterName(required(ctx.inputParameter(), ctx)));
        return new SoqlCondition.Graph<>(target, condition(required(ctx.conditionalExpression(), ctx)));
    }

    private SoqlCondition<SoqlPredicate> predicate(SoqlParser.SimpleConditionalExpressionContext ctx) {
        if (ctx.comparisonExpression() != null) {
            return SoqlCondition.predicate(comparison(ctx.comparisonExpression()));
        }
        if (ctx.likeExpression() != null) {
            final SoqlParser.LikeExpressionContext like = ctx.likeExpression();
            return SoqlCondition.predicate(new SoqlPredicate.Like(expression(like.stringExpression(0)),
                    expression(like.stringExpression(1)), like.NOT() != null));
        }
        if (ctx.inExpression() != null) {
            final SoqlParser.InExpressionContext in = ctx.inExpression();
            return SoqlCondition.predicate(new SoqlPredicate.In(path(in.simpleSubpath()),
                    in.inItem().stream().map(this::expression).toList(), in.NOT() != null));
        }
        if (ctx.memberOfExpression() != null) {
            final SoqlParser.MemberOfExpressionContext memberOf = ctx.memberOfExpression();
            final SoqlCondition<SoqlPredicate> condition = SoqlCondition.predicate(
                    new SoqlPredicate.MemberOf(expression(memberOf.inItem()), path(memberOf.simpleSubpath())));
            return memberOf.NOT() != null ? SoqlCondition.not(condition) : condition;
        }
        if (ctx.functionsReturningBoolean() != null) {
            return SoqlCondition.predicate(new SoqlPredicate.BooleanFunction(function(ctx.functionsReturningBoolean())));
        }
        throw invalid(ctx);
    }

    private SoqlPredicate comparison(SoqlParser.ComparisonExpressionContext ctx) {
        final List<? extends ParserRuleContext> operands = !ctx.stringExpression().isEmpty() ? ctx.stringExpression() :
                                                           !ctx.simpleArithmeticExpression().isEmpty() ?
                                                           ctx.simpleArithmeticExpression() : ctx.entityExpression();
        final String operator = ctx.comparisonOperator() != null ? ctx.comparisonOperator().getText() :
                                ctx.op != null ? ctx.op.getText() : null;
        if (operands.size() != 2 || operator == null) {
            throw invalid(ctx);
        }
        return new SoqlPredicate.Comparison(expression(operands.get(0)), operator, expression(operands.get(1)));
    }

    private SoqlExpression expression(ParseTree tree) {
        return switch (tree) {
            case SoqlParser.SimpleSubpathContext ctx -> path(ctx);
            case SoqlParser.InputParameterContext ctx -> new SoqlExpression.Parameter(parameterName(ctx));
            case SoqlParser.StringExpressionContext ctx -> ctx.STRING_LITERAL() != null ?
                                                          new SoqlExpression.Literal(ctx.STRING_LITERAL().getText()) :
                                                          expression(ctx.getChild(0));
            case SoqlParser.InItemContext ctx -> expression(ctx.getChild(0));
            case SoqlParser.EntityExpressionContext ctx -> ctx.inputParameter() != null ?
                                                          expression(ctx.inputParameter()) :
                                                          new Path(ctx.getText(), List.of());
            case SoqlParser.LiteralContext ctx -> ctx.IDENTIFICATION_VARIABLE() != null ?
                                                 new Path(ctx.getText(), List.of()) :
                                                 new SoqlExpression.Literal(ctx.getText());
            case SoqlParser.SimpleArithmeticExpressionContext ctx -> binary(ctx);
            case SoqlParser.ArithmeticTermContext ctx -> binary(ctx);
            case SoqlParser.ArithmeticFactorContext ctx -> ctx.getChildCount() == 2 ?
                                                          new SoqlExpression.Unary(ctx.getChild(0).getText(),
                                                                  expression(ctx.arithmeticPrimary())) :
                                                          expression(ctx.arithmeticPrimary());
            case SoqlParser.ArithmeticPrimaryContext ctx -> expression(ctx.simpleArithmeticExpression() != null ?
                                                                       ctx.simpleArithmeticExpression() :
                                                                       ctx.getChild(0));
            case SoqlParser.FunctionsReturningStringsContext ctx -> function(ctx);
            case SoqlParser.FunctionsReturningNumericsContext ctx -> function(ctx);
            case SoqlParser.FunctionsReturningBooleanContext ctx -> function(ctx);
            case null, default -> throw invalid(tree);
        };
    }

    private SoqlExpression binary(ParserRuleContext ctx) {
        SoqlExpression result = expression(ctx.getChild(0));
        for (int i = 1; i + 1 < ctx.getChildCount(); i += 2) {
            result = new SoqlExpression.Binary(result, ctx.getChild(i).getText(), expression(ctx.getChild(i + 1)));
        }
        return result;
    }

    private SoqlExpression.FunctionCall function(ParserRuleContext ctx) {
        final List<SoqlExpression> arguments = ctx.children.stream()
                                                           .filter(ParserRuleContext.class::isInstance)
                                                           .map(this::expression)
                                                           .toList();
        return new SoqlExpression.FunctionCall(ctx.getChild(0).getText(), arguments);
    }

    private static String parameterName(SoqlParser.InputParameterContext ctx) {
        return required(ctx.IDENTIFICATION_VARIABLE(), ctx).getText();
    }

    /**
     * Creates a path from all identifiers in the specified subtree, e.g., {@code p.phone.number}.
     */
    private static Path path(ParseTree tree) {
        final List<String> names = new ArrayList<>();
        collectIdentifiers(tree, names);
        if (names.isEmpty()) {
            throw invalid(tree);
        }
        return new Path(names.getFirst(), names.subList(1, names.size()));
    }

    private static void collectIdentifiers(ParseTree tree, List<String> names) {
        if (tree instanceof TerminalNode node) {
            if (node.getSymbol().getType() == SoqlParser.IDENTIFICATION_VARIABLE) {
                names.add(node.getText());
            }
            return;
        }
        for (int i = 0; tree != null && i < tree.getChildCount(); i++) {
            collectIdentifiers(tree.getChild(i), names);
        }
    }

    private static <T> T required(T node, ParseTree parent) {
        if (node == null) {
            throw invalid(parent);
        }
        return node;
    }

    private static SoqlException invalid(ParseTree tree) {
        return new SoqlException("Unable to process SOQL query fragment '" + (tree != null ? tree.getText() : "") + "'.");
    }
}
