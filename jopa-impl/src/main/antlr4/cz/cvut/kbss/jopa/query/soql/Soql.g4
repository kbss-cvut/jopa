grammar Soql;

start: querySentence EOF ;

querySentence: selectStatement | askStatement ;

selectStatement: selectClause fromClause datasetClause? whereClause? groupByClause? orderByClause? ;

askStatement: ASK fromClause datasetClause? whereClause? ;

singleValuedObjectPathExpression: simpleSubpath DOT singleValuedObjectField ;

simpleSubpath: singleValuedObjectField (DOT simpleSubpath)* ;

singleValuedObjectField: IDENTIFICATION_VARIABLE ;

selectClause: SELECT (DISTINCT)? selectItem (',' selectItem)* ;

selectItem: selectExpression;

selectExpression: simpleSubpath | aggregateExpression ;

aggregateExpression: COUNT '(' (DISTINCT)? simpleSubpath ')';

fromClause: FROM entityName IDENTIFICATION_VARIABLE joinClause* ;

joinClause: JOIN simpleSubpath IDENTIFICATION_VARIABLE ;

entityName: IDENTIFICATION_VARIABLE ;

datasetClause: graphClause+ ;

graphClause: USING NAMED? (iri | inputParameter) ;

iri: IRI_REF ;

whereClause
    : WHERE conditionalExpression
    ;

conditionalExpression
    : (conditionalTerm) (OR conditionalTerm)*
    ;

conditionalTerm
   : (conditionalFactor) (AND conditionalFactor)*
   ;

conditionalFactor
   : (NOT)? conditionalPrimary
   ;

conditionalPrimary
   : simpleConditionalExpression
   | '(' conditionalExpression ')'
   | graphExpression
   | optionalExpression
   | serviceExpression
   ;

serviceExpression
   : SERVICE SILENT? (iri | inputParameter) '(' conditionalExpression ')'
   ;

optionalExpression
   : OPTIONAL '(' conditionalExpression ')'
   ;

graphExpression
   : GRAPH (iri | inputParameter) '(' conditionalExpression ')'
   ;

simpleConditionalExpression
   : comparisonExpression
   | likeExpression
   | inExpression
   | memberOfExpression
   | functionsReturningBoolean
   ;

inExpression
   : simpleSubpath (NOT)? IN '('? (inItem (',' inItem)*) ')'?
   ;

inItem
   : literal
   | inputParameter
   ;

literal
   : STRING_LITERAL
   | INT_LITERAL
   | FLOAT_LITERAL
   | BOOLEAN_LITERAL
   | IDENTIFICATION_VARIABLE
   ;

likeExpression
   : stringExpression (NOT)? LIKE stringExpression
   ;

memberOfExpression
    : inItem (NOT)? MEMBER OF simpleSubpath
    ;

entityExpression
    : IDENTIFICATION_VARIABLE
    | inputParameter
    ;

comparisonExpression
   : stringExpression comparisonOperator stringExpression
   | simpleArithmeticExpression comparisonOperator simpleArithmeticExpression
   | entityExpression op=(EQUAL | NOT_EQUAL) ( entityExpression )
   ;

stringExpression
   : simpleSubpath
   | STRING_LITERAL
   | inputParameter
   | functionsReturningStrings
   ;

functionsReturningStrings
   : 'CONCAT' '(' stringExpression ',' stringExpression ')'
   | 'SUBSTRING' '(' stringExpression ',' simpleArithmeticExpression ',' simpleArithmeticExpression ')'
   | 'LOWER' '(' stringExpression ')'
   | 'UPPER' '(' stringExpression ')'
   | 'LANG' '(' simpleSubpath ')'
   ;

simpleArithmeticExpression
   : (arithmeticTerm) (('+' | '-') arithmeticTerm)*
   ;

arithmeticTerm
   : (arithmeticFactor) (('*' | '/') arithmeticFactor)*
   ;

arithmeticFactor
   : ('+' | '-')? arithmeticPrimary
   ;

arithmeticPrimary
   : simpleSubpath
   | literal
   | '(' simpleArithmeticExpression ')'
   | inputParameter
   | functionsReturningNumerics
   ;

functionsReturningNumerics
   : 'LENGTH' '(' stringExpression ')'
   | 'ABS' '(' simpleArithmeticExpression ')'
   | 'ROUND' '(' simpleArithmeticExpression ')'
   | 'CEIL' '(' simpleArithmeticExpression ')'
   | 'FLOOR' '(' simpleArithmeticExpression ')'
   ;

functionsReturningBoolean
    : 'LANGMATCHES' '(' stringExpression ',' stringExpression ')'
    | 'REGEX' '(' stringExpression ',' stringExpression (',' stringExpression)? ')'
    ;

orderByClause: ORDER BY orderByItem (',' orderByItem)* ;

orderByItem: (singleValuedObjectPathExpression | simpleSubpath) (ASC | DESC)? ;

groupByClause: GROUP BY groupByItem (',' groupByItem)* ;

groupByItem: singleValuedObjectPathExpression ;

inputParameter: COLON IDENTIFICATION_VARIABLE ;

comparisonOperator
    : op=EQUAL
    | op='>'
    | op='>='
    | op='<'
    | op='<='
    | op=NOT_EQUAL
    ;

SELECT: 'SELECT' ;

ASK: 'ASK' ;

WHERE: 'WHERE' ;

NOT: 'NOT' ;

FROM: 'FROM' ;

JOIN: 'JOIN' ;

AND: 'AND' ;

OR: 'OR' ;

BY: 'BY' ;

OF: 'OF' ;

ORDER: 'ORDER' ;

GROUP: 'GROUP' ;

GRAPH: 'GRAPH' ;

OPTIONAL: 'OPTIONAL' ;

SERVICE: 'SERVICE' ;

SILENT: 'SILENT' ;

ASC: 'ASC' ;

DESC: 'DESC' ;

DISTINCT: 'DISTINCT' ;

COUNT: 'COUNT' ;

LIKE: 'LIKE' ;

IN: 'IN' ;

MEMBER: 'MEMBER' ;

USING: 'USING' ;

NAMED: 'NAMED' ;

EQUAL: '=' ;
NOT_EQUAL: '<>' | '!=' ;

DOT: '.' ;

QMARK: '"' ;

SQUOTE: '\'' ;

COLON: ':' ;

TRUE: 'TRUE';

FALSE: 'FALSE';

IDENTIFICATION_VARIABLE: (LOWERCASE | UPPERCASE | '_') (LOWERCASE | UPPERCASE | DIGIT | '_')* ;

STRING_LITERAL: QMARK ~["\r\n]* QMARK | SQUOTE ~['\r\n]* SQUOTE ;

IRI_REF: '<' ~[<>"{}|^`\\\u0000-\u0020]* '>' ;

INT_LITERAL: DIGIT+;

FLOAT_LITERAL: DIGIT* '.' DIGIT;

BOOLEAN_LITERAL: TRUE | FALSE;

TEXT: (LOWERCASE | UPPERCASE | DIGIT)+ ;

UPPERCASE: ('A'..'Z');

LOWERCASE: ('a'..'z');

DIGIT: ('0'..'9');

WHITESPACE: (' ')+ -> skip;
