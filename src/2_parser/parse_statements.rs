use super::*;
use crate::tokenizer::{self, Token, TokenType};

impl<I: Iterator<Item = char>> Parser<I> {
    pub fn parse_throw(&mut self) -> ParseResultOk<Statement> {
        let start = self.tokens.next().range.start;
        let (expression, err) = self.parse_expression(false);

        (
            Statement {
                range: self.range_from(start),
                statement_type: StatementType::Throw(expression),
            },
            err,
        )
    }

    pub fn parse_return(&mut self) -> ParseResultOk<Statement> {
        let start = self.tokens.next().range.start;
        let mut err = None;
        let value = match self.tokens.peek().token_type {
            TokenType::NEWLINE | TokenType::EOF => None,
            _ => {
                let expression;
                (expression, err) = self.parse_expression(false);
                Some(expression)
            }
        };

        (
            Statement {
                range: self.range_from(start),
                statement_type: StatementType::Return(value),
            },
            err,
        )
    }

    pub fn parse_destroy(&mut self) -> ParseResultOk<Statement> {
        let start = self.tokens.next().range.start;
        let (expression, err) = self.parse_expression(false);

        (
            Statement {
                range: self.range_from(start),
                statement_type: StatementType::Destroy(expression),
            },
            err,
        )
    }

    pub fn parse_variable_declaration(
        &mut self,
        constant: Option<Token>,
        allow_multiple: bool,
    ) -> ParseResultOk<Vec<Variable>> {
        let start = constant
            .as_ref()
            .map_or(self.tokens.peek().range.start, |token| token.range.start);
        let mut data_type = self.parse_type();

        let mut vars = Vec::new();
        let mut err = None;

        loop {
            let name = self.id_or_invalid();

            if self
                .optional(TokenType::Symbol(tokenizer::Symbol::LBRACE))
                .is_some()
            {
                let mut bounds = Vec::new();
                loop {
                    match self.tokens.peek().token_type {
                        TokenType::Symbol(tokenizer::Symbol::RBRACE) => {
                            self.tokens.next();
                            break;
                        }
                        TokenType::Symbol(tokenizer::Symbol::COMMA) if !bounds.is_empty() => {
                            self.tokens.next();
                        }
                        TokenType::Literal(tokenizer::Literal::NUMBER) if bounds.is_empty() => {}
                        _ => {
                            let range = self.tokens.peek().range;
                            err = self
                                .fatal::<()>(
                                    &if bounds.is_empty() {
                                        "Expected ']' or a Number Literal"
                                    } else {
                                        "Expected ']' or ','"
                                    }
                                    .into(),
                                    range,
                                    true,
                                )
                                .err();
                            break;
                        }
                    }

                    let first = match self.expect(TokenType::Literal(tokenizer::Literal::NUMBER)) {
                        Ok(first) => first,
                        Err(new_err) => {
                            err = Some(new_err);
                            break;
                        }
                    };
                    if self
                        .optional(TokenType::Keyword(tokenizer::Keyword::TO))
                        .is_some()
                    {
                        let second =
                            match self.expect(TokenType::Literal(tokenizer::Literal::NUMBER)) {
                                Ok(second) => second,
                                Err(new_err) => {
                                    err = Some(new_err);
                                    break;
                                }
                            };

                        bounds.push(ArrayBounds {
                            lower: Some(first),
                            upper: second,
                        });
                    } else {
                        bounds.push(ArrayBounds::single(first));
                    }
                }

                data_type.array_bounds = Some(bounds);
            }

            // TODO(diagnostics): descriptors are only allowed for instance variables
            let mut descriptors = None;
            if err.is_none() {
                (descriptors, err) = self.parse_descriptors().split();
            }

            let expression = if err.is_none()
                && self
                    .optional(TokenType::Operator(tokenizer::Operator::EQ))
                    .is_some()
            {
                let expression;
                (expression, err) = self.parse_expression(false);
                Some(expression)
            } else {
                None
            };

            let help = self.previous_comments();

            vars.push(Variable {
                help,

                range: self.range_from(start),
                data_type: data_type.clone(),
                access: VariableAccess {
                    name,
                    is_write: true,
                },
                constant: constant.is_some(),
                descriptors: descriptors.unwrap_or_default(),
                initial_value: expression,
            });

            if !allow_multiple
                || err.is_some()
                || self
                    .optional(TokenType::Symbol(tokenizer::Symbol::COMMA))
                    .is_none()
            {
                break;
            }
        }

        (vars, err)
    }

    pub fn parse_instance_variable_declaration(&mut self) -> ParseResultOk<Statement> {
        let start = self.tokens.peek().range.start;

        let base = match self.tokens.peek().token_type {
            TokenType::AccessType(
                access_type @ (tokenizer::AccessType::PUBLIC
                | tokenizer::AccessType::PRIVATE
                | tokenizer::AccessType::PROTECTED),
            ) => {
                self.tokens.next();
                Some(access_type)
            }
            _ => None,
        };

        let mut access = Access {
            read: base,
            write: base,
        };

        loop {
            if let TokenType::AccessType(access_type) = self.tokens.peek().token_type {
                let token = self.tokens.next();
                match access_type {
                    tokenizer::AccessType::PUBLIC
                    | tokenizer::AccessType::PRIVATE
                    | tokenizer::AccessType::PROTECTED => {
                        self.error(&"Only one Access Right allowed".into(), token.range);
                    }
                    tokenizer::AccessType::PRIVATEWRITE
                    | tokenizer::AccessType::PROTECTEDWRITE
                    | tokenizer::AccessType::SYSTEMWRITE => {
                        if let Some(write) = &mut access.write {
                            if write.is_general() {
                                if access_type.strictness() < write.strictness() {
                                    *write = access_type;
                                } else {
                                    self.error(
                                        &"Write Access needs to be less Strict than general Access"
                                            .into(),
                                        token.range,
                                    );
                                }
                            } else {
                                self.error(
                                    &"Cannot supply more than one Write Access".into(),
                                    token.range,
                                );
                            }
                        } else {
                            access.write = Some(access_type);
                        }
                    }
                    tokenizer::AccessType::PRIVATEREAD
                    | tokenizer::AccessType::PROTECTEDREAD
                    | tokenizer::AccessType::SYSTEMREAD => {
                        if let Some(read) = &mut access.read {
                            if read.is_general() {
                                if access_type.strictness() < read.strictness() {
                                    *read = access_type;
                                } else {
                                    self.error(
                                        &"Read Access needs to be less Strict than general Access"
                                            .into(),
                                        token.range,
                                    );
                                }
                            } else {
                                self.error(
                                    &"Cannot supply more than one Read Access".into(),
                                    token.range,
                                );
                            }
                        } else {
                            access.read = Some(access_type);
                        }
                    }
                }
            } else {
                break;
            }
        }

        let constant = self.optional(TokenType::Keyword(tokenizer::Keyword::CONSTANT));

        let (vars, err) = self.parse_variable_declaration(constant, true);

        (
            Statement {
                statement_type: StatementType::Declaration(
                    vars.into_iter()
                        .map(|variable| InstanceVariable {
                            access: access.clone(),
                            variable,
                        })
                        .collect(),
                ),
                range: self.range_from(start),
            },
            err,
        )
    }

    pub fn parse_expression_or_assignment(&mut self) -> ParseResult<Statement> {
        let start = self.tokens.peek().range.start;
        let (expression, mut err) = self.parse_expression(false);

        let special_assignment = match self.tokens.peek().token_type {
            TokenType::SpecialAssignment(operator) if err.is_none() => Some(operator),
            _ => None,
        };

        let (mut left, operator, right) = match special_assignment {
            Some(operator) => {
                self.tokens.next();
                let right;
                (right, err) = self.parse_expression(false);
                (expression, Some(operator), right)
            }
            None => match expression.expression_type {
                ExpressionType::Operation(left, tokenizer::Operator::EQ, right) => {
                    (*left, None, *right)
                }
                expression_type => {
                    return Ok((
                        Statement {
                            range: self.range_from(start),
                            statement_type: StatementType::Expression(Expression {
                                expression_type,
                                range: expression.range,
                            }),
                        },
                        err,
                    ));
                }
            },
        };
        // FIXME: how does this handle the case `x = y += 10` or `x = y = 10`

        if let Some((err, range)) = left.set_write() {
            self.error(&err, range);
        }
        match left.expression_type {
            ExpressionType::LValue(lvalue) => Ok((
                Statement {
                    range: self.range_from(start),
                    statement_type: StatementType::Assignment(lvalue, operator, right),
                },
                err,
            )),
            _ => Err(err.unwrap_or(ParseError::UnexpectedToken)),
        }
    }

    pub fn parse_if_statement(&mut self) -> ParseResultOk<Statement> {
        let start = self.tokens.next().range.start;

        let (condition, mut err) = self.parse_expression(false);
        if err.is_none() {
            err = self
                .expect(TokenType::Keyword(tokenizer::Keyword::THEN))
                .err();
        }

        let mut ifs = IfStatement {
            condition,
            statements: Vec::new(),
            elseif_statements: Vec::new(),
            else_statements: Vec::new(),
        };

        if err.is_none() && self.tokens.peek().token_type != TokenType::NEWLINE {
            let (statement, mut err) = self.parse_statement().split();
            ifs.statements.extend(statement);

            while err.is_none() {
                match self.tokens.peek().token_type {
                    TokenType::Keyword(tokenizer::Keyword::ELSEIF) => {
                        self.tokens.next();
                        let condition;
                        (condition, err) = self.parse_expression(false);

                        if err.is_none() {
                            let statement;
                            (statement, err) = self.parse_statement().split();
                            ifs.elseif_statements
                                .push((condition, statement.into_iter().collect()));
                        }
                    }
                    TokenType::Keyword(tokenizer::Keyword::ELSE) => {
                        self.tokens.next();
                        let statement;
                        (statement, err) = self.parse_statement().split();
                        ifs.else_statements.extend(statement);
                    }
                    _ => break,
                }
            }

            return (
                Statement {
                    range: self.range_from(start),
                    statement_type: StatementType::If(ifs),
                },
                err,
            );
        }

        if err.is_none() {
            self.expect_newline().ok();
        }

        let mut part = tokenizer::Keyword::IF;
        'outer: loop {
            loop {
                match self.tokens.peek().token_type {
                    TokenType::Keyword(tokenizer::Keyword::END) => {
                        match self.tokens.peek_nth(1).token_type {
                            TokenType::Keyword(tokenizer::Keyword::IF) => {
                                self.tokens.next();
                                self.tokens.next();
                                break 'outer;
                            }
                            _ => {
                                let range = self.tokens.peek().range;
                                self.fatal::<()>(
                                    &"Dangling END keyword, did you mean END IF".into(),
                                    range,
                                    true,
                                )
                                .ok();
                            }
                        }
                    }
                    TokenType::EOF => {
                        let eof_range = self.tokens.peek().range;
                        err = self
                            .fatal::<()>(
                                &"Unexpected EOF, expected END IF".into(),
                                eof_range,
                                false,
                            )
                            .err();
                        break 'outer;
                    }

                    TokenType::Keyword(tokenizer::Keyword::ELSE) => {
                        part = tokenizer::Keyword::ELSE;
                        self.tokens.next();
                        self.expect_newline().ok();
                        break;
                    }
                    TokenType::Keyword(tokenizer::Keyword::ELSEIF) => {
                        part = tokenizer::Keyword::ELSEIF;
                        self.tokens.next();

                        let (condition, err) = self.parse_expression(false);
                        if err.is_none()
                            && self
                                .expect(TokenType::Keyword(tokenizer::Keyword::THEN))
                                .is_ok()
                        {
                            self.expect_newline().ok();
                        }

                        ifs.elseif_statements.push((condition, Vec::new()));
                        break;
                    }
                    _ => {
                        if let Some(statement) = self.parse_statement_full() {
                            match part {
                                tokenizer::Keyword::IF => &mut ifs.statements,
                                tokenizer::Keyword::ELSEIF => {
                                    &mut ifs.elseif_statements.last_mut().unwrap().1
                                }
                                tokenizer::Keyword::ELSE => &mut ifs.else_statements,
                                _ => unreachable!(),
                            }
                            .push(statement);
                        }
                    }
                }
            }
        }

        (
            Statement {
                range: self.range_from(start),
                statement_type: StatementType::If(ifs),
            },
            err,
        )
    }

    pub fn parse_for_loop(&mut self) -> ParseResult<Statement> {
        let start = self.tokens.next().range.start;

        let name = self.id_or_invalid();
        self.expect(TokenType::Operator(tokenizer::Operator::EQ))?;
        let from = Ok(self.parse_expression(false)).must()?;
        self.expect(TokenType::Keyword(tokenizer::Keyword::TO))?;
        let stop = Ok(self.parse_expression(false)).must()?;

        let (step, mut err) = match self.optional(TokenType::Keyword(tokenizer::Keyword::STEP)) {
            Some(_) => Ok(self.parse_expression(false)).split(),
            _ => (None, None),
        };
        if err.is_none() {
            self.expect_newline().ok();
        }

        let mut statements = Vec::new();
        loop {
            match self.tokens.peek().token_type {
                TokenType::Keyword(tokenizer::Keyword::END) => {
                    let end_range = self.tokens.next().range;
                    match self.tokens.peek().token_type {
                        TokenType::Keyword(tokenizer::Keyword::FOR) => {
                            self.tokens.next();
                            break;
                        }
                        _ => {
                            self.fatal::<()>(
                                &"Dangling END keyword, did you mean END FOR".into(),
                                end_range,
                                true,
                            )
                            .ok();
                        }
                    };
                }
                TokenType::Keyword(tokenizer::Keyword::NEXT) => {
                    self.tokens.next();
                    break;
                }
                TokenType::EOF => {
                    let eof_range = self.tokens.peek().range;
                    err = self
                        .fatal::<()>(
                            &"Unexpected EOF, expected NEXT or END FOR".into(),
                            eof_range,
                            false,
                        )
                        .err();
                    break;
                }
                _ => {
                    if let Some(statement) = self.parse_statement_full() {
                        statements.push(statement);
                    }
                }
            }
        }

        Ok((
            Statement {
                range: self.range_from(start),
                statement_type: StatementType::ForLoop(ForLoopStatement {
                    statements,
                    start: from,
                    stop,
                    step,
                    variable: LValue {
                        range: name.range.clone(),
                        lvalue_type: LValueType::Variable(VariableAccess {
                            name,
                            is_write: true,
                        }),
                    },
                }),
            },
            err,
        ))
    }

    pub fn parse_while_loop(&mut self) -> ParseResultOk<Statement> {
        let do_token = self.tokens.next();
        let start = do_token.range.start;
        let is_inversed;
        let mut is_until = false;

        let (mut condition, mut err) = match self.tokens.peek().token_type {
            TokenType::Keyword(
                keyword @ (tokenizer::Keyword::WHILE | tokenizer::Keyword::UNTIL),
            ) => {
                self.tokens.next();

                is_inversed = false;
                is_until = keyword == tokenizer::Keyword::UNTIL;

                let (condition, err) = self.parse_expression(false);
                (Some(condition), err)
            }
            _ => {
                is_inversed = true;
                (None, None)
            }
        };

        if err.is_none() {
            self.expect_newline().ok();
        }

        err = None;
        let mut statements = Vec::new();
        loop {
            match self.tokens.peek().token_type {
                TokenType::Keyword(tokenizer::Keyword::LOOP) => {
                    self.tokens.next();
                    break;
                }
                TokenType::Keyword(tokenizer::Keyword::END) => {
                    let range = self.tokens.peek().range;
                    self.fatal::<()>(
                        &"Dangling END keyword, did you mean LOOP".into(),
                        range,
                        true,
                    )
                    .ok();
                }
                TokenType::EOF => {
                    let eof_range = self.tokens.peek().range;
                    err = self
                        .fatal::<()>(&"Unexpected EOF, expected LOOP".into(), eof_range, false)
                        .err();
                    break;
                }
                _ => {
                    if let Some(statement) = self.parse_statement_full() {
                        statements.push(statement);
                    }
                }
            }
        }

        let condition_start = self.tokens.peek().range.start;
        if err.is_none() && is_inversed {
            (condition, err) = match self.tokens.peek().token_type {
                TokenType::Keyword(
                    keyword @ (tokenizer::Keyword::WHILE | tokenizer::Keyword::UNTIL),
                ) => {
                    self.tokens.next();
                    is_until = keyword == tokenizer::Keyword::UNTIL;
                    let (condition, err) = self.parse_expression(false);
                    (Some(condition), err)
                }
                _ => (
                    None,
                    self.fatal::<()>(
                        &"Expected either WHILE or UNTIL".into(),
                        do_token.range,
                        true,
                    )
                    .err(),
                ),
            }
        }

        let condition = condition.unwrap_or_else(|| Expression {
            expression_type: ExpressionType::Error,
            range: self.range_from(condition_start),
        });

        (
            Statement {
                range: self.range_from(start),
                statement_type: StatementType::WhileLoop(WhileLoopStatement {
                    condition,
                    is_inversed,
                    is_until,
                    statements,
                }),
            },
            err,
        )
    }

    pub fn parse_try_catch(&mut self) -> ParseResultOk<Statement> {
        let start = self.tokens.next().range.start;
        self.expect_newline().ok();

        let mut try_statements = Vec::new();
        loop {
            match self.tokens.peek().token_type {
                TokenType::Keyword(
                    tokenizer::Keyword::CATCH
                    | tokenizer::Keyword::FINALLY
                    | tokenizer::Keyword::END,
                )
                | TokenType::EOF => break,
                _ => {
                    if let Some(statement) = self.parse_statement_full() {
                        try_statements.push(statement)
                    }
                }
            }
        }

        let mut catches = Vec::new();

        if let TokenType::Keyword(tokenizer::Keyword::CATCH) = self.tokens.peek().token_type {
            loop {
                self.tokens.next();
                let var = loop {
                    if self
                        .expect(TokenType::Symbol(tokenizer::Symbol::LPAREN))
                        .is_err()
                    {
                        break None;
                    }

                    let var_start = self.tokens.peek().range.start;
                    let data_type = self.parse_type();

                    let name = self.id_or_invalid();
                    let range = self.range_from(var_start);

                    let help = self.previous_comments();

                    if self
                        .expect(TokenType::Symbol(tokenizer::Symbol::RPAREN))
                        .is_ok()
                    {
                        self.expect_newline().ok();
                    }

                    break Some((data_type, name, help, range));
                };

                let mut statements = Vec::new();
                let exit = loop {
                    match self.tokens.peek().token_type.clone() {
                        TokenType::Keyword(tokenizer::Keyword::END) => {
                            match self.tokens.peek_nth(1).token_type {
                                TokenType::Keyword(tokenizer::Keyword::TRY) => break true,
                                _ => {
                                    let range = self.tokens.peek().range;
                                    self.fatal::<()>(
                                        &"Dangling END keyword, did you mean END TRY".into(),
                                        range,
                                        true,
                                    )
                                    .ok();
                                }
                            };
                        }
                        TokenType::Keyword(tokenizer::Keyword::FINALLY) | TokenType::EOF => {
                            break true
                        }
                        TokenType::Keyword(tokenizer::Keyword::CATCH) => break false,
                        _ => {
                            if let Some(statement) = self.parse_statement_full() {
                                statements.push(statement)
                            }
                        }
                    }
                };

                match var {
                    Some((data_type, name, help, range)) => catches.push((
                        Statement {
                            statement_type: StatementType::Declaration(vec![InstanceVariable {
                                access: Access {
                                    read: None,
                                    write: None,
                                },
                                variable: Variable {
                                    help,

                                    range: range.clone(),
                                    constant: false,
                                    data_type,
                                    access: VariableAccess {
                                        name,
                                        is_write: true,
                                    },
                                    descriptors: Vec::new(),
                                    initial_value: None,
                                },
                            }]),
                            range,
                        },
                        statements,
                    )),
                    None => match catches.get_mut(0) {
                        Some((_, existing_statements)) => existing_statements,
                        None => &mut try_statements,
                    }
                    .extend(statements),
                }

                if exit {
                    break;
                }
            }
        }

        let finally = if self
            .optional(TokenType::Keyword(tokenizer::Keyword::FINALLY))
            .is_some()
        {
            self.expect_newline().ok();

            let mut statements = Vec::new();

            loop {
                match self.tokens.peek().token_type.clone() {
                    TokenType::Keyword(tokenizer::Keyword::END) => {
                        match self.tokens.peek_nth(1).token_type {
                            TokenType::Keyword(tokenizer::Keyword::TRY) => break,
                            _ => {
                                let range = self.tokens.peek().range;
                                self.fatal::<()>(
                                    &"Dangling END keyword, did you mean END TRY".into(),
                                    range,
                                    true,
                                )
                                .ok();
                            }
                        };
                    }
                    TokenType::EOF => break,
                    _ => {
                        if let Some(statement) = self.parse_statement_full() {
                            statements.push(statement)
                        }
                    }
                }
            }

            Some(statements)
        } else {
            None
        };

        let mut err = None;
        if self.tokens.peek().token_type == TokenType::EOF {
            let eof_range = self.tokens.peek().range;
            err = self
                .fatal::<()>(&"Unexpected EOF, expected END TRY".into(), eof_range, false)
                .err();
        } else {
            self.tokens.next();
            self.tokens.next();
        }

        (
            Statement {
                range: self.range_from(start),
                statement_type: StatementType::TryCatch(TryCatchStatement {
                    statements: try_statements,
                    catches,
                    finally,
                }),
            },
            err,
        )
    }

    pub fn parse_choose_case(&mut self) -> ParseResult<Statement> {
        let start = self.tokens.next().range.start;
        self.expect(TokenType::Keyword(tokenizer::Keyword::CASE))?;

        let (choose, mut err) = self.parse_expression(false);
        if err.is_none() {
            self.expect_newline().ok();
        }

        let mut cases = Vec::new();

        'outer: loop {
            match self.tokens.peek().token_type {
                TokenType::Keyword(tokenizer::Keyword::END) => {
                    match self.tokens.peek_nth(1).token_type {
                        TokenType::Keyword(tokenizer::Keyword::CHOOSE) => {
                            self.tokens.next();
                            self.tokens.next();
                            break;
                        }
                        _ => {
                            let range = self.tokens.peek().range;
                            self.fatal::<()>(
                                &"Dangling END keyword, did you mean END CHOOSE".into(),
                                range,
                                true,
                            )
                            .ok();
                        }
                    };
                }
                TokenType::EOF => {
                    let eof_range = self.tokens.peek().range;
                    err = self
                        .fatal::<()>(
                            &"Unexpected EOF, expected END CHOOSE".into(),
                            eof_range,
                            false,
                        )
                        .err();
                    break;
                }
                _ => {}
            }
            if self
                .expect(TokenType::Keyword(tokenizer::Keyword::CASE))
                .is_err()
            {
                break;
            }

            let mut specifiers = Vec::new();
            loop {
                let specifier_start = self.tokens.peek().range.start;
                match self.tokens.peek().token_type {
                    TokenType::Keyword(tokenizer::Keyword::IS) => {
                        self.tokens.next();
                        let operator = match self.tokens.peek().token_type {
                            TokenType::Operator(
                                operator @ (tokenizer::Operator::GTE
                                | tokenizer::Operator::GT
                                | tokenizer::Operator::LTE
                                | tokenizer::Operator::LT),
                            ) => operator,
                            _ => {
                                let range = self.tokens.peek().range;
                                err = self
                                    .fatal::<()>(
                                        &"Expected a Comparison Operator (>=, >, <=, <)".into(),
                                        range,
                                        true,
                                    )
                                    .err();
                                break;
                            }
                        };
                        self.tokens.next();

                        let expression;
                        (expression, err) = self.parse_expression(false);

                        specifiers.push(CaseSpecifier {
                            range: self.range_from(specifier_start),
                            specifier_type: CaseSpecifierType::Is(operator, expression),
                        });
                    }
                    TokenType::Keyword(tokenizer::Keyword::ELSE) => {
                        self.tokens.next();
                        specifiers.push(CaseSpecifier {
                            specifier_type: CaseSpecifierType::Else,
                            range: self.range_from(specifier_start),
                        });
                    }
                    _ => {
                        let expression;
                        (expression, err) = self.parse_expression(false);

                        match expression.expression_type {
                            ExpressionType::Literal(Literal {
                                literal_type: tokenizer::Literal::NUMBER,
                                ..
                            })
                            | ExpressionType::LValue(LValue {
                                lvalue_type: LValueType::Variable(_) | LValueType::Member(..),
                                ..
                            }) if err.is_none()
                                && self
                                    .optional(TokenType::Keyword(tokenizer::Keyword::TO))
                                    .is_some() =>
                            {
                                let up_to;
                                (up_to, err) = self.parse_expression(false);

                                specifiers.push(CaseSpecifier {
                                    range: self.range_from(specifier_start),
                                    specifier_type: CaseSpecifierType::To(expression, up_to),
                                })
                            }
                            ExpressionType::Literal(_)
                            | ExpressionType::LValue(LValue {
                                lvalue_type: LValueType::Variable(_) | LValueType::Member(..),
                                ..
                            }) => specifiers.push(CaseSpecifier {
                                range: self.range_from(specifier_start),
                                specifier_type: CaseSpecifierType::Literals(expression),
                            }),
                            _ => {
                                if err.is_none() {
                                    err = self
                                        .fatal::<()>(
                                            &format!(
                                                "Expected one of (LITERAL, CONSTANT, IS, ELSE) got {:?}",
                                                expression.expression_type
                                            ),
                                            expression.range,
                                            true,
                                        )
                                        .err();
                                    break;
                                }
                            }
                        }
                    }
                };

                if err.is_some() {
                    break;
                }

                match self.tokens.peek().token_type {
                    TokenType::Symbol(tokenizer::Symbol::COMMA) => {
                        self.tokens.next();
                    }
                    TokenType::NEWLINE => {
                        self.tokens.next();
                        break;
                    }
                    _ => {
                        let range = self.tokens.peek().range;
                        self.fatal::<()>(&"Expected either ',' or a Newline".into(), range, true)
                            .ok();
                        break;
                    }
                }
            }

            let mut statements = Vec::new();

            loop {
                match self.tokens.peek().token_type {
                    TokenType::Keyword(tokenizer::Keyword::END) => {
                        match self.tokens.peek_nth(1).token_type {
                            TokenType::Keyword(tokenizer::Keyword::CHOOSE) => {
                                self.tokens.next();
                                self.tokens.next();
                                cases.push((specifiers, statements));
                                break 'outer;
                            }
                            _ => {
                                let range = self.tokens.peek().range;
                                self.fatal::<()>(
                                    &"Dangling END keyword, did you mean END CHOOSE".into(),
                                    range,
                                    true,
                                )
                                .ok();
                            }
                        };
                    }
                    TokenType::Keyword(tokenizer::Keyword::CASE) | TokenType::EOF => {
                        cases.push((specifiers, statements));
                        break;
                    }
                    _ => {
                        if let Some(statement) = self.parse_statement_full() {
                            statements.push(statement)
                        }
                    }
                }
            }
        }

        Ok((
            Statement {
                range: self.range_from(start),
                statement_type: StatementType::Choose(ChooseCaseStatement { choose, cases }),
            },
            err,
        ))
    }

    pub fn parse_call_statement(&mut self) -> ParseResult<Statement> {
        let call_token = self.tokens.next();
        let start = call_token.range.start;

        let call_type = match self.tokens.peek().token_type {
            TokenType::Keyword(tokenizer::Keyword::SUPER) => {
                self.tokens.next();
                CallType::Super
            }
            TokenType::ID => {
                let (group, name) = self.parse_class_id();
                CallType::Ancestor(GroupedName::new(group, name))
            }
            _ => {
                return self.fatal(
                    &"Expected SUPER or an Ancestor Class".into(),
                    call_token.range,
                    true,
                );
            }
        };

        self.expect(TokenType::Symbol(tokenizer::Symbol::COLONCOLON))?;

        let (lvalue, err) = self.parse_lvalue(false);

        let function = match lvalue.lvalue_type {
            LValueType::Function(function) => function,
            LValueType::Variable(function_name) => FunctionCall {
                range: function_name.name.range.clone(),
                name: function_name.name,
                arguments: vec![],
                dynamic: None,
                event: None,
                post: None,
            },
            _ => {
                return self.fatal(&"Expected Function Name or Call".into(), lvalue.range, true);
            }
        };

        Ok((
            Statement {
                range: self.range_from(start),
                statement_type: StatementType::Call(CallStatement {
                    call_type,
                    function,
                }),
            },
            err,
        ))
    }

    pub fn parse_statement(&mut self) -> ParseResult<Statement> {
        match self.tokens.peek().token_type {
            TokenType::Keyword(tokenizer::Keyword::CONSTANT) => {
                Ok(self.parse_instance_variable_declaration())
            }
            TokenType::Keyword(tokenizer::Keyword::THROW) => Ok(self.parse_throw()),
            TokenType::Keyword(tokenizer::Keyword::DESTROY) => Ok(self.parse_destroy()),
            TokenType::Keyword(tokenizer::Keyword::IF) => Ok(self.parse_if_statement()),
            TokenType::Keyword(tokenizer::Keyword::RETURN) => Ok(self.parse_return()),
            TokenType::Keyword(tokenizer::Keyword::FOR) => self.parse_for_loop(),
            TokenType::Keyword(tokenizer::Keyword::DO) => Ok(self.parse_while_loop()),
            TokenType::Keyword(tokenizer::Keyword::TRY) => Ok(self.parse_try_catch()),
            TokenType::Keyword(tokenizer::Keyword::CHOOSE) => self.parse_choose_case(),
            TokenType::Keyword(tokenizer::Keyword::CALL) => self.parse_call_statement(),
            TokenType::Keyword(tokenizer::Keyword::GOTO) => {
                let start = self.tokens.next().range.start;
                let label = self.tokens.next();
                Self::ok(Statement {
                    range: self.range_from(start),
                    statement_type: StatementType::Goto(label),
                })
            }
            TokenType::Keyword(tokenizer::Keyword::EXIT) => {
                let range = self.tokens.next().range;
                Self::ok(Statement {
                    range,
                    statement_type: StatementType::Exit,
                })
            }
            TokenType::Keyword(tokenizer::Keyword::CONTINUE) => {
                let range = self.tokens.next().range;
                Self::ok(Statement {
                    range,
                    statement_type: StatementType::Continue,
                })
            }
            TokenType::Keyword(tokenizer::Keyword::HALT) => {
                let range = self.tokens.next().range;
                Self::ok(Statement {
                    range,
                    statement_type: StatementType::Halt,
                })
            }
            TokenType::Keyword(
                tokenizer::Keyword::OPEN
                | tokenizer::Keyword::CLOSE
                | tokenizer::Keyword::COMMIT
                | tokenizer::Keyword::CONNECT
                | tokenizer::Keyword::DECLARE
                | tokenizer::Keyword::DELETE
                | tokenizer::Keyword::DISCONNECT
                | tokenizer::Keyword::EXECUTE
                | tokenizer::Keyword::FETCH
                | tokenizer::Keyword::INSERT
                | tokenizer::Keyword::ROLLBACK
                | tokenizer::Keyword::SELECT
                | tokenizer::Keyword::SELECTBLOB
                | tokenizer::Keyword::UPDATE
                | tokenizer::Keyword::UPDATEBLOB,
            ) => self
                .parse_sql_statement()
                .map(|statement| (statement, None))
                .ok_or(ParseError::UnexpectedToken),
            TokenType::ID => match self.tokens.peek_nth(1).token_type {
                TokenType::ID => Ok(self.parse_instance_variable_declaration()),
                TokenType::Symbol(tokenizer::Symbol::COLON) => {
                    let colon = self.tokens.next();
                    self.tokens.next();
                    Self::ok(Statement {
                        range: self.range_from(colon.range.start),
                        statement_type: StatementType::Label(colon),
                    })
                }
                _ => self.parse_expression_or_assignment(),
            },

            _ => self.parse_expression_or_assignment(),
        }
    }

    pub fn parse_statement_full(&mut self) -> Option<Statement> {
        if self.tokens.peek().token_type == TokenType::NEWLINE {
            self.tokens.next();
            return None;
        }

        let (statement, err) = self.parse_statement().ok()?;

        // SQL statements consume their terminating ';' themselves
        if !matches!(statement.statement_type, StatementType::SQL(_)) && err.is_none() {
            self.expect_newline().ok();
        }

        Some(statement)
    }
}
