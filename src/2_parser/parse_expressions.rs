use super::*;
use crate::tokenizer::{self, Token, TokenType};

impl<I: Iterator<Item = char>> Parser<I> {
    pub fn parse_class_id(&mut self) -> (Option<Token>, Token) {
        let name = self.id_or_invalid();
        if self
            .optional(TokenType::Symbol(tokenizer::Symbol::TICK))
            .is_some()
        {
            return (Some(name), self.id_or_invalid());
        };

        (None, name)
    }

    pub fn parse_type(&mut self) -> DataType {
        let start = self.tokens.peek().range.start;
        let (group, name) = self.parse_class_id();
        let mut curly_number = None;

        if group.is_none()
            && (name.content.eq_ignore_ascii_case("decimal")
                || name.content.eq_ignore_ascii_case("dec")
                || name.content.eq_ignore_ascii_case("blob"))
            && self
                .optional(TokenType::Symbol(tokenizer::Symbol::LCURLY))
                .is_some()
        {
            match self.optional(TokenType::Literal(tokenizer::Literal::NUMBER)) {
                Some(prec) => {
                    if self
                        .optional(TokenType::Symbol(tokenizer::Symbol::RCURLY))
                        .is_none()
                    {
                        let range = self.tokens.peek().range;
                        self.error(&"Expected '}'".into(), range);
                    }

                    if let Err(err) = prec.content.parse::<usize>() {
                        self.error(
                            &format!("Invalid precision, has to be positive integer ({})", err),
                            prec.range.clone(),
                        );
                    } else {
                        curly_number = Some(prec);
                    }
                }
                None => {
                    let range = self.tokens.peek().range;
                    self.error(&"Expected a Number Literal".into(), range);
                }
            }
        }

        DataType {
            group,
            name,
            curly_number,
            array_bounds: None,
            range: self.range_from(start),
        }
    }

    pub fn parse_expression_list(&mut self, is_sql: bool) -> ParseResultOk<Vec<Expression>> {
        let mut expressions = Vec::new();
        loop {
            let (expression, err) = self.parse_expression(is_sql);
            expressions.push(expression);

            if err.is_some() {
                return (expressions, err);
            }

            let Some(_) = self.optional(TokenType::Symbol(tokenizer::Symbol::COMMA)) else {
                return (expressions, None);
            };
        }
    }

    pub fn parse_expression_list_encapsulated(
        &mut self,
        is_sql: bool,
        starting_token: TokenType,
        ending_token: TokenType,
    ) -> ParseResultOk<Vec<Expression>> {
        let err = self.expect(starting_token).err();
        if err.is_some() || self.optional(ending_token).is_some() {
            return (Vec::new(), err);
        }

        let (expressions, mut err) = self.parse_expression_list(is_sql);
        if err.is_none() && self.optional(ending_token).is_none() {
            let range = self.tokens.peek().range;
            err = self
                .fatal::<()>(
                    &format!("Expected either ',' or {:#}", ending_token),
                    range,
                    true,
                )
                .err();
        }
        (expressions, err)
    }

    pub fn parse_array_declaration(&mut self) -> ParseResultOk<Expression> {
        let start = self.tokens.peek().range.start;
        let (expressions, err) = self.parse_expression_list_encapsulated(
            false,
            TokenType::Symbol(tokenizer::Symbol::LCURLY),
            TokenType::Symbol(tokenizer::Symbol::RCURLY),
        );

        (
            Expression {
                expression_type: ExpressionType::ArrayLiteral(expressions),
                range: self.range_from(start),
            },
            err,
        )
    }

    pub fn parse_expression(&mut self, is_sql: bool) -> ParseResultOk<Expression> {
        let start = self.tokens.peek().range.start;
        let mut err = None;

        let expression_type = match self.tokens.peek().token_type {
            TokenType::Symbol(tokenizer::Symbol::LPAREN) => {
                self.tokens.next();
                let expression;
                (expression, err) = self.parse_expression(is_sql);
                if err.is_none() {
                    err = self
                        .expect(TokenType::Symbol(tokenizer::Symbol::RPAREN))
                        .err();
                }
                ExpressionType::Parenthesized(Box::new(expression))
            }
            TokenType::Symbol(tokenizer::Symbol::LCURLY) if !is_sql => {
                let array;
                (array, err) = self.parse_array_declaration();
                array.expression_type
            }
            TokenType::Keyword(tokenizer::Keyword::NOT) => {
                self.tokens.next();
                let expression;
                (expression, err) = self.parse_expression(is_sql);
                ExpressionType::BooleanNot(Box::new(expression))
            }
            TokenType::Operator(
                operator @ (tokenizer::Operator::PLUS | tokenizer::Operator::MINUS),
            ) => {
                self.tokens.next();
                let expression;
                (expression, err) = self.parse_expression(is_sql);
                ExpressionType::UnaryOperation(operator, Box::new(expression))
            }
            TokenType::Keyword(tokenizer::Keyword::CREATE) if !is_sql => {
                self.tokens.next();

                match self.tokens.peek().token_type {
                    TokenType::Keyword(tokenizer::Keyword::USING) => {
                        self.tokens.next();
                        let class;
                        (class, err) = self.parse_expression(is_sql);
                        ExpressionType::CreateUsing(Box::new(class))
                    }
                    _ => ExpressionType::Create(DataType::simple(self.id_or_invalid())),
                }
            }
            TokenType::Literal(literal) => {
                let token = self.tokens.next();
                ExpressionType::Literal(Literal {
                    literal_type: literal,
                    content: token.content,
                    range: token.range,
                })
            }
            TokenType::Symbol(
                tokenizer::Symbol::RBRACE | tokenizer::Symbol::COMMA | tokenizer::Symbol::DOT,
            )
            | TokenType::IncrDecrOperator(_) => {
                let range = self.tokens.peek().range;
                self.error(&"Unexpected Token for Expression".into(), range);
                ExpressionType::Error
            }
            _ => {
                let lvalue;
                (lvalue, err) = self.parse_lvalue(is_sql);
                ExpressionType::LValue(lvalue)
            }
        };

        let mut expression = Expression {
            expression_type,
            range: self.range_from(start),
        };
        if err.is_some() {
            return (expression, err);
        }

        if let TokenType::IncrDecrOperator(operator) = self.tokens.peek().token_type {
            self.tokens.next();

            expression = Expression {
                range: self.range_from(start),
                expression_type: ExpressionType::IncrementDecrement(Box::new(expression), operator),
            }
        }

        if let TokenType::Operator(operator) = self.tokens.peek().token_type {
            self.tokens.next();
            let right_side;
            (right_side, err) = self.parse_expression(is_sql);

            fn insert_expression(
                left: Expression,
                operator: tokenizer::Operator,
                right: Expression,
            ) -> Expression {
                let range = left.range.clone().merged(&right.range);
                match right.expression_type {
                    ExpressionType::Operation(sub_left, sub_operator, sub_right)
                        if operator.precedence() <= sub_operator.precedence() =>
                    {
                        Expression {
                            range,
                            expression_type: ExpressionType::Operation(
                                Box::new(insert_expression(left, operator, *sub_left)),
                                sub_operator,
                                sub_right,
                            ),
                        }
                    }
                    _ => Expression {
                        range,
                        expression_type: ExpressionType::Operation(
                            Box::new(left),
                            operator,
                            Box::new(right),
                        ),
                    },
                }
            }

            expression = insert_expression(expression, operator, right_side);
        }

        (expression, err)
    }

    pub fn parse_lvalue(&mut self, is_sql: bool) -> ParseResultOk<LValue> {
        let start = self.tokens.peek().range.start;
        let colon = is_sql
            .then(|| self.optional(TokenType::Symbol(tokenizer::Symbol::COLON)))
            .flatten();
        let chain_start = self.tokens.peek().range.start;

        let keyword = match self.tokens.peek().token_type {
            TokenType::Keyword(kw @ (tokenizer::Keyword::THIS | tokenizer::Keyword::PARENT)) => {
                Some(kw)
            }
            TokenType::Keyword(kw @ tokenizer::Keyword::SUPER) if colon.is_none() || !is_sql => {
                Some(kw)
            }
            _ => None,
        };

        let mut previous = match keyword {
            Some(_) => Some({
                let token = self.tokens.next();
                LValue {
                    range: token.range.clone(),
                    lvalue_type: LValueType::Variable(VariableAccess {
                        name: token,
                        is_write: false,
                    }),
                }
            }),
            None => None,
        };

        let mut err = None;
        while err.is_none() {
            match &mut previous {
                Some(prev) => match self.tokens.peek().token_type {
                    TokenType::Symbol(tokenizer::Symbol::COLONCOLON) if !is_sql => {
                        let colon = self.tokens.next();

                        match prev.lvalue_type {
                            LValueType::Variable(VariableAccess {
                                name:
                                    Token {
                                        token_type:
                                            tokenizer::TokenType::Keyword(tokenizer::Keyword::SUPER)
                                            | tokenizer::TokenType::ID,
                                        ..
                                    },
                                ..
                            }) => {}
                            _ => {
                                self.error(
                                    &"Only super or ancestor methods can be indexed using '::'"
                                        .into(),
                                    colon.range,
                                );
                            }
                        }
                    }
                    TokenType::Symbol(tokenizer::Symbol::DOT) => {
                        let dot = self.tokens.next();

                        if let LValueType::Variable(access) = &prev.lvalue_type {
                            if let TokenType::Keyword(tokenizer::Keyword::SUPER) =
                                &access.name.token_type
                            {
                                self.error(
                                    &"Super methods have to be indexed using '::'".into(),
                                    dot.range,
                                );
                            }
                        }
                    }
                    TokenType::Symbol(tokenizer::Symbol::LBRACE) if !is_sql => {
                        let expressions;
                        (expressions, err) = self.parse_expression_list_encapsulated(
                            is_sql,
                            TokenType::Symbol(tokenizer::Symbol::LBRACE),
                            TokenType::Symbol(tokenizer::Symbol::RBRACE),
                        );

                        previous = Some(LValue {
                            range: self.range_from(chain_start),
                            lvalue_type: LValueType::Index(
                                Box::new(previous.take().unwrap()),
                                expressions,
                            ),
                        });

                        continue;
                    }
                    _ => break,
                },

                None => {}
            }

            match (
                self.tokens.peek().token_type,
                self.tokens.peek_nth(1).token_type,
            ) {
                (
                    TokenType::Keyword(tokenizer::Keyword::STATIC)
                    | TokenType::Keyword(tokenizer::Keyword::DYNAMIC)
                    | TokenType::Keyword(tokenizer::Keyword::EVENT)
                    | TokenType::Keyword(tokenizer::Keyword::POST),
                    _,
                )
                | (TokenType::Symbol(tokenizer::Symbol::LPAREN), _)
                | (_, TokenType::Symbol(tokenizer::Symbol::LPAREN)) => {
                    let mut dynamics = Vec::new();
                    let mut events = Vec::new();
                    let mut posts = Vec::new();
                    let mut statics = Vec::new();
                    if !is_sql
                    /* TODO(sql): || colon.is_some()*/
                    {
                        loop {
                            match self.tokens.peek().token_type {
                                TokenType::Keyword(tokenizer::Keyword::STATIC) => {
                                    statics.push(self.tokens.next())
                                }
                                TokenType::Keyword(tokenizer::Keyword::DYNAMIC) => {
                                    dynamics.push(self.tokens.next())
                                }
                                TokenType::Keyword(tokenizer::Keyword::EVENT) => {
                                    events.push(self.tokens.next())
                                }
                                TokenType::Keyword(tokenizer::Keyword::POST) => {
                                    posts.push(self.tokens.next())
                                }
                                _ => break,
                            }
                        }
                    }

                    let name_start = self.tokens.peek().range.start;
                    let name = self.id_or_invalid();

                    if !dynamics.is_empty() && !statics.is_empty() {
                        self.error(
                            &"Mixing DYNAMIC and STATIC is not allowed".into(),
                            name.range.clone(),
                        );
                    }
                    for dynamic in dynamics.iter().skip(1) {
                        self.error(
                            &"Cannot have multiple DYNAMIC keywords".into(),
                            dynamic.range.clone(),
                        );
                    }
                    for r#static in statics.iter().skip(1) {
                        self.error(
                            &"Cannot have multiple STATIC keywords".into(),
                            r#static.range.clone(),
                        );
                    }
                    for post in posts.iter().skip(1) {
                        self.error(
                            &"Cannot have multiple POST keywords".into(),
                            post.range.clone(),
                        );
                    }
                    for event in events.iter().skip(1) {
                        self.error(
                            &"Cannot have multiple EVENT keywords".into(),
                            event.range.clone(),
                        );
                    }

                    if let Some(LValueType::Variable(access)) =
                        previous.as_ref().map(|lvalue| &lvalue.lvalue_type)
                    {
                        if let (TokenType::Keyword(tokenizer::Keyword::SUPER), Some(dynamic)) =
                            (&access.name.token_type, dynamics.get(0))
                        {
                            self.error(
                                &"'SUPER::' calls do not support DYNAMIC".into(),
                                dynamic.range.clone(),
                            );
                        }
                    }

                    let arguments;
                    (arguments, err) = self.parse_expression_list_encapsulated(
                        is_sql,
                        TokenType::Symbol(tokenizer::Symbol::LPAREN),
                        TokenType::Symbol(tokenizer::Symbol::RPAREN),
                    );

                    let func = FunctionCall {
                        range: self.range_from(name_start),
                        name,
                        arguments,
                        dynamic: dynamics.into_iter().next(),
                        event: events.into_iter().next(),
                        post: posts.into_iter().next(),
                    };

                    previous = Some(LValue {
                        range: self.range_from(chain_start),
                        lvalue_type: match previous {
                            Some(prev) => LValueType::Method(Box::new(prev), func),
                            None => LValueType::Function(func),
                        },
                    });
                }
                _ => {
                    let var = VariableAccess {
                        name: self.id_or_invalid(),
                        is_write: false,
                    };

                    previous = Some(LValue {
                        range: self.range_from(chain_start),
                        lvalue_type: match previous {
                            Some(prev) => LValueType::Member(Box::new(prev), var),
                            None => LValueType::Variable(var),
                        },
                    });
                }
            }
        }

        let prev = previous.unwrap();
        (
            match colon {
                Some(colon) => LValue {
                    range: self.range_from(start),
                    lvalue_type: LValueType::SQLAccess(colon, Box::new(prev)),
                },
                None => prev,
            },
            err,
        )
    }
}
