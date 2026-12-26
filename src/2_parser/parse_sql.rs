use super::*;
use crate::{
    check_enum,
    tokenizer::{self, Token, TokenType},
    unwrap_enum,
};

impl<I: Iterator<Item = char>> Parser<I> {
    pub fn parse_sql_lvalues(&mut self, is_into: bool) -> ParseResultOk<Vec<LValue>> {
        let mut intos = Vec::new();
        loop {
            let (mut lvalue, err) = self.parse_lvalue(true);

            if is_into {
                if !matches!(&lvalue.lvalue_type, LValueType::SQLAccess(..)) {
                    self.error(
                        &"Expected ':<Variable or Member>'".into(),
                        lvalue.range.clone(),
                    );
                }
            } else {
                if let LValueType::SQLAccess(_, access) = &lvalue.lvalue_type {
                    if !matches!(
                        access.lvalue_type,
                        LValueType::Variable(..) | LValueType::Member(..)
                    ) {
                        self.error(
                            &"Expected ':<Variable or Member>'".into(),
                            access.range.clone(),
                        );
                    }
                }
            }

            if is_into {
                if let Some((err, range)) = lvalue.set_write() {
                    self.error(&err, range);
                }
            }
            intos.push(lvalue);

            if err.is_some() {
                return (intos, err);
            }

            let Some(_) = self.optional(TokenType::Symbol(tokenizer::Symbol::COMMA)) else {
                return (intos, None);
            };
        }
    }

    fn optional_using(&mut self) -> UsingTranscation {
        if self
            .optional(TokenType::Keyword(tokenizer::Keyword::USING))
            .is_some()
        {
            let trans = self.id_or_invalid();
            Some(LValue {
                range: trans.range.clone(),
                lvalue_type: LValueType::Variable(VariableAccess {
                    name: trans,
                    is_write: true,
                }),
            })
        } else {
            None
        }
    }

    // KEYWORD ID;
    fn parse_sql_with_id(&mut self, constructor: fn(Token) -> SQLStatement) -> Statement {
        let start = self.tokens.next().range.start;
        let id = self.id_or_invalid();

        Statement {
            statement_type: StatementType::SQL(constructor(id)),
            range: self.range_from(start),
        }
    }

    // KEYWORD ID USING ID;
    fn parse_sql_with_using(
        &mut self,
        constructor: fn(UsingTranscation) -> SQLStatement,
    ) -> Statement {
        let start = self.tokens.next().range.start;
        let transaction = self.optional_using();

        Statement {
            statement_type: StatementType::SQL(constructor(transaction)),
            range: self.range_from(start),
        }
    }

    fn parse_sql_declare(&mut self) -> ParseResult<Statement> {
        let start = self.tokens.next().range.start;
        let name = self.id_or_invalid();

        match self.tokens.peek().token_type {
            TokenType::Keyword(tokenizer::Keyword::CURSOR) => {
                self.tokens.next();
                self.expect(TokenType::Keyword(tokenizer::Keyword::FOR))?;

                let (stmt, err) = self.parse_sql_select()?;
                let select = unwrap_enum!(
                    unwrap_enum!(stmt.statement_type, StatementType::SQL),
                    SQLStatement::SELECT
                );

                Ok((
                    Statement {
                        statement_type: StatementType::SQL(SQLStatement::DECLARE_CURSOR(
                            name, select,
                        )),
                        range: self.range_from(start),
                    },
                    err,
                ))
            }
            TokenType::Keyword(tokenizer::Keyword::PROCEDURE) => {
                self.tokens.next();
                self.expect(TokenType::Keyword(tokenizer::Keyword::FOR))?;
                let stored_procedure_name = self.id_or_invalid();

                let mut params = Vec::new();
                let mut err = None;
                loop {
                    let Some(_) = self.optional(TokenType::Symbol(tokenizer::Symbol::AT)) else {
                        break;
                    };

                    let param_name = self.id_or_invalid();

                    err = self
                        .expect(TokenType::Operator(tokenizer::Operator::EQ))
                        .err();

                    if err.is_none() {
                        let expr;
                        (expr, err) = self.parse_expression(true);
                        params.push((param_name, expr));
                    }

                    if err.is_some()
                        || self
                            .optional(TokenType::Symbol(tokenizer::Symbol::COMMA))
                            .is_none()
                    {
                        break;
                    };
                }

                let transaction = if err.is_none() {
                    self.optional_using()
                } else {
                    None
                };

                Ok((
                    Statement {
                        statement_type: StatementType::SQL(SQLStatement::DECLARE_PROCEDURE(
                            SQLDeclareProcedureStatement {
                                procedure_name: name,
                                stored_procedure_name,
                                params,
                                transaction,
                            },
                        )),
                        range: self.range_from(start),
                    },
                    err,
                ))
            }
            _ => {
                let range = self.tokens.peek().range;
                self.fatal(&"Expected either CURSOR or PROCEDURE".into(), range, true)
            }
        }
    }

    fn parse_sql_fetch(&mut self) -> ParseResult<Statement> {
        let start = self.tokens.next().range.start;

        let cursor_or_procedure = self.id_or_invalid();
        self.expect(TokenType::Keyword(tokenizer::Keyword::INTO))?;

        let (intos, err) = self.parse_sql_lvalues(true);

        Ok((
            Statement {
                statement_type: StatementType::SQL(SQLStatement::FETCH(cursor_or_procedure, intos)),
                range: self.range_from(start),
            },
            err,
        ))
    }

    fn parse_sql_delete(&mut self) -> ParseResult<Statement> {
        let start = self.tokens.next().range.start;

        self.expect(TokenType::Keyword(tokenizer::Keyword::FROM))?;
        let table = self.id_or_invalid();

        self.expect(TokenType::Keyword(tokenizer::Keyword::WHERE))?;

        if self
            .optional(TokenType::Keyword(tokenizer::Keyword::CURRENT))
            .is_some()
        {
            self.expect(TokenType::Keyword(tokenizer::Keyword::OF))?;
            let cursor = self.id_or_invalid();

            Self::ok(Statement {
                statement_type: StatementType::SQL(SQLStatement::DELETE_OF_CURSOR(table, cursor)),
                range: self.range_from(start),
            })
        } else {
            let (clause, err) = self.parse_expression(true);

            let transaction = if err.is_none() {
                self.optional_using()
            } else {
                None
            };

            Ok((
                Statement {
                    statement_type: StatementType::SQL(SQLStatement::DELETE(
                        table,
                        clause,
                        transaction,
                    )),
                    range: self.range_from(start),
                },
                err,
            ))
        }
    }

    fn parse_sql_select(&mut self) -> ParseResult<Statement> {
        let is_blob = match self.tokens.peek().token_type {
            TokenType::Keyword(tokenizer::Keyword::SELECT) => false,
            TokenType::Keyword(tokenizer::Keyword::SELECTBLOB) => true,
            _ => unreachable!(),
        };
        let start = self.tokens.next().range.start;

        let lparen = self.optional(TokenType::Symbol(tokenizer::Symbol::LPAREN));

        let fields = Ok(self.parse_expression_list(true)).must()?;

        if lparen.is_some() {
            self.expect(TokenType::Symbol(tokenizer::Symbol::RPAREN))?;
        }

        self.expect(TokenType::Keyword(tokenizer::Keyword::INTO))?;

        // let lparen = self.optional(TokenType::Symbol(tokenizer::Symbol::LPAREN))?;

        let intos = Ok(self.parse_sql_lvalues(true)).must()?;

        // if lparen.is_some() {
        //     ret_res!(self.expect(TokenType::Symbol(tokenizer::Symbol::RPAREN))?);
        // }

        self.expect(TokenType::Keyword(tokenizer::Keyword::FROM))?;
        let table = self.id_or_invalid();

        let (clause, err) = if self
            .optional(TokenType::Keyword(tokenizer::Keyword::WHERE))
            .is_some()
        {
            Ok(self.parse_expression(true)).split()
        } else {
            (None, None)
        };

        let transaction = if err.is_none() {
            self.optional_using()
        } else {
            None
        };

        Ok((
            Statement {
                statement_type: StatementType::SQL(SQLStatement::SELECT(SQLSelectStatement {
                    is_blob,
                    fields,
                    intos,
                    table,
                    clause,
                    transaction,
                })),
                range: self.range_from(start),
            },
            err,
        ))
    }

    fn parse_sql_insert(&mut self) -> ParseResult<Statement> {
        let start = self.tokens.next().range.start;

        self.expect(TokenType::Keyword(tokenizer::Keyword::INTO))?;

        let table = self.id_or_invalid();

        self.expect(TokenType::Symbol(tokenizer::Symbol::LPAREN))?;
        let fields = Ok(self.parse_sql_lvalues(false)).must()?;
        self.expect(TokenType::Symbol(tokenizer::Symbol::RPAREN))?;

        self.expect(TokenType::Keyword(tokenizer::Keyword::VALUES))?;

        let mut err;
        let mut values = Vec::new();
        loop {
            let value;
            (value, err) = self.parse_expression_list_encapsulated(
                true,
                TokenType::Symbol(tokenizer::Symbol::LPAREN),
                TokenType::Symbol(tokenizer::Symbol::RPAREN),
            );
            values.push(value);

            if err.is_some() {
                break;
            }

            let Some(_) = self.optional(TokenType::Symbol(tokenizer::Symbol::COMMA)) else {
                break;
            };
        }

        let transaction = if err.is_none() {
            self.optional_using()
        } else {
            None
        };

        Ok((
            Statement {
                statement_type: StatementType::SQL(SQLStatement::INSERT(SQLInsertStatement {
                    table,
                    fields,
                    values,
                    transaction,
                })),
                range: self.range_from(start),
            },
            err,
        ))
    }

    fn parse_sql_update(&mut self) -> ParseResult<Statement> {
        let is_blob = match self.tokens.peek().token_type {
            TokenType::Keyword(tokenizer::Keyword::UPDATE) => false,
            TokenType::Keyword(tokenizer::Keyword::UPDATEBLOB) => true,
            _ => unreachable!(),
        };
        let start = self.tokens.next().range.start;
        let table = self.id_or_invalid();

        self.expect(TokenType::Keyword(tokenizer::Keyword::SET))?;
        let (set, err) = self.parse_expression(true);
        if let Some(err) = err {
            return Err(err);
        }

        self.expect(TokenType::Keyword(tokenizer::Keyword::WHERE))?;
        if self
            .optional(TokenType::Keyword(tokenizer::Keyword::CURRENT))
            .is_some()
        {
            self.expect(TokenType::Keyword(tokenizer::Keyword::OF))?;
            let cursor = self.id_or_invalid();

            Self::ok(Statement {
                statement_type: StatementType::SQL(SQLStatement::UPDATE_OF_CURSOR(
                    SQLUpdateCursorStatement {
                        is_blob,
                        table,
                        set,
                        cursor,
                    },
                )),
                range: self.range_from(start),
            })
        } else {
            let (clause, err) = self.parse_expression(true);

            let transaction = if err.is_none() {
                self.optional_using()
            } else {
                None
            };

            Ok((
                Statement {
                    statement_type: StatementType::SQL(SQLStatement::UPDATE(SQLUpdateStatement {
                        is_blob,
                        table,
                        set,
                        clause,
                        transaction,
                    })),
                    range: self.range_from(start),
                },
                err,
            ))
        }
    }

    fn _parse_sql_statement(&mut self) -> Option<Statement> {
        let start = self.tokens.peek().range.start;
        let (mut token, err) = match self.tokens.peek().token_type {
            TokenType::Keyword(tokenizer::Keyword::OPEN) => {
                (self.parse_sql_with_id(SQLStatement::OPEN), None)
            }
            TokenType::Keyword(tokenizer::Keyword::CLOSE) => {
                (self.parse_sql_with_id(SQLStatement::CLOSE), None)
            }

            TokenType::Keyword(tokenizer::Keyword::CONNECT) => {
                (self.parse_sql_with_using(SQLStatement::CONNECT), None)
            }
            TokenType::Keyword(tokenizer::Keyword::DISCONNECT) => {
                (self.parse_sql_with_using(SQLStatement::DISCONNECT), None)
            }

            TokenType::Keyword(tokenizer::Keyword::COMMIT) => {
                (self.parse_sql_with_using(SQLStatement::COMMIT), None)
            }
            TokenType::Keyword(tokenizer::Keyword::DECLARE) => self.parse_sql_declare().ok()?,
            TokenType::Keyword(tokenizer::Keyword::EXECUTE) => {
                (self.parse_sql_with_id(SQLStatement::EXECUTE), None)
            }
            TokenType::Keyword(tokenizer::Keyword::FETCH) => self.parse_sql_fetch().ok()?,
            TokenType::Keyword(tokenizer::Keyword::ROLLBACK) => {
                (self.parse_sql_with_using(SQLStatement::ROLLBACK), None)
            }

            TokenType::Keyword(tokenizer::Keyword::DELETE) => self.parse_sql_delete().ok()?,
            TokenType::Keyword(tokenizer::Keyword::INSERT) => self.parse_sql_insert().ok()?,
            TokenType::Keyword(tokenizer::Keyword::SELECT | tokenizer::Keyword::SELECTBLOB) => {
                self.parse_sql_select().ok()?
            }
            TokenType::Keyword(tokenizer::Keyword::UPDATE | tokenizer::Keyword::UPDATEBLOB) => {
                self.parse_sql_update().ok()?
            }
            _ => unreachable!(),
        };

        if err.is_none() && self.expect(TokenType::NEWLINE).is_ok() {
            token.range = self.range_from(start);
        }

        Some(token)
    }

    pub fn parse_sql_statement(&mut self) -> Option<Statement> {
        self.tokens.ignore_literal_newlines = true;
        let ret = self._parse_sql_statement();
        self.tokens.ignore_literal_newlines = false;
        ret
    }
}
