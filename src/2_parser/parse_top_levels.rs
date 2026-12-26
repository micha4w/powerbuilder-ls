use super::*;
use crate::{
    check_enum,
    tokenizer::{
        self, Token,
        TokenType::{self},
    },
    types::*,
    unwrap_enum,
};

impl<I: Iterator<Item = char>> Parser<I> {
    pub fn parse_descriptors(&mut self) -> ParseResult<Vec<Descriptor>> {
        let mut descriptors = Vec::new();
        loop {
            if !self
                .optional(TokenType::Keyword(tokenizer::Keyword::DESCRIPTOR))
                .is_some()
            {
                return Self::ok(descriptors);
            }

            let key = self.expect(TokenType::Literal(tokenizer::Literal::STRING))?;
            let _eq = self.expect(TokenType::Operator(tokenizer::Operator::EQ))?;
            let value = self.expect(TokenType::Literal(tokenizer::Literal::STRING))?;

            descriptors.push(Descriptor { key, value });
        }
    }

    pub fn parse_argument_list_declaration(
        &mut self,
    ) -> ParseResult<(Vec<Argument>, Option<Token>)> {
        self.expect(TokenType::Symbol(tokenizer::Symbol::LPAREN))?;

        let mut vararg = None;
        let mut err = None;

        let mut arguments = Vec::new();
        loop {
            match self.tokens.peek().token_type {
                TokenType::Symbol(tokenizer::Symbol::RPAREN) => {
                    self.tokens.next();
                    break;
                }
                TokenType::Symbol(tokenizer::Symbol::DOTDOTDOT) => {
                    vararg = Some(self.tokens.next());
                    err = self
                        .expect(TokenType::Symbol(tokenizer::Symbol::RPAREN))
                        .err();
                    break;
                }
                _ => {}
            };

            let is_ref = self
                .optional(TokenType::Keyword(tokenizer::Keyword::REF))
                .is_some();
            let readonly = self.optional(TokenType::Keyword(tokenizer::Keyword::READONLY));

            let variables;
            (variables, err) = self.parse_variable_declaration(readonly, false);
            for variable in variables {
                arguments.push(Argument { is_ref, variable });
            }

            if err.is_some() {
                break;
            }

            match self.tokens.peek().token_type {
                TokenType::Symbol(tokenizer::Symbol::COMMA) => {
                    self.tokens.next();
                }
                TokenType::Symbol(tokenizer::Symbol::RPAREN) => {
                    self.tokens.next();
                    break;
                }
                _ => {
                    let range = self.tokens.peek().range;
                    err = self
                        .fatal::<()>(&"Expected ',' or ')'".into(), range, true)
                        .err();
                    break;
                }
            }
        }

        Ok(((arguments, vararg), err))
    }

    pub fn parse_throws(&mut self) -> Vec<DataType> {
        let mut throws = Vec::new();
        if self
            .optional(TokenType::Keyword(tokenizer::Keyword::THROWS))
            .is_some()
        {
            loop {
                let throw = self.parse_type();
                throws.push(throw);

                if self
                    .optional(TokenType::Symbol(tokenizer::Symbol::COMMA))
                    .is_none()
                {
                    break;
                }
            }
        }
        throws
    }

    pub fn parse_event_header(&mut self) -> ParseResultOk<(Event, Position)> {
        let start = self.tokens.peek().range.start;
        let help = self.previous_comments();

        self.expect(TokenType::Keyword(tokenizer::Keyword::EVENT))
            .unwrap();

        let returns = self
            .optional(TokenType::Keyword(tokenizer::Keyword::TYPE))
            .map(|_| self.parse_type());

        let name = self.id_or_invalid();

        let mut err = None;
        let event_type = match self.tokens.peek().token_type {
            TokenType::ID => {
                let system = self.tokens.next();

                // TODO: also parse throws here?

                if returns.is_some() {
                    self.error(
                        &"Can't specify a return Type when declaring a System Event".into(),
                        system.range,
                    );
                }

                EventType::System(system.content)
            }
            TokenType::Symbol(tokenizer::Symbol::LPAREN) => {
                let list;
                (list, err) = self.parse_argument_list_declaration().split();
                let throws = if err.is_none() {
                    self.parse_throws()
                } else {
                    Vec::new()
                };

                EventType::User(
                    returns,
                    match list {
                        Some((arguments, vararg)) => {
                            if let Some(vararg) = vararg {
                                self.error(
                                    &"Events cannot have variadic Arguments".into(),
                                    vararg.range,
                                );
                            }

                            arguments
                        }
                        None => Vec::new(),
                    },
                    throws,
                )
            }
            _ => {
                // TODO what event type is this?
                if returns.is_some() {
                    let range = self.range_from(start);
                    self.error(
                        &"Can't specify a return Type when declaring a Predefined Event".into(),
                        range,
                    );
                }

                EventType::DeclaredElseWhere
            }
        };

        let range = self.range_from(start);
        let mut newline = None;
        if err.is_none() {
            match self.expect_newline() {
                Ok(token) => newline = Some(token),
                Err(new_err) => err = Some(new_err),
            }
        }
        let body_start = match newline {
            Some(token) => token.range.end,
            None => self.tokens.peek().range.start,
        };

        (
            (
                Event {
                    help,
                    name,
                    event_type,
                    range,
                },
                body_start,
            ),
            err,
        )
    }

    pub fn parse_function_header(&mut self) -> ParseResultOk<(Function, Position)> {
        let start = self.tokens.peek().range.start;
        let help = self.previous_comments();

        let scope_modif = check_enum!(self.tokens.peek().token_type, TokenType::ScopeModif)
            .and_then(|modif| {
                self.tokens.next();
                Some(modif)
            });
        let access =
            check_enum!(self.tokens.peek().token_type, TokenType::AccessType).and_then(|modif| {
                self.tokens.next();
                Some(modif)
            });

        let returns = match self.tokens.peek().token_type {
            TokenType::Keyword(tokenizer::Keyword::FUNCTION) => {
                self.tokens.next();
                Some(self.parse_type())
            }
            TokenType::Keyword(tokenizer::Keyword::SUBROUTINE) => {
                self.tokens.next();
                None
            }
            _ => {
                let range = self.tokens.peek().range;
                unreachable!(
                    "Expected either FUNCTION or SUBROUTINE, got {:?} (at {})",
                    self.tokens.peek().token_type,
                    range,
                );
            }
        };

        let name = self.id_or_invalid();

        let (list, mut err) = self.parse_argument_list_declaration().split();
        let (arguments, vararg) = list.unwrap_or_default();

        let throws = if err.is_none() {
            self.parse_throws()
        } else {
            Vec::new()
        };

        let system = self.optional(TokenType::Keyword(tokenizer::Keyword::SYSTEM));
        let mut rpcfunc = None;
        let mut library = None;
        let mut alias = None;
        while err.is_none() {
            let var = match self.tokens.peek().token_type {
                TokenType::Keyword(tokenizer::Keyword::RPCFUNC) => &mut rpcfunc,
                TokenType::Keyword(tokenizer::Keyword::LIBRARY) => &mut library,
                TokenType::Keyword(tokenizer::Keyword::ALIAS) => &mut alias,
                _ => break,
            };

            let keyword = self.tokens.next();
            let value = match keyword.token_type {
                TokenType::Keyword(tokenizer::Keyword::LIBRARY) => {
                    self.expect(TokenType::Literal(tokenizer::Literal::STRING))
                }
                TokenType::Keyword(tokenizer::Keyword::ALIAS) => self
                    .expect(TokenType::Keyword(tokenizer::Keyword::FOR))
                    .and_then(|_| self.expect(TokenType::Literal(tokenizer::Literal::STRING))),
                _ => Ok(Token::eof(keyword.range.clone())),
            };

            match value {
                Ok(_) if var.is_some() => {
                    self.error(&format!("Duplicate {}", keyword.content), keyword.range);
                }
                Ok(token) => *var = Some((keyword, token)),
                Err(new_err) => err = Some(new_err),
            }
        }

        let function_type = match (rpcfunc, library) {
            (Some(_), None) => {
                if let Some(system) = system {
                    self.error(
                        &"SYSTEM cannot be used with RPCFUNC".into(),
                        system.range.clone(),
                    );
                }
                FunctionType::RPCFunc {
                    alias: alias.map(|(_, alias)| alias),
                }
            }
            (None, Some((_, library))) => {
                if let Some((alias, _)) = &alias {
                    if system.is_some() && library.range.start > alias.range.start {
                        self.error(
                            &"when using SYSTEM, ALIAS must come after LIBRARY".into(),
                            alias.range.clone(),
                        );
                    }
                }
                FunctionType::Library {
                    system,
                    library,
                    alias: alias.map(|(_, alias)| alias),
                }
            }
            (None, None) => {
                if let Some((alias, _)) = alias {
                    self.error(&"ALIAS can only be used with LIBRARY".into(), alias.range);
                }
                FunctionType::Normal
            }
            (Some((rpc, _)), Some((lib, _))) => {
                self.error(
                    &"RPCFUNC and LIBRARY cannot be used together".into(),
                    if rpc.range.end > lib.range.end {
                        rpc.range
                    } else {
                        lib.range
                    },
                );
                FunctionType::Normal
            }
        };

        let range = self.range_from(start);
        let mut newline = None;
        if err.is_none() {
            match self.expect_newline() {
                Ok(token) => newline = Some(token),
                Err(new_err) => err = Some(new_err),
            }
        }
        let body_start = match newline {
            Some(token) => token.range.end,
            None => self.tokens.peek().range.start,
        };

        (
            (
                Function {
                    help,

                    returns,
                    scope_modif,
                    access,
                    name,
                    arguments,
                    vararg,
                    throws,
                    function_type,

                    range,
                },
                body_start,
            ),
            err,
        )
    }

    pub fn parse_event(&mut self) -> TopLevel {
        let start = self.tokens.peek().range.start;
        let ((mut event, body_start), _) = self.parse_event_header();
        event.help = self.previous_comments().or(event.help);

        let mut statements = Vec::new();
        let range;
        let body_end;

        loop {
            match self.tokens.peek().token_type {
                TokenType::Keyword(tokenizer::Keyword::END) => {
                    match self.tokens.peek_nth(1).token_type {
                        TokenType::Keyword(tokenizer::Keyword::EVENT) => {
                            body_end = self.tokens.next().range.start;
                            self.tokens.next();
                            range = self.range_from(start);

                            self.expect_newline().ok();
                            break;
                        }
                        _ => {
                            let range = self.tokens.peek().range;
                            self.fatal::<()>(
                                &"Dangling END keyword, did you mean END EVENT".into(),
                                range,
                                true,
                            )
                            .ok();
                        }
                    }
                }
                TokenType::EOF => {
                    let eof_range = self.tokens.peek().range;
                    self.fatal::<()>(
                        &"Unexpected EOF, expected END EVENT".into(),
                        eof_range,
                        true,
                    )
                    .ok();
                    body_end = self.tokens.peek().range.start;
                    range = self.range_from(start);
                    break;
                }
                _ => {
                    if let Some(statement) = self.parse_statement_full() {
                        statements.push(statement);
                    }
                }
            };
        }

        TopLevel {
            range,
            top_level_type: TopLevelType::EventBody(EventBody {
                header: event,
                statements,
                body_range: Range {
                    start: body_start,
                    end: body_end,
                    file_id: self.file_id(),
                },
            }),
        }
    }

    pub fn parse_function(&mut self) -> TopLevel {
        let start = self.tokens.peek().range.start;
        let ((mut function, body_start), _) = self.parse_function_header();
        function.help = self.previous_comments().or(function.help);

        let mut statements = Vec::new();
        let range;
        let body_end;

        loop {
            match self.tokens.peek().token_type {
                TokenType::Keyword(tokenizer::Keyword::END) => {
                    match self.tokens.peek_nth(1).token_type {
                        TokenType::Keyword(
                            function_type @ (tokenizer::Keyword::FUNCTION
                            | tokenizer::Keyword::SUBROUTINE),
                        ) => {
                            body_end = self.tokens.next().range.start;

                            let close = self.tokens.next();
                            range = self.range_from(start);

                            if (function.returns.is_none())
                                ^ (function_type == tokenizer::Keyword::SUBROUTINE)
                            {
                                self.error(
                                    &if function.returns.is_none() {
                                        "Expected END SUBROUTINE, got END FUNCTION"
                                    } else {
                                        "Expected END FUNCTION, got END SUBROUTINE"
                                    }
                                    .into(),
                                    close.range,
                                );
                            }

                            self.expect_newline().ok();
                            break;
                        }
                        _ => {
                            let range = self.tokens.peek().range;
                            self.fatal::<()>(
                                &if function.returns.is_none() {
                                    "Dangling END keyword, did you mean END SUBROUTINE"
                                } else {
                                    "Dangling END keyword, did you mean END FUNCTION"
                                }
                                .into(),
                                range,
                                true,
                            )
                            .ok();
                        }
                    }
                }
                TokenType::EOF => {
                    let eof_range = self.tokens.peek().range;
                    self.fatal::<()>(
                        &"Unexpected EOF, expected END FUNCTION or END SUBROUTINE".into(),
                        eof_range,
                        true,
                    )
                    .ok();
                    body_end = self.tokens.peek().range.start;
                    range = self.range_from(start);
                    break;
                }
                _ => {
                    if let Some(statement) = self.parse_statement_full() {
                        statements.push(statement);
                    }
                }
            };
        }

        TopLevel {
            range,
            top_level_type: TopLevelType::FunctionBody(FunctionBody {
                header: function,
                statements,
                body_range: Range {
                    start: body_start,
                    end: body_end,
                    file_id: self.file_id(),
                },
            }),
        }
    }

    pub fn parse_on(&mut self) -> TopLevel {
        let start = self.tokens.peek().range.start;
        self.expect(TokenType::Keyword(tokenizer::Keyword::ON))
            .unwrap();
        let class = self.id_or_invalid();
        self.expect(TokenType::Symbol(tokenizer::Symbol::DOT)).ok();

        let name;
        match self.tokens.peek().token_type {
            TokenType::Keyword(tokenizer::Keyword::CREATE | tokenizer::Keyword::DESTROY) => {
                name = self.tokens.next();
            }
            _ => {
                let range = self.tokens.peek().range;
                self.error(&"Expected either CREATE or DESTROY".into(), range);
                name = Token {
                    range: Range::new(
                        self.tokens.prev().map_or_default(|token| token.range.end),
                        self.tokens.peek().range.start,
                        self.file_id(),
                    ),
                    token_type: TokenType::INVALID,
                    content: String::new(),
                    error: None,
                }
            }
        };

        let body_start = match self.expect_newline() {
            Ok(newline) => newline.range.end,
            Err(_) => self.tokens.peek().range.start,
        };
        let body_end;

        let mut statements = Vec::new();
        let range;

        loop {
            match self.tokens.peek().token_type {
                TokenType::Keyword(tokenizer::Keyword::END) => {
                    match self.tokens.peek_nth(1).token_type {
                        TokenType::Keyword(tokenizer::Keyword::ON) => {
                            self.tokens.next();
                            body_end = self.tokens.next().range.start;
                            range = self.range_from(start);

                            self.expect_newline().ok();
                            break;
                        }
                        _ => {
                            let range = self.tokens.peek().range;
                            self.fatal::<()>(
                                &"Dangling END keyword, did you mean END ON".into(),
                                range,
                                true,
                            )
                            .ok();
                        }
                    }
                }
                TokenType::EOF => {
                    let eof_range = self.tokens.peek().range;
                    self.fatal::<()>(&"Unexpected EOF, expected END ON".into(), eof_range, true)
                        .ok();
                    body_end = self.tokens.peek().range.start;
                    range = self.range_from(start);
                    break;
                }
                _ => {
                    if let Some(statement) = self.parse_statement_full() {
                        statements.push(statement);
                    }
                }
            };
        }

        TopLevel {
            top_level_type: TopLevelType::OnBody(OnBody {
                header: On {
                    class: DataType::simple(class),
                    name,
                },
                statements,
                body_range: Range {
                    start: body_start,
                    end: body_end,
                    file_id: self.file_id(),
                },
            }),
            range,
        }
    }

    pub fn parse_datatype_decl(&mut self) -> TopLevel {
        let start = self.tokens.peek().range.start;

        let scope = if let TokenType::ScopeModif(scope) = self.tokens.peek().token_type {
            self.tokens.next();
            Some(scope)
        } else {
            None
        };

        self.expect(TokenType::Keyword(tokenizer::Keyword::TYPE))
            .unwrap();
        let name = DataType::simple(self.id_or_invalid());

        let (base, mut err) = match self.expect(TokenType::Keyword(tokenizer::Keyword::FROM)) {
            Ok(_) => (Some(self.parse_type()), None),
            Err(err) => (None, Some(err)),
        };

        let within = if err.is_none()
            && self
                .optional(TokenType::Keyword(tokenizer::Keyword::WITHIN))
                .is_some()
        {
            Some(self.parse_type())
        } else {
            None
        };

        // TODO(diagnostics): autoinstantiate and native cannot be used together
        let autoinstantiate = if err.is_none() {
            self.optional(TokenType::Keyword(tokenizer::Keyword::AUTOINSTANTIATE))
        } else {
            None
        };

        let mut native = None;
        if err.is_none()
            && self
                .optional(TokenType::Keyword(tokenizer::Keyword::NATIVE))
                .is_some()
        {
            match self.expect(TokenType::Literal(tokenizer::Literal::STRING)) {
                Ok(literal) => native = Some(literal),
                Err(e) => err = Some(e),
            }
        };

        let mut descriptors = None;
        if err.is_none() {
            (descriptors, err) = self.parse_descriptors().split();
        }

        if err.is_none() {
            self.expect_newline().ok();
        }

        let range;
        let mut variables = Vec::new();
        let mut events = Vec::new();
        let mut functions = Vec::new();
        loop {
            match self.tokens.peek().token_type {
                TokenType::Keyword(tokenizer::Keyword::END) => {
                    match self.tokens.peek_nth(1).token_type {
                        TokenType::Keyword(tokenizer::Keyword::TYPE) => {
                            self.tokens.next();
                            self.tokens.next();
                            range = self.range_from(start);

                            self.expect_newline().ok();
                            break;
                        }
                        _ => {
                            let end_range = self.tokens.next().range;
                            self.error(
                                &"Dangling END keyword, did you mean END TYPE".into(),
                                end_range,
                            );
                            range = self.range_from(start);

                            self.consume_line();
                            break;
                        }
                    }
                }
                TokenType::Keyword(tokenizer::Keyword::EVENT) => {
                    let ((event, _), _) = self.parse_event_header();
                    events.push(event);
                }
                TokenType::AccessType(_) => {
                    if self.tokens.peek_nth(1).token_type
                        != TokenType::Keyword(tokenizer::Keyword::FUNCTION)
                    {
                        let range = self.tokens.peek_nth(1).range;
                        self.fatal::<()>(
                            &"Expected FUNCTION after access modifier".into(),
                            range,
                            true,
                        )
                        .ok();
                        continue;
                    }

                    let ((function, _), _) = self.parse_function_header();
                    functions.push(function);
                }
                TokenType::Keyword(tokenizer::Keyword::FUNCTION) => {
                    let ((function, _), _) = self.parse_function_header();
                    functions.push(function);
                }
                TokenType::EOF => {
                    let eof_range = self.tokens.peek().range;
                    self.fatal::<()>(&"Unexpected EOF, expected END TYPE".into(), eof_range, true)
                        .ok();
                    range = self.range_from(start);
                    break;
                }
                _ => {
                    if let Some(statement) = self.parse_statement_full() {
                        match statement.statement_type {
                            StatementType::Declaration(vars) => {
                                variables.extend(vars);
                            }
                            _ => {
                                self.error(
                                    &"Type Block can only contain Variable Declarations".into(),
                                    statement.range,
                                );
                            }
                        }
                    }
                }
            }
        }

        TopLevel {
            top_level_type: TopLevelType::DatatypeDecl(DatatypeDecl {
                class: Class {
                    scope,
                    name,
                    base,
                    within,
                    autoinstantiate,
                    native,
                    descriptors: descriptors.unwrap_or_default(),
                },
                variables,
                events,
                functions,
                help: None, // TODO(help): ...
                range: range.clone(),
            }),
            range,
        }
    }

    pub fn parse_scoped_variable_decl(&mut self) -> TopLevel {
        let start = self.tokens.peek().range.start;

        let scope = match self.optional(TokenType::ScopeModif(tokenizer::ScopeModif::GLOBAL)) {
            Some(_) => tokenizer::ScopeModif::GLOBAL,
            None => tokenizer::ScopeModif::SHARED,
        };
        let (variable, err) = self.parse_instance_variable_declaration();
        let range = self.range_from(start);
        if err.is_none() {
            self.expect_newline().ok();
        }
        let vars = unwrap_enum!(variable.statement_type, StatementType::Declaration);

        if vars[0].access.read.is_some() || vars[0].access.write.is_some() {
            self.error(
                &"File level variable cannot specify Access Rights".into(),
                variable.range.clone(),
            );
        }
        for var in &vars {
            if let Some(expr) = &var.variable.initial_value {
                self.error(
                        &format!(
                            "Freestanding file level variable cannot be instantiated directly, consider putting them into a {} VARIABLES block",
                            scope
                        ),
                        expr.range.clone(),
                    );
            }
        }

        TopLevel {
            range,
            top_level_type: TopLevelType::ScopedVariableDecl(
                vars.into_iter()
                    .map(|var| ScopedVariable {
                        scope,
                        variable: var.variable,
                    })
                    .collect(),
            ),
        }
    }

    pub fn parse_scoped_variables_decl(&mut self) -> TopLevel {
        let scope_token = self.tokens.next();
        let start = scope_token.range.start;
        let scope = unwrap_enum!(scope_token.token_type, TokenType::ScopeModif);
        self.expect(TokenType::Keyword(tokenizer::Keyword::VARIABLES))
            .unwrap();

        self.expect_newline().ok();

        let range;
        let mut declarations = Vec::new();
        loop {
            match self.tokens.peek().token_type.clone() {
                TokenType::Keyword(tokenizer::Keyword::END) => {
                    match self.tokens.peek_nth(1).token_type {
                        TokenType::Keyword(tokenizer::Keyword::VARIABLES) => {
                            self.tokens.next();
                            self.tokens.next();
                            range = self.range_from(start);

                            let _ = self.expect_newline();
                            break;
                        }
                        _ => {
                            let end_range = self.tokens.peek().range;
                            self.fatal::<()>(
                                &"Dangling END keyword, did you mean END VARIABLES".into(),
                                end_range,
                                true,
                            )
                            .ok();
                            range = self.range_from(start);
                            break;
                        }
                    }
                }
                TokenType::EOF => {
                    let eof_range = self.tokens.peek().range;
                    self.fatal::<()>(
                        &"Unexpected EOF, expected END VARIABLES".into(),
                        eof_range,
                        true,
                    )
                    .ok();
                    range = self.range_from(start);
                    break;
                }
                _ => {
                    let (statement, err) = self.parse_instance_variable_declaration();
                    if err.is_none() {
                        self.expect_newline().ok();
                    }
                    let vars = unwrap_enum!(statement.statement_type, StatementType::Declaration);
                    if vars[0].access.read.is_some() || vars[0].access.write.is_some() {
                        self.error(
                            &"Global variable cannot specify Access Rights".into(),
                            statement.range.clone(),
                        );
                    }

                    for var in vars {
                        declarations.push(ScopedVariable {
                            scope,
                            variable: var.variable,
                        });
                    }
                }
            }
        }

        TopLevel {
            top_level_type: TopLevelType::ScopedVariablesDecl(declarations),
            range,
        }
    }

    pub fn parse_type_variables_decl(&mut self) -> TopLevel {
        let start = self.tokens.peek().range.start;
        self.expect(TokenType::Keyword(tokenizer::Keyword::TYPE))
            .unwrap();
        self.expect(TokenType::Keyword(tokenizer::Keyword::VARIABLES))
            .unwrap();
        self.expect_newline().ok();

        let range;
        let mut declarations = Vec::new();
        let mut access = None;
        loop {
            match self.tokens.peek().token_type.clone() {
                TokenType::Keyword(tokenizer::Keyword::END) => {
                    match self.tokens.peek_nth(1).token_type {
                        TokenType::Keyword(tokenizer::Keyword::VARIABLES) => {
                            self.tokens.next();
                            self.tokens.next();
                            range = self.range_from(start);

                            let _ = self.expect_newline();
                            break;
                        }
                        _ => {
                            let range = self.tokens.peek().range;
                            self.fatal::<()>(
                                &"Dangling END keyword, did you mean END VARIABLES".into(),
                                range,
                                true,
                            )
                            .ok();
                        }
                    }
                }
                TokenType::AccessType(new_access)
                    if self.tokens.peek_nth(1).token_type
                        == TokenType::Symbol(tokenizer::Symbol::COLON) =>
                {
                    let token = self.tokens.next();

                    if new_access.is_general() {
                        access = Some(new_access);
                    } else {
                        self.error(
                            &"Access Section must be a General Access Type".into(),
                            token.range,
                        );
                    }

                    self.tokens.next();
                    self.expect_newline().ok();
                }
                TokenType::EOF => {
                    let eof_range = self.tokens.peek().range;
                    self.fatal::<()>(
                        &"Unexpected EOF, expected END VARIABLES".into(),
                        eof_range,
                        true,
                    )
                    .ok();
                    range = self.range_from(start);
                    break;
                }
                _ => {
                    let (statement, err) = self.parse_instance_variable_declaration();
                    if err.is_none() {
                        self.expect_newline().ok();
                    }
                    let vars = unwrap_enum!(statement.statement_type, StatementType::Declaration);
                    for var in vars {
                        declarations.push(InstanceVariable {
                            access: Access {
                                read: var.access.read.clone().or(access),
                                write: var.access.write.clone().or(access),
                            },
                            variable: var.variable,
                        });
                    }
                }
            }
        }

        TopLevel {
            top_level_type: TopLevelType::TypeVariablesDecl(declarations),
            range,
        }
    }

    pub fn parse_prototypes(&mut self) -> TopLevel {
        let first = self.tokens.next();
        let start = first.range.start;
        let is_external = match first.token_type {
            TokenType::Keyword(tokenizer::Keyword::TYPE) => true,
            TokenType::Keyword(tokenizer::Keyword::FORWARD) => false,
            _ => unreachable!(),
        };
        self.expect(TokenType::Keyword(tokenizer::Keyword::PROTOTYPES))
            .unwrap();
        self.expect_newline().ok();

        let range;
        let mut functions = Vec::new();
        let mut access = None;
        loop {
            // TODO: merge this with parse_type_variables_decl
            match self.tokens.peek().token_type {
                TokenType::Keyword(tokenizer::Keyword::END) => {
                    match self.tokens.peek_nth(1).token_type {
                        TokenType::Keyword(tokenizer::Keyword::PROTOTYPES) => {
                            self.tokens.next();
                            self.tokens.next();
                            range = self.range_from(start);

                            let _ = self.expect_newline();
                            break;
                        }
                        _ => {
                            let range = self.tokens.peek().range;
                            self.fatal::<()>(
                                &"Dangling END keyword, did you mean END PROTOTYPES".into(),
                                range,
                                true,
                            )
                            .ok();
                        }
                    }
                }
                TokenType::AccessType(new_access)
                    if self.tokens.peek_nth(1).token_type
                        == TokenType::Symbol(tokenizer::Symbol::COLON) =>
                {
                    let token = self.tokens.next();

                    if new_access.is_general() {
                        access = Some(new_access);
                    } else {
                        self.error(
                            &"Access Section must be a General Access Type".into(),
                            token.range,
                        );
                    }

                    self.tokens.next();
                    self.expect_newline().ok();
                }
                TokenType::EOF => {
                    let eof_range = self.tokens.peek().range;
                    self.fatal::<()>(
                        &"Unexpected EOF, expected END PROTOTYPES".into(),
                        eof_range,
                        true,
                    )
                    .ok();
                    range = self.range_from(start);
                    break;
                }
                _ => {
                    let mut func = self.tokens.peek();
                    if matches!(func.token_type, TokenType::AccessType(_)) {
                        func = self.tokens.peek_nth(1);
                    }
                    if !matches!(
                        func.token_type,
                        TokenType::Keyword(
                            tokenizer::Keyword::FUNCTION | tokenizer::Keyword::SUBROUTINE
                        )
                    ) {
                        let range = func.range;
                        self.fatal::<()>(&"Expected FUNCTION or SUBROUTINE".into(), range, true)
                            .ok();
                        continue;
                    }

                    let ((mut function, _), _) = self.parse_function_header();
                    function.access = function.access.or(access);
                    functions.push(function);
                }
            };
        }

        TopLevel {
            top_level_type: if is_external {
                TopLevelType::ExternalFunctions(functions)
            } else {
                TopLevelType::FunctionsForwardDecl(functions)
            },
            range,
        }
    }

    pub fn parse_forward_decl(&mut self) -> TopLevel {
        let start = self.tokens.peek().range.start;
        self.expect(TokenType::Keyword(tokenizer::Keyword::FORWARD))
            .unwrap();
        self.expect_newline().ok();

        let mut types = Vec::new();
        let mut vars = Vec::new();
        let range;
        loop {
            match self.tokens.peek().token_type.clone() {
                TokenType::Keyword(tokenizer::Keyword::END) => {
                    match self.tokens.peek_nth(1).token_type {
                        TokenType::Keyword(tokenizer::Keyword::FORWARD) => {
                            self.tokens.next();
                            self.tokens.next();
                            range = self.range_from(start);
                            let _ = self.expect_newline();
                            break;
                        }
                        _ => {
                            let range = self.tokens.next().range;
                            self.error(
                                &"Dangling END keyword, did you mean END FORWARD".into(),
                                range,
                            );
                            self.consume_line();
                        }
                    }
                }
                TokenType::EOF => {
                    let eof_range = self.tokens.peek().range;
                    self.fatal::<()>(
                        &"Unexpected EOF, expected END FORWARD".into(),
                        eof_range,
                        true,
                    )
                    .ok();
                    range = self.range_from(start);
                    break;
                }
                mut peeked => {
                    if let TokenType::ScopeModif(_) = peeked {
                        peeked = self.tokens.peek_nth(1).token_type.clone();
                    };

                    if let TokenType::Keyword(tokenizer::Keyword::TYPE) = peeked {
                        match self.parse_datatype_decl() {
                            TopLevel {
                                top_level_type: TopLevelType::DatatypeDecl(datatype),
                                ..
                            } => types.push(datatype),
                            _ => unreachable!(),
                        };
                    } else {
                        match self.parse_scoped_variable_decl() {
                            TopLevel {
                                top_level_type: TopLevelType::ScopedVariableDecl(var),
                                ..
                            } => vars.extend(var),
                            _ => unreachable!(),
                        }
                    }
                }
            }
        }

        TopLevel {
            top_level_type: TopLevelType::ForwardDecl(ForwardDecl {
                variables: vars,
                classes: types,
            }),
            range,
        }
    }

    pub fn parse_top_level(&mut self) -> Option<TopLevel> {
        // TODO: catch eof and report error
        Some(match self.tokens.peek().token_type {
            TokenType::Keyword(tokenizer::Keyword::FORWARD) => {
                match self.tokens.peek_nth(1).token_type {
                    TokenType::Keyword(tokenizer::Keyword::PROTOTYPES) => self.parse_prototypes(),
                    TokenType::NEWLINE => self.parse_forward_decl(),
                    _ => {
                        let range = self.tokens.peek().range;
                        self.fatal(
                            &"Unexpected Token for FORWARD, expected either PROTOTYPE or NEWLINE"
                                .into(),
                            range,
                            true,
                        )
                        .ok()?
                    }
                }
            }
            TokenType::AccessType(_)
            | TokenType::Keyword(tokenizer::Keyword::FUNCTION | tokenizer::Keyword::SUBROUTINE) => {
                self.parse_function()
            }
            TokenType::Keyword(tokenizer::Keyword::EVENT) => self.parse_event(),
            TokenType::Keyword(tokenizer::Keyword::ON) => self.parse_on(),
            TokenType::Keyword(tokenizer::Keyword::TYPE) => {
                match self.tokens.peek_nth(1).token_type {
                    TokenType::Keyword(tokenizer::Keyword::VARIABLES) => {
                        self.parse_type_variables_decl()
                    }
                    TokenType::Keyword(tokenizer::Keyword::PROTOTYPES) => self.parse_prototypes(),
                    _ => self.parse_datatype_decl(),
                }
            }
            TokenType::ScopeModif(_) => match self.tokens.peek_nth(1).token_type {
                TokenType::Keyword(tokenizer::Keyword::TYPE) => self.parse_datatype_decl(),
                TokenType::Keyword(tokenizer::Keyword::VARIABLES) => {
                    self.parse_scoped_variables_decl()
                }
                TokenType::Keyword(tokenizer::Keyword::FUNCTION)
                | TokenType::Keyword(tokenizer::Keyword::SUBROUTINE) => self.parse_function(),
                _ => self.parse_scoped_variable_decl(),
            },
            TokenType::ID => self.parse_scoped_variable_decl(),
            TokenType::NEWLINE => {
                self.tokens.next();
                return None;
            }
            token_type => {
                let range = self.tokens.peek().range;
                self.fatal(
                    &format!("Unexpected Token for Top Level: {}", token_type),
                    range,
                    true,
                )
                .ok()?
            }
        })
    }
}
