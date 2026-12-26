use std::backtrace::Backtrace;

use super::types::*;
use crate::{
    tokenizer::{Token, TokenIter, TokenType, Tokenizer},
    types::*,
};

pub struct Parser<I>
where
    I: Iterator<Item = char>,
{
    pub(super) tokens: TokenIter<Tokenizer<I>>,

    syntax_errors: Vec<Diagnostic>,
}

impl<I: Iterator<Item = char>> Parser<I> {
    pub fn new(iter: I, file_id: FileID) -> Self {
        Parser {
            tokens: TokenIter::new(Tokenizer::new(iter, file_id.clone()), file_id),
            syntax_errors: Vec::new(),
        }
    }

    pub fn new_file(iter: I, file_id: FileID) -> Self {
        let mut tokenizer = Tokenizer::new(iter, file_id.clone());
        tokenizer.skip_headers();
        Parser {
            tokens: TokenIter::new(tokenizer, file_id),
            syntax_errors: Vec::new(),
        }
    }

    pub(super) fn file_id(&self) -> FileID {
        self.tokens.underlying().file_id.clone()
    }

    pub(super) fn consume_line(&mut self) {
        while !matches!(
            self.tokens.next().token_type,
            TokenType::NEWLINE | TokenType::EOF
        ) {}
    }

    pub(super) fn hint(&mut self, error: &String, range: Range) {
        self.syntax_errors.push(Diagnostic {
            severity: Severity::Hint,
            message: format!("[Parser] {}\n{}", error, Backtrace::capture()),
            range,
        });
    }

    pub(super) fn error(&mut self, error: &String, range: Range) {
        self.syntax_errors.push(Diagnostic {
            severity: Severity::Error,
            // message: format!("[Parser] {}", error),
            message: format!("[Parser] {}\n{}", error, Backtrace::capture()),
            range,
        });
        // panic!("[Parser] {} {:?}\n", error, range);
    }

    pub(super) fn ok<T>(val: T) -> ParseResult<T> {
        Ok((val, None))
    }

    pub(super) fn split<T, E>(err: Result<T, E>) -> (Option<T>, Option<E>) {
        match err {
            Ok(val) => (Some(val), None),
            Err(err) => (None, Some(err)),
        }
    }

    pub(super) fn fatal<T>(
        &mut self,
        error: &String,
        range: Range,
        consume_line: bool,
    ) -> Result<T, ParseError> {
        self.error(error, range);
        if consume_line {
            self.consume_line();
        }
        Err(ParseError::UnexpectedToken)
    }

    // pub(super) fn fatal_res<T>(
    //     &mut self,
    //     error: &String,
    //     range: Range,
    //     consume_line: bool,
    //     value: Option<T>,
    // ) -> ParseResult<T> {
    //     self.fatal::<T>(error, range, consume_line);
    //     Err((ParseError::UnexpectedToken, value))
    // }

    pub(super) fn optional(&mut self, token_type: TokenType) -> Option<Token> {
        assert!(token_type != TokenType::NEWLINE);

        if self.tokens.peek().token_type == token_type {
            Some(self.tokens.next())
        } else {
            None
        }
    }

    pub(super) fn expect(&mut self, token_type: TokenType) -> Result<Token, ParseError> {
        let token = self.tokens.next();
        if token.token_type == token_type {
            Ok(token)
        } else {
            self.fatal(
                &format!("Expected {:?}", token_type),
                token.range,
                token.token_type != TokenType::NEWLINE,
            )
        }
    }

    pub(super) fn optional_newline(&mut self) -> Option<Token> {
        if matches!(
            self.tokens.peek().token_type,
            TokenType::NEWLINE | TokenType::EOF
        ) {
            Some(self.tokens.next())
        } else {
            None
        }
    }

    pub(super) fn expect_newline(&mut self) -> Result<Token, ParseError> {
        assert!(!self.tokens.ignore_literal_newlines);

        if let Some(lf) = self.optional_newline() {
            while self.tokens.peek().token_type == TokenType::NEWLINE {
                self.tokens.next();
            }

            Ok(lf)
        } else {
            let token = self.tokens.next();
            self.fatal(&format!("Expected NEWLINE"), token.range, true)
        }
    }

    pub(super) fn previous_comments(&self) -> Option<String> {
        let mut help = None;
        for comment in self.tokens.comments() {
            if comment.content.starts_with("/*") {
                let mut content = comment.content.clone();
                content.pop();
                content.pop();
                let lines = content[2..].split("\n").collect::<Vec<_>>();

                let mut all_asterisk = true;
                let mut space_after_asterisk = true;
                let mut min_length = None;
                lines.iter().for_each(|line| {
                    if let Some((i, c)) = line.chars().enumerate().find(|(_, c)| c != &' ') {
                        if min_length.is_none_or(|l| i < l) {
                            min_length = Some(i)
                        }
                        all_asterisk &= c == '*';
                        if let Some(c) = lines.get(i + 1) {
                            space_after_asterisk &= c == &" ";
                        }
                    } else {
                        all_asterisk = false;
                    }
                });

                let Some(mut n) = min_length else { continue };
                if all_asterisk {
                    n += 1;
                    if space_after_asterisk {
                        n += 1;
                    }
                }

                let new_lines = lines
                    .iter()
                    .map(|line| line.get(n..).unwrap_or("").to_string())
                    .collect::<Vec<_>>()
                    .join("\n");

                match &mut help {
                    None => help = Some(new_lines),
                    Some(h) => {
                        h.push('\n');
                        h.push_str(new_lines.as_str());
                    }
                }
            } else {
                assert!(comment.content.starts_with("//"));

                let new_line = comment.content[2..].trim();

                match &mut help {
                    None => help = Some(new_line.to_string()),
                    Some(h) => {
                        h.push('\n');
                        h.push_str(new_line);
                    }
                }
            }
        }

        help
    }

    pub(super) fn range_from(&self, start: Position) -> Range {
        let end = self.tokens.prev().map_or(start, |token| token.range.end);
        Range::new(start, end.max(start), self.file_id())
    }

    pub(super) fn inbetween_range(&mut self) -> Range {
        self.tokens
            .peek()
            .range
            .expanded(&self.tokens.prev().map_or_default(|token| token.range.end))
    }

    // TODO(parser): add expected_next_token? (so we only create a fake identifier if there is actualy a gap)
    pub(super) fn id_or_invalid(&mut self) -> Token {
        if let Some(token) = self.optional(TokenType::ID) {
            return token;
        }

        let range = self.tokens.peek().range;
        self.error(&"Expected an ID".into(), range);

        Token {
            range: self.inbetween_range(),
            token_type: TokenType::INVALID,
            content: String::new(),
            error: None,
        }
    }

    pub fn parse_tokens(&mut self) -> Vec<TopLevel> {
        let mut top_levels = Vec::new();
        while self.tokens.peek().token_type != TokenType::EOF {
            if let Some(top_level) = self.parse_top_level() {
                // println!("{:?}", top_level);
                top_levels.push(top_level);

                // for error in &self.syntax_errors {
                //     println!("{} - {}", error.range, error.message)
                // }
                // self.syntax_errors = Vec::new();
            }
        }

        // for error in &self.syntax_errors {
        //     println!("{} - {}", error.range, error.message)
        // }

        top_levels
    }

    pub fn to_diagnostics(mut self) -> Vec<Diagnostic> {
        self.syntax_errors.extend(self.tokens.to_diagnostics());
        self.syntax_errors
    }
}
