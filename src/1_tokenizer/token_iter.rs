extern crate alloc;
extern crate core as std;

use crate::types::*;
use alloc::collections::VecDeque;

use crate::tokenizer::{Token, TokenType};

pub struct TokenIter<I>
where
    I: Iterator<Item = Token>,
{
    iter: I,
    file_id: FileID,
    buf: VecDeque<Token>,
    prev: Option<Token>,
    tokenizer_errors: Vec<Diagnostic>,

    comments: Vec<Token>,
    // appended_comments: Vec<Token>,
    // prepended_comments: Vec<Token>,
    pub ignore_literal_newlines: bool,
}

impl<I: Iterator<Item = Token>> TokenIter<I> {
    pub fn new(iter: I, file_id: FileID) -> TokenIter<I> {
        TokenIter {
            iter,
            file_id,
            buf: VecDeque::new(),
            prev: None,
            tokenizer_errors: Vec::new(),
            comments: Vec::new(),
            // appended_comments: Vec::new(),
            // prepended_comments: Vec::new(),
            ignore_literal_newlines: false,
        }
    }

    pub fn underlying(&self) -> &I {
        &self.iter
    }

    pub fn prev(&self) -> Option<&Token> {
        self.prev.as_ref()
    }

    pub fn comments(&self) -> &Vec<Token> {
        &self.comments
    }

    pub fn to_diagnostics(self) -> Vec<Diagnostic> {
        self.tokenizer_errors
    }

    pub fn peek(&mut self) -> Token {
        self.peek_nth(0)
    }

    fn eof(&self) -> Token {
        let end = self
            .buf
            .back()
            .or_else(|| self.prev.as_ref())
            .map_or_default(|prev| prev.range.end);
        Token::eof(Range::new_point(end, self.file_id.clone()))
    }

    fn should_ignore(&self, token: &Token) -> bool {
        token.token_type == TokenType::COMMENT
            || (self.ignore_literal_newlines
                && token.token_type == TokenType::NEWLINE
                && token.content == "\n")
    }

    pub fn peek_nth(&mut self, mut n: usize) -> Token {
        n += 1;

        for item in &self.buf {
            if !self.should_ignore(item) {
                n -= 1;
                if n == 0 {
                    return item.clone();
                }
            }
        }

        while n > 0 {
            let Some(item) = self.iter.next() else {
                return self.eof();
            };

            if !self.should_ignore(&item) {
                n -= 1;
            }

            self.buf.push_back(item);
        }

        self.buf.back().unwrap().clone()
    }

    pub fn next(&mut self) -> Token {
        let next = loop {
            let Some(token) = self.buf.pop_front().or_else(|| self.iter.next()) else {
                return self.eof();
            };

            if !self.should_ignore(&token) {
                break token;
            }

            if token.token_type == TokenType::COMMENT {
                self.comments.push(token);
            }
        };

        if next.token_type == TokenType::NEWLINE
            && self.prev.as_ref().is_some_and(|prev| {
                !matches!(prev.token_type, TokenType::NEWLINE | TokenType::COMMENT)
            })
        {
            self.comments = Vec::new();
        }

        self.prev = Some(next.clone());
        if let Some(err) = &next.error {
            self.tokenizer_errors.push(Diagnostic {
                severity: Severity::Error,
                range: next.range.clone(),
                message: err.clone(),
            });
        }
        next
    }
}
