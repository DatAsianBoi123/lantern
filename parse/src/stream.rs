use diagnostic::{FileId, symbol::SymbolTable};
use lex::{Lexer, Token, TokenKind};

use crate::{ParseTokens, Result};

pub struct TokenStream<'a, 's> {
    lexer: Lexer<'a, 's>,
    peek: Option<Result<Token>>,
}

impl<'a, 's> TokenStream<'a, 's> {
    pub fn new(lexer: Lexer<'a, 's>) -> Self {
        Self { lexer, peek: None }
    }

    pub fn parse<T: ParseTokens>(&mut self) -> Result<T> {
        T::parse(self)
    }

    pub fn from_input(source: FileId, str: &'a str, symbol_table: &'s mut SymbolTable) -> Self {
        Self::new(Lexer::new(source, str, symbol_table))
    }

    pub fn is_eof(&mut self) -> Result<bool> {
        Ok(matches!(self.peek()?, Token::Eof(_)))
    }

    pub fn peek(&mut self) -> Result<&Token> {
        self.peek.get_or_insert_with(|| self.lexer.next_token()).as_ref().map_err(Clone::clone)
    }

    pub fn next_token(&mut self) -> Result<Token> {
        self.peek.take().unwrap_or_else(|| self.lexer.next_token())
    }
}

pub fn parse_repetition<T: ParseTokens, E: TokenKind>(stream: &mut TokenStream) -> Result<Vec<T>> {
    let mut items = Vec::new();
    while !E::is_token(stream.peek()?) {
        items.push(stream.parse()?);
    }
    Ok(items)
}

pub fn parse_punctuated<T: ParseTokens, P: ParseTokens, E: TokenKind>(stream: &mut TokenStream) -> Result<Vec<T>> {
    let mut items = Vec::new();
    while !E::is_token(stream.peek()?) {
        items.push(stream.parse()?);
        if E::is_token(stream.peek()?) {
            break;
        }
        stream.parse::<P>()?;
    }
    Ok(items)
}

pub fn parse_punctuated_untrailed<T: ParseTokens, P: ParseTokens, E: TokenKind>(stream: &mut TokenStream) -> Result<Vec<T>> {
    if E::is_token(stream.peek()?) {
        return Ok(Vec::new());
    }
    let mut items = vec![stream.parse()?];
    while !E::is_token(stream.peek()?) {
        stream.parse::<P>()?;
        items.push(stream.parse()?);
    }
    Ok(items)
}

#[cfg(test)]
mod tests {
    use std::{assert_matches, path::PathBuf};

    use diagnostic::{SourceMap, symbol::SymbolTable};
    use lex::{Asterisk, Comma, Hyphen, Literal, Punct, Semi};

    use super::*;

    macro_rules! setup {
        ($input:expr => $stream:pat) => {
            let mut source_map = SourceMap::new("".into());
            let root = source_map.add_source(PathBuf::new(), $input.to_string());
            let mut symbol_table = SymbolTable::new();
            let $stream = TokenStream::from_input(root, $input, &mut symbol_table);
        };
    }

    #[test]
    fn test_punctuated() {
        setup!("1,23,4,;10" => mut stream);
        let parsed = parse_punctuated::<Literal, Comma, Semi>(&mut stream);
        assert!(parsed.is_ok());
        assert_eq!(parsed.unwrap().len(), 3);
        assert_matches!(stream.next_token(), Ok(Token::Punct(Punct::Semi(_))));
    }

    #[test]
    fn test_punctuated_untrailed() {
        setup!("1,23,4;10" => mut stream);
        let parsed = parse_punctuated_untrailed::<Literal, Comma, Semi>(&mut stream);
        assert!(parsed.is_ok());
        assert_eq!(parsed.unwrap().len(), 3);
        assert_matches!(stream.next_token(), Ok(Token::Punct(Punct::Semi(_))));
    }

    #[test]
    fn test_repetition() {
        setup!("****-**" => mut stream);
        let parsed = parse_repetition::<Asterisk, Hyphen>(&mut stream);
        assert!(parsed.is_ok());
        assert_eq!(parsed.unwrap().len(), 4);
        assert_matches!(stream.next_token(), Ok(Token::Punct(Punct::Hyphen(_))));
    }
}

