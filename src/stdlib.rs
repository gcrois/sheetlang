//! Immediate modules share one import environment per engine. The name in
//! column A is the interface; B and C are editable in a named fork.
use crate::ast::{Expr, Value};
use crate::interpreter::{Coord, Engine, Tensor};
use crate::lexer::Token;
use crate::parser::parser;
use chumsky::{input::Stream, Parser};
use logos::Logos;
use std::{collections::HashMap, sync::OnceLock};

pub const SOURCE: &str = include_str!("std.sheet");
const SOURCES: &[(&str, &str)] = &[
    ("std", SOURCE),
    ("matrix", include_str!("matrix.sheet")),
    ("dsp", include_str!("dsp.sheet")),
    ("image", include_str!("image.sheet")),
    ("audio", include_str!("audio.sheet")),
    ("render", include_str!("render.sheet")),
];

pub fn source(name: &str) -> Option<&'static str> {
    SOURCES
        .iter()
        .find(|(key, _)| *key == name)
        .map(|(_, s)| *s)
}

fn templates() -> &'static HashMap<&'static str, Tensor> {
    static CACHE: OnceLock<HashMap<&str, Tensor>> = OnceLock::new();
    CACHE.get_or_init(|| {
        SOURCES
            .iter()
            .map(|&(module, text)| {
                let mut tensor = Tensor::new(vec![4, 0]);
                tensor.immediate = true;
                for line in text
                    .lines()
                    .map(str::trim)
                    .filter(|s| !s.is_empty() && !s.starts_with("//") && !s.starts_with("import "))
                {
                    let tokens = Token::lexer(line).map(|t| t.expect("invalid library token"));
                    let expr = parser()
                        .parse(Stream::from_iter(tokens))
                        .into_result()
                        .unwrap_or_else(|e| panic!("{module}: {line}: {e:?}"));
                    let Expr::Assign(name, body) = expr else {
                        panic!("expected a formula: {line}")
                    };
                    let cell = Coord::from_str(&name).unwrap();
                    tensor.shape[1] = tensor.shape[1].max(cell.0[1] + 1);
                    assert!(tensor.formulas.insert(cell, *body).is_none());
                }
                for row in 0..tensor.shape[1] {
                    let Expr::Literal(Value::String(symbol)) =
                        &tensor.formulas[&Coord(vec![0, row])]
                    else {
                        panic!("missing export")
                    };
                    assert!(tensor
                        .symbols
                        .insert(symbol.clone(), Coord(vec![1, row]))
                        .is_none());
                }
                (module, tensor)
            })
            .collect()
    })
}

pub(crate) fn install(engine: &mut Engine) {
    static PRELUDE: OnceLock<Tensor> = OnceLock::new();
    let std = PRELUDE.get_or_init(|| {
        engine.import_library("std").unwrap();
        engine.tensors["std"].clone()
    });
    engine.tensors.insert("std".into(), std.clone());
    engine.bind("std", "std");
}

impl Engine {
    fn bind(&mut self, base: &str, name: &str) {
        self.modules.insert(name.into(), base.into());
        for (symbol, coord) in &templates()[base].symbols {
            self.exports
                .insert(symbol.clone(), (name.into(), coord.clone()));
        }
    }

    pub fn import_library(&mut self, name: &str) -> Result<(), String> {
        if let Some(base) = self.modules.get(name).cloned() {
            self.bind(&base, name);
        } else {
            let text = source(name).ok_or_else(|| format!("Unknown module {name}"))?;
            for dep in text.lines().filter_map(|line| line.strip_prefix("import ")) {
                if !self.modules.contains_key(dep) {
                    self.import_library(dep)?;
                }
            }
            self.mount(name, name, templates()[name].clone(), true);
        }
        self.refresh_immediate();
        Ok(())
    }

    pub fn fork_library(&mut self, from: &str, name: &str) -> Result<(), String> {
        if self.tensors.contains_key(name) || source(name).is_some() {
            return Err(format!("Name {name} already taken"));
        }
        if !self.modules.contains_key(from) {
            self.import_library(from)?;
        }
        let base = self.modules[from].clone();
        let saved = self.exports.clone();
        self.mount(&base, name, self.tensors[from].clone(), false);
        self.exports = saved; // A fork doesn't change the worksheet until imported.
        Ok(())
    }

    fn mount(&mut self, base: &str, name: &str, mut tensor: Tensor, sealed: bool) {
        let previous = (self.active.clone(), self.view.clone());
        tensor.sealed = false;
        self.tensors.insert(name.into(), tensor);
        self.bind(base, name);
        self.use_tensor(name).unwrap(); // Recalculate with the new defining tensor.
        self.tensors.get_mut(name).unwrap().sealed = sealed;
        (self.active, self.view) = previous;
    }
}
