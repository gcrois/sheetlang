#[cfg(test)]
mod tests {
    use crate::ast::Value;
    use crate::interpreter::{Coord, Engine};
    use crate::lexer::Token;
    use crate::parser::parser;
    use chumsky::Parser;
    use logos::Logos;

    fn parse_expr(input: &str) -> crate::ast::Expr {
        let token_iter = Token::lexer(input)
            .spanned()
            .map(|(tok, _span)| tok.unwrap_or(Token::Dot));
        let token_stream = chumsky::input::Stream::from_iter(token_iter);
        parser()
            .parse(token_stream)
            .into_result()
            .expect("Parse failed")
    }

    fn get_val(engine: &Engine, cell: &str) -> Value {
        let c2d = Coord::from_str(cell).unwrap();
        let coord = engine.map_view_coord(&c2d).unwrap();
        let tensor = engine.tensors.get(&engine.active).unwrap();
        tensor
            .state_curr
            .get(&coord)
            .cloned()
            .unwrap_or(Value::Empty)
    }

    #[test]
    fn test_alloc_and_view_mapping() {
        let mut engine = Engine::new();
        engine.alloc_tensor("cube", vec![4, 4, 4]).unwrap();
        engine.set_view_axes([0, 2]).unwrap();
        engine.set_view_offset(vec![0, 1, 0]).unwrap();

        let a1 = Coord::from_str("A1").unwrap();
        let mapped = engine.map_view_coord(&a1).unwrap();
        assert_eq!(mapped.0, vec![0, 1, 0]);
    }

    #[test]
    fn test_abs_ref_and_immediate_inputs() {
        let mut engine = Engine::new();
        engine.alloc_tensor("t", vec![2, 2, 2]).unwrap();
        engine.set_view_offset(vec![0, 0, 1]).unwrap();

        engine.set_input("A1", Value::Int(7)).unwrap();
        let tensor = engine.tensors.get(&engine.active).unwrap();
        assert_eq!(
            tensor.state_curr.get(&Coord(vec![0, 0, 1])),
            Some(&Value::Int(7))
        );

        engine
            .set_formula("B1", parse_expr("#[0,0,1] + 5"))
            .unwrap();
        engine.tick();
        assert_eq!(get_val(&engine, "B1"), Value::Int(12));
    }

    #[test]
    fn test_currying_across_ticks() {
        let mut engine = Engine::new();
        engine
            .set_formula("A1", parse_expr("(x, y) => x + y"))
            .unwrap();
        engine.set_formula("B1", parse_expr("A1(5)")).unwrap();
        engine.set_formula("C1", parse_expr("B1(7)")).unwrap();

        engine.tick();
        engine.tick();
        engine.tick();

        assert_eq!(get_val(&engine, "C1"), Value::Int(12));
    }

    #[test]
    fn standard_functions_are_live_cells_not_special_calls() {
        let mut engine = Engine::new();
        engine.set_formula("A1", parse_expr("sum")).unwrap();
        engine
            .set_formula("A2", parse_expr("sum([1, [2, true], {3, 4}, Z9])"))
            .unwrap();
        engine
            .set_formula("A3", parse_expr("((sum) => sum(8))((x) => x + 1)"))
            .unwrap();
        engine
            .set_formula("A4", parse_expr("map(sum, [[1,2],[3,4]])"))
            .unwrap();
        engine.tick();
        assert!(matches!(get_val(&engine, "A1"), Value::Closure { .. }));
        assert_eq!(get_val(&engine, "A2"), Value::Int(11));
        assert_eq!(get_val(&engine, "A3"), Value::Int(9));
        assert_eq!(
            get_val(&engine, "A4"),
            Value::Array(vec![Value::Int(3), Value::Int(7)])
        );
        engine.use_tensor("std").unwrap();
        let address = engine.exports["sum"].1.to_cell_name();
        assert!(engine
            .set_formula(&address, parse_expr("(xs) => 42"))
            .is_err());
        engine.fork_library("std", "custom").unwrap();
        engine.use_tensor("custom").unwrap();
        engine.import_library("custom").unwrap();
        engine
            .set_formula(&address, parse_expr("(xs) => 42"))
            .unwrap();
        engine.tick();
        engine.use_tensor("sheet").unwrap();
        engine.tick();
        assert_eq!(get_val(&engine, "A2"), Value::Int(42));
        let mut fresh = Engine::new();
        fresh.set_formula("A1", parse_expr("sum([1,2])")).unwrap();
        fresh.tick();
        assert_eq!(get_val(&fresh, "A1"), Value::Int(3));
    }

    #[test]
    fn standard_closures_keep_the_callers_position_and_previous_beat() {
        let mut engine = Engine::new();
        engine.set_formula("A1", parse_expr("here()+1")).unwrap();
        engine.set_state_coord(Coord(vec![0, 0]), Value::Int(10));
        engine.set_formula("B1", parse_expr("left()")).unwrap();
        engine
            .set_formula("B2", parse_expr("sum(neighbors())"))
            .unwrap();
        engine.tick();
        assert_eq!(get_val(&engine, "B1"), Value::Int(10));
        engine.tick();
        assert_eq!(get_val(&engine, "B1"), Value::Int(11));
        assert_eq!(get_val(&engine, "B2"), Value::Int(10));
    }

    #[test]
    fn immediate_dependencies_recalculate_without_a_clock() {
        let mut e = Engine::new();
        e.set_immediate(true).unwrap();
        for (cell, formula) in [
            ("F1", "sum(B1:D1)"),
            ("D1", "left()+1"),
            ("C1", "B1+1"),
            ("B1", "A1+1"),
            ("A1", "10"),
        ] {
            e.set_formula(cell, parse_expr(formula)).unwrap();
        }
        assert_eq!(get_val(&e, "F1"), Value::Int(36));
        e.set_formula("A1", parse_expr("if false then D1 else 3"))
            .unwrap();
        assert_eq!(get_val(&e, "F1"), Value::Int(15));
        e.set_formula("A1", parse_expr("D1")).unwrap();
        assert!(matches!(get_val(&e,"F1"),Value::Error(message) if message.contains("cycle")));
        e.clear_cell("A1").unwrap();
        assert_eq!(get_val(&e, "F1"), Value::Int(6));
        e.set_immediate(false).unwrap();
        e.set_formula("A1", parse_expr("7")).unwrap();
        e.tick();
        assert_eq!(get_val(&e, "B1"), Value::Int(1));
        e.tick();
        assert_eq!(get_val(&e, "B1"), Value::Int(8));
    }

    #[test]
    fn imports_and_forks_are_separate_operations() {
        let mut e = Engine::new();
        e.import_library("audio").unwrap();
        e.set_formula("A1", parse_expr("mono(10,4)")).unwrap();
        e.fork_library("dsp", "side").unwrap();
        e.use_tensor("side").unwrap();
        e.set_formula("B1", parse_expr("(x,y) => (x-y)/2")).unwrap();
        assert_eq!(get_val(&e, "C1"), Value::Int(10));
        e.use_tensor("sheet").unwrap();
        e.tick();
        assert_eq!(get_val(&e, "A1"), Value::Int(7));
        e.import_library("side").unwrap();
        assert_eq!(get_val(&e, "A1"), Value::Int(7));
        e.tick();
        assert_eq!(get_val(&e, "A1"), Value::Int(3));
        e.use_tensor("dsp").unwrap();
        assert!(e.clear_cell("B1").is_err());
        assert!(e.set_input("B1", Value::Int(0)).is_err());
        assert!(e
            .set_state_coord_in("dsp", Coord(vec![1, 0]), Value::Int(0))
            .is_err());
        assert_eq!(get_val(&e, "C1"), Value::Int(20));
    }

    #[test]
    fn test_effect_queue() {
        let mut engine = Engine::new();
        engine.set_formula("A1", parse_expr("tick()")).unwrap();
        let result = engine.tick();
        assert_eq!(result.enqueued_effects, 1);
        assert_eq!(engine.pending_effects_len(), 1);
    }

    #[test]
    fn test_abs_ref_nd_direct() {
        let mut engine = Engine::new();
        engine.alloc_tensor("t", vec![3, 3, 3]).unwrap();
        engine.set_input_coord(Coord(vec![2, 1, 0]), Value::Int(9));
        engine.recompute_active();

        engine.set_formula("A1", parse_expr("#[2,1,0]")).unwrap();
        engine.tick();

        assert_eq!(get_val(&engine, "A1"), Value::Int(9));
    }
}
