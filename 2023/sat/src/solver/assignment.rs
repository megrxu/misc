use std::collections::HashMap;

#[derive(Default)]
pub struct Assignment {
    pub map: HashMap<u32, bool>,
}

impl Assignment {
    fn set(&mut self, var: u32, val: bool) {
        self.map.entry(var).and_modify(|v| *v = val).or_insert(val);
    }
    pub fn set_var(&mut self, var: u32, val: bool) {
        self.set(var, val);
    }
    pub fn set_lit(&mut self, lit: i32) {
        self.set(lit.unsigned_abs(), lit.is_positive());
    }
    pub fn unset_lit(&mut self, lit: i32) {
        self.map.remove(&lit.unsigned_abs());
    }
    pub fn unset_var(&mut self, var: u32) {
        self.map.remove(&var);
    }
    pub fn get_lit(&self, lit: i32) -> Option<bool> {
        self.map
            .get(&lit.unsigned_abs())
            .map(|v| v ^ lit.is_negative())
    }
}
