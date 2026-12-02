use std::{collections::HashMap, fs};

fn main() {
    let content = fs::read_to_string("./inputs/day1.txt").expect("This should be a file");
    let mut r: Vec<(&str, i32)> = content.lines().fold(HashMap::new(), |mut map, line| {
        map.entry(line).and_modify(|v| *v += 1).or_insert(1);
        map
    }).into_iter().collect();
    r.sort_by(|(_, b1), (_, b2)| b2.cmp(b1));
    let result: i32 = r.into_iter().take(3).map(|(k, _)|k.parse::<i32>().unwrap()).product();
    println!("{:?}", result);
}
