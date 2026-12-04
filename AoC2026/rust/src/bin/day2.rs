use std::{collections::HashMap, fs};

fn main() {
    let f = fs::read_to_string("./inputs/day2.txt");
    // println!("{}", f.expect("h").chars().collect::<String>());

    // println!("{}", f.expect("Work pls").chars().fold(('r', 0), |(prev_char, c), cur_char| (cur_char, c + dist_btwn(prev_char, cur_char))).1);
    println!("{}", part1(f.expect("j")));
}

fn part1(input: String) -> usize {
    input
        .chars()
        .fold(('r', 0), |(prev_char, c), cur_char| {
            println!("{:?}", (cur_char, c + dist_btwn(prev_char, cur_char)));
            (cur_char, c + dist_btwn(cur_char, prev_char))
        })
        .1
}

fn dist_btwn(a: char, b: char) -> usize {
    let colour_to_values: Vec<(char, usize)> =
        "roygbv".chars().enumerate().map(|(n, c)| (c, n)).collect();
    println!("{:?}", colour_to_values);
    let mut m = HashMap::new();
    for (c, v) in colour_to_values {
        m.insert(c, v);
    }

    if m[&a].gt(&m[&b]) {
        m[&a] - m[&b]
    } else {
        m[&a] + m.len() - m[&b]
    }
}
