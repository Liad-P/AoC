use aoc2026::timed;
use std::{collections::HashMap, fs};

fn main() {
    let f = fs::read_to_string("./inputs/day2.txt");

    let input = f.expect("Able to read input from file").replace("\n", "");

    timed("Part 1", || part1(input.clone()));
    timed("Part 2", || part2(input.clone()));
    
}

fn part1(input: String) -> usize {
    let m = create_colour_to_num_map();
    input
        .chars()
        .fold(('r', 0), |(prev_char, c), cur_char| {
            (cur_char, c + dist_btwn(cur_char, prev_char, &m))
        })
        .1
}

fn part2(input: String) -> usize{
    let mut sorted = input
            .chars()
            .collect::<Vec<char>>();

    sorted.sort_by_key(|c| "rvbgyo".find(*c).expect("plz"));
    let sorted_string = sorted.iter().collect::<String>();

    part1(sorted_string)
}

fn create_colour_to_num_map() -> HashMap<char, usize> {
    let colour_to_values: Vec<(char, usize)> =
        "roygbv".chars().enumerate().map(|(n, c)| (c, n)).collect();
    let mut m = HashMap::new();
    for (c, v) in colour_to_values {
        m.insert(c, v);
    }
    m
}

fn dist_btwn(a: char, b: char, m: &HashMap<char, usize>) -> usize {
    if m[&a].gt(&m[&b]) {
        m[&a] - m[&b]
    } else {
        m[&a] + m.len() - m[&b]
    }
}
