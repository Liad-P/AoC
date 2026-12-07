use aoc2026::timed;
use std::{cmp::Reverse, collections::HashMap, fs};

fn main() {
    let nums: Vec<i32> = fs::read_to_string("./inputs/day1.txt")
        .expect("This should be a file")
        .lines()
        .map(|l| l.parse::<i32>().unwrap())
        .collect();

    let mut freq_map: Vec<(i32, i32)> = frequency_map(nums).into_iter().collect();
    freq_map.sort_by_key(|(_, v)| Reverse(*v));
    let order_by_freq: Vec<i32> = freq_map.iter().map(|(k, _)| *k).collect();

    timed("Part 1", || product_of_top_n(order_by_freq.clone(), 3));
    timed("Part 2", || product_of_top_n(order_by_freq.clone().into_iter().rev().collect(), 3));
}

fn frequency_map(signal: Vec<i32>) -> HashMap<i32, i32> {
    signal.into_iter()
        .fold(HashMap::new(), |mut map, line| {
            map.entry(line).and_modify(|v| *v += 1).or_insert(1);
            map
        })
}

fn product_of_top_n(nums: Vec<i32>, n: usize) -> i32{
    nums
        .into_iter()
        .take(n)
        .product()
}
