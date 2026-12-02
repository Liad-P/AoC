use std::{collections::HashMap, fs};

fn main() {
    let nums: Vec<i32> = fs::read_to_string("./inputs/day1.txt")
        .expect("This should be a file")
        .lines()
        .into_iter()
        .map(|l| l.parse::<i32>().unwrap())
        .collect();

    let mut f: Vec<(i32, i32)> = frequency_map(nums).into_iter().collect();
    f.sort_by(|(_, b1), (_, b2)| b2.cmp(b1));
    let order_by_freq: Vec<i32> = f.iter().map(|(k, _)| *k).collect();

    println!("Part 1: {:?}", product_of_top_n(order_by_freq.clone(), 3));
    println!("Part 2: {:?}", product_of_top_n(order_by_freq.clone().into_iter().rev().collect(), 3));
}

fn frequency_map(i: Vec<i32>) -> HashMap<i32, i32> {
    i.into_iter()
        .fold(HashMap::<i32, i32>::new(), |mut map, line| {
            map.entry(line).and_modify(|v| *v += 1).or_insert(1);
            map
        })
}

fn product_of_top_n(nums: Vec<i32>, n: i32) -> i32{
    nums
        .into_iter()
        .take(n.try_into().unwrap())
        .product()
}
