use std::{collections::HashMap, fs};

fn main() {
    let nums: Vec<i32> = fs::read_to_string("./inputs/day1.txt")
        .expect("This should be a file")
        .lines()
        .into_iter()
        .map(|l| l.parse::<i32>().unwrap())
        .collect();
    let f: Vec<(i32, i32)> = frequency_map(nums).into_iter().collect();
    part1(f.clone());
    part2(f.clone());
}

fn frequency_map(i: Vec<i32>) -> HashMap<i32, i32> {
    i.into_iter()
        .fold(HashMap::<i32, i32>::new(), |mut map, line| {
            map.entry(line).and_modify(|v| *v += 1).or_insert(1);
            map
        })
}

fn part2(mut f: Vec<(i32, i32)>){
    println!("Part 2");
    f.sort_by(|(_, b1), (_, b2)| b1.cmp(b2));
    let result: i32 = f
        .into_iter()
        .take(3)
        .map(|(k, _)| k)
        .product();
    println!("{:?}", result);
}

fn part1(mut f: Vec<(i32, i32)>) {
    println!("Part 1");
    f.sort_by(|(_, b1), (_, b2)| b2.cmp(b1));
    let result: i32 = f
        .into_iter()
        .take(3)
        .map(|(k, _)| k)
        .product();
    println!("{:?}", result);
}
