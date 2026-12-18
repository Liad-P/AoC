use std::{collections::{HashMap, HashSet}, fmt::Alignment::Left, fs};

use aoc2026::timed;

fn main() {
    let f = fs::read_to_string("./inputs/day4.txt");

    let binding = f.expect("There must be an input");

    timed("Part 1",|| part1(binding.clone()));

    timed("Part 2", || part2(binding.clone()));
}

fn part1(input: String){
    let lines  = input.lines();
    let mut total_instructions: usize = 0;

    for barcode in lines {
        total_instructions += find_smallest_instruction_for_barcode(barcode);
    }
    println!("Total instructions: {:?}", total_instructions);
}

fn part2(input: String){
    let temp_input = input.replace("\n", "");
    let barcode  = temp_input.as_str();
    println!("Total instructions: {:?}", find_smallest_instruction_for_barcode(barcode));
}

fn split_str_at_every(input_string: &str, n: usize) -> Vec<String>{
    let mut result: Vec<String> = Vec::new();
     let split: Option<(&str, &str)> = input_string.split_at_checked(n);
    if split.is_none() {
        result.push(input_string.to_string());
        return result;
    }
    let (left, right) = split.expect("Must exist here");
    result.push(left.to_string());
    result.append(&mut split_str_at_every(right, n));
    return result;
}

fn find_smallest_instruction_for_barcode(barcode: &str) -> usize{
    'barcode_code_loop: for i in 1..=barcode.len(){
        let barcode_split: Vec<String> = split_str_at_every(barcode, i);

        let mut important_barcodes: HashMap<usize, char> = HashMap::new();
        for sub_barcode in barcode_split{
            for important_char in sub_barcode.chars().enumerate().filter(|(_, c)| *c != '?'){
                if important_barcodes.get(&important_char.0).is_some_and(|v| *v != important_char.1){
                    continue 'barcode_code_loop;
                }else {
                    important_barcodes.insert(important_char.0, important_char.1);
                }
            }
        }
        return i;
    }
    // It should never get here
    return barcode.len();
}