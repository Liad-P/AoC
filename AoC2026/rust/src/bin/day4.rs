use std::{collections::{HashMap, HashSet}, fmt::Alignment::Left, fs};

fn main() {

    let f = fs::read_to_string("./inputs/day4.txt");

    let binding = f.expect("There must be an input");

    // part1(binding);

    part2(binding);

    
}

fn part1(input: String){
    let lines  = input.lines();
    let mut total_instructions: usize = 0;

    for barcode in lines {
        'barcode_code_loop: for i in 1..=barcode.len(){
            let barcode_split: Vec<String> = split_str_at_every(barcode, i);

            let mut important_barcodes: HashMap<usize, char> = HashMap::new();
            for bar in barcode_split{
                for important_char in bar.chars().enumerate().filter(|(_, c)| *c != '?'){
                    if important_barcodes.get(&important_char.0).is_some_and(|v| *v != important_char.1){
                        continue 'barcode_code_loop;
                    }else {
                        important_barcodes.insert(important_char.0, important_char.1);
                    }
                }
            }
            total_instructions += i;
            break 'barcode_code_loop;

        }
    }
    println!("Total instructions: {:?}", total_instructions);
}

fn part2(input: String){
    let temp_input = input.replace("\n", "");
    let barcode  = temp_input.as_str();

    let mut total_instructions: usize = 0;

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
        total_instructions += i;
        break 'barcode_code_loop;
    }
    println!("Total instructions: {:?}", total_instructions);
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