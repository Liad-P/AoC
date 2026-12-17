use std::{collections::{HashMap, HashSet}, fmt::Alignment::Left, fs};

fn main() {

    println!("{:?}", does_instruction_match_barcode("v".to_string(), "??b?????".to_string()));

    let f = fs::read_to_string("./inputs/day4.txt");

    let binding = f.expect("There must be an input");

    // part1(binding);

    part2(binding);

    
}

fn part1(input: String){
    let lines  = input.lines();
    // let lines = Vec::from(["?rv"]);

    let mut total_instructions: usize = 0;

    for barcode in lines {

        'barcode_code_loop: for i in 1..=barcode.len(){
            let mut barcode_split: Vec<String> = Vec::new();
            let mut remaining_barcode = barcode;
            loop {
                let split: Option<(&str, &str)> = remaining_barcode.split_at_checked(i);
                if split.is_none() {
                    barcode_split.push(remaining_barcode.to_string());
                    break;
                }
                let (left, right) = split.expect("Must exist here");
                barcode_split.push(left.to_string());
                remaining_barcode = right;
            }

            let mut important_barcodes: HashMap<usize, char> = HashMap::new();
            println!("Barcode split: {:?}", barcode_split.clone());
            for bar in barcode_split{
                for important_char in bar.chars().enumerate().filter(|(_, c)| *c != '?'){
                    if important_barcodes.get(&important_char.0).is_some_and(|v| *v != important_char.1){
                        println!("Broke on: {:?}",important_char);
                        continue 'barcode_code_loop;
                    }else {
                        important_barcodes.insert(important_char.0, important_char.1);
                        println!("{:?}",important_char);
                    }
                }
            }
            total_instructions += i;
            println!("{:?}", i);
            break 'barcode_code_loop;

        }
    }
    println!("Total instructions: {:?}", total_instructions);
}

fn part2(input: String){
    let temp_input = input.replace("\n", "");
    let combined_input  = temp_input.as_str();
    // let lines = Vec::from(["?rv"]);

    let mut total_instructions: usize = 0;

    'barcode_code_loop: for i in 1..=combined_input.len(){
        let mut barcode_split: Vec<String> = Vec::new();
        let mut remaining_barcode = combined_input;
        loop {
            let split: Option<(&str, &str)> = remaining_barcode.split_at_checked(i);
            if split.is_none() {
                barcode_split.push(remaining_barcode.to_string());
                break;
            }
            let (left, right) = split.expect("Must exist here");
            barcode_split.push(left.to_string());
            remaining_barcode = right;
        }

        let mut important_barcodes: HashMap<usize, char> = HashMap::new();
        println!("Barcode split: {:?}", barcode_split.clone());
        for bar in barcode_split{
            for important_char in bar.chars().enumerate().filter(|(_, c)| *c != '?'){
                if important_barcodes.get(&important_char.0).is_some_and(|v| *v != important_char.1){
                    println!("Broke on: {:?}",important_char);
                    continue 'barcode_code_loop;
                }else {
                    important_barcodes.insert(important_char.0, important_char.1);
                    println!("{:?}",important_char);
                }
            }
        }
        total_instructions += i;
        println!("{:?}", i);
        break 'barcode_code_loop;
    }
    println!("Total instructions: {:?}", total_instructions);
}


fn does_instruction_match_barcode(instructions: String, barcode: String) -> bool
{
    let mut instructions_cycle = instructions.chars().cycle();

    for code in barcode.chars(){
        let inst = instructions_cycle.next().expect("There should be a value because should be cycled");
        if code != '?' && code != inst{
            return false;
        }
    }
    true
}