use std::convert::identity;
use std::fmt;
use std::fmt::Display;
use std::fs;

fn main(){
    let f = fs::read_to_string("./inputs/day3.txt");

    // println!("{:?}", Grid::<char>::from(f.expect("Must be there").as_str(), identity).items());
    let mut grid = Grid::<char>::from(f.expect("Must be there").as_str(), identity);
    let binding = grid.items();
    let test: Vec<&GridItem<char>> = binding.iter().filter(|GridItem {val,  coord: _}| *val == '#').collect();

    println!("{:?}", test);
    // println!("{:?}", Grid::<char>::from(f.expect("Must be there").as_str(), identity).items().iter().filter(|GridItem {val,  coord: _}| *val == '#').collect::<Vec<GridItem<char>>>());
}

#[derive(Debug, Clone)]
struct Grid<V> {
    internal_vec: Vec<Vec<V>>
}

impl<V: Copy + Display> Grid<V>{
    fn num_of_rows(&self) -> usize {
        self.internal_vec.len()
    }

    fn nums_of_columns(&self) -> usize {
        self.internal_vec.get(0).expect("Atleast 1 row required").len()
    }

    fn get(&self, point: Point) -> Option<&V>{
        self.internal_vec.get(point.y).and_then(|v| v.get(point.x))
    }

    fn items(&mut self) -> Vec<GridItem<V>>{
        let mut result: Vec<GridItem<V>> = Vec::new();
        for (x, r) in self.clone().internal_vec.iter().enumerate(){
            for (y, v) in r.iter().enumerate(){
                result.push(GridItem {val: *v, coord: Point { x, y }});
            }
        }
        result.sort_by_key(|&GridItem { val, coord: Point{x, y}}| (x, y));
        result
    }

    fn from<I, F>(input: &str, mapping: F) -> Grid<I>
    where 
    F: Fn(char) -> I
    {
        let mut result: Vec<Vec<I>> = Vec::new();
        for ele in input.split('\n') {
            result.push(ele.chars().map(|x| mapping(x)).collect());
        }
        Grid {internal_vec: result}
    }
}

impl<V: Copy + Display> fmt::Display for Grid<V> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        for r in self.internal_vec.iter(){
            write!(f, "{}", r.clone().iter().map(ToString::to_string).collect::<Vec<_>>().join(" | "));
        }
        write!(f, "\n");
        Ok(())
    }
}

#[derive(Debug, Clone)]
struct Point {
    x: usize,
    y: usize
}

impl fmt::Display for Point{
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "({}, {})", self.x, self.y)
    }
}

#[derive(Debug, Clone)]
struct GridItem<V> {
    val: V,
    coord: Point
}