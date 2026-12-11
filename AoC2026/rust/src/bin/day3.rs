use std::convert::identity;
use std::fmt;
use std::fmt::Display;
use std::fs;

fn main(){
    let f = fs::read_to_string("./inputs/day3.txt");

    // println!("{:?}", Grid::<char>::from(f.expect("Must be there").as_str(), identity).items());
    let grid = Grid::<char>::from(f.expect("Must be there").as_str(), identity);
    let binding = grid.clone().items();
    let test: Vec<GridItem<char>> = binding.into_iter().filter(|GridItem {val,  coord: _}| *val == '#').collect();

    println!("{:?}", test);
    let mut count = 0;

    for i in 0..grid.num_of_rows(){
        let points_in_row: Vec<&GridItem<char>> = test.iter().filter(|GridItem {val,  coord: Point { x, y }}| *y == i).collect();

        for p1 in 0..points_in_row.len(){
            for p2 in p1+1..points_in_row.len(){
                let point1 = points_in_row[p1];
                let point2 = points_in_row[p2];
                let x_dist = x_diff(&point1.coord, &point2.coord);
                if grid.get(Point { x: point1.coord.x, y: point1.coord.y + x_dist }).is_some_and(|c| *c == '#') && grid.get(Point { x: point2.coord.x, y: point2.coord.y + x_dist }).is_some_and(|c| *c == '#'){
                    count += 1;
                }
            }

        }
    }

    println!("{:?}", count);
    // println!("{:?}", Grid::<char>::from(f.expect("Must be there").as_str(), identity).items().iter().filter(|GridItem {val,  coord: _}| *val == '#').collect::<Vec<GridItem<char>>>());
}


fn x_diff(p1: &Point, p2: &Point) -> usize{
    p1.x.abs_diff(p2.x)
}

#[derive(Debug, Clone)]
struct Grid<V: Copy> {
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
        for (y, r) in self.clone().internal_vec.iter().enumerate(){
            for (x, v) in r.iter().enumerate(){
                result.push(GridItem {val: *v, coord: Point { x, y }});
            }
        }
        result.sort_by_key(|&GridItem { val, coord: Point{x, y}}| (x, y));
        result
    }

    fn from<I: Copy, F>(input: &str, mapping: F) -> Grid<I>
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

#[derive(Debug, Clone, Copy)]
struct Point {
    x: usize,
    y: usize
}

impl fmt::Display for Point{
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "({}, {})", self.x, self.y)
    }
}

#[derive(Debug, Clone, Copy)]
struct GridItem<V> {
    val: V,
    coord: Point
}