use std::collections::HashSet;
use std::convert::identity;
use std::fmt::{self, Error};
use std::fmt::Display;
use std::fs;

fn main(){
    let f = fs::read_to_string("./inputs/day3.txt");

    // part1(f.expect("Must be there").as_str());
    part2(f.expect("Must be there").as_str());
    
    // println!("{:?}", Grid::<char>::from(f.expect("Must be there").as_str(), identity).items());
    
    // println!("{:?}", Grid::<char>::from(f.expect("Must be there").as_str(), identity).items().iter().filter(|GridItem {val,  coord: _}| *val == '#').collect::<Vec<GridItem<char>>>());
}

fn part1(s: &str){
    let grid = Grid::<char>::from(s, identity);
    let binding = grid.clone().items();
    let test: Vec<GridItem<char>> = binding.into_iter().filter(|GridItem {val,  coord: _}| *val == '#').collect();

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

    println!("Part 1: {:?}", count);
}

fn part2(s: &str){
    let grid = Grid::<char>::from(s, identity);
    println!("{grid}");
    let binding = grid.clone().items();
    let test: Vec<GridItem<char>> = binding.into_iter().filter(|GridItem {val,  coord: _}| *val == '#').collect();

    let mut count = 0;

    let mut square_set: HashSet<(Point, Point)> = HashSet::new();



    for p1 in 0..test.len(){
        for p2 in p1+1..test.len(){
            let point1 = test[p1];
            let point2 = test[p2];
            if (point1.coord.x >= point2.coord.x) && (point1.coord.y > point2.coord.y){
                continue;
            }
            let x_dist = x_diff(&point1.coord, &point2.coord);
            let y_dist = y_diff(&point1.coord, &point2.coord);
            let point3 = Point { x: point1.coord.x + y_dist, y: point1.coord.y + x_dist };
            let point4 = Point { x: point2.coord.x + y_dist, y: point2.coord.y + x_dist };
            let vec1 = calc_vector(&point1.coord, &point2.coord);
            let vec2 = calc_vector(&point2.coord, &point4);
            

            if grid.get(point3).is_some_and(|c| *c == '#') 
                && grid.get(point4).is_some_and(|c| *c == '#')
                && are_vectors_perp(&vec1, &vec2)
                && !square_set.iter().any(|(p1, p4)| *p1 == point1.coord && point4 == *p4)
                {
                println!("{:?}", vec1);
                println!("{:?}", vec2);
                println!("{:?}", point1.coord);
                println!("{:?}", point2.coord);
                let is_perp = are_vectors_perp(&vec1, &vec2);
                println!("{is_perp}");
                count += 1;
                let mut test_grid = grid.clone();
                test_grid
                .replace_multi(&[point1.coord, point2.coord, 
                    point3, 
                    point4], |c| 'X')
                    .expect("should have worked");
                println!("{test_grid}");
                square_set.insert((point1.coord, point4));
            }
        }
        
    }

    println!("Part 2: {:?}", count);
}

fn mid_pnt(p1: &Point, p2: &Point) -> Point{
    Point { x: (p1.x + p2.x)/2, y: (p1.y + p2.y)/2 }
}


fn x_diff(p1: &Point, p2: &Point) -> usize{
    p1.x.abs_diff(p2.x)
}

fn y_diff(p1: &Point, p2: &Point) -> usize{
    p1.y.abs_diff(p2.y)
}

fn calc_vector(p1: &Point, p2: &Point) -> Vector2D{
    Vector2D { delta_x: (p2.x as isize) - (p1.x as isize), delta_y: (p2.y as isize) - (p1.y as isize) }
}

fn are_vectors_perp(vec1: &Vector2D, vec2: &Vector2D) -> bool{
    if vec1.delta_x == 0 && vec1.delta_y != 0 {
        return vec1.delta_y == vec2.delta_x
    }
    else if vec1.delta_y == 0 && vec1.delta_x != 0{
        return vec1.delta_x == vec2.delta_y
    }

    (vec1.delta_y*vec2.delta_y)/(vec1.delta_x*vec2.delta_x) == -1
}

#[derive(Debug, Clone, Copy)]
struct Vector2D{
    delta_x: isize,
    delta_y: isize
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

    fn replace<F>(&mut self, point: Point, replace_fn: F) -> Result<&mut Self,String>
    where
    F: Fn(V) -> V
    {
        let new_val = self.get(point).and_then(|v| Some(replace_fn(*v)));
        if new_val.is_none(){
            return Err(String::from("No point found"));
        }
        self.internal_vec[point.y][point.x] = new_val.expect("Already checked for is none");
        Ok(self)
    }

    fn replace_multi<F>(&mut self, points: &[Point], replace_fn: F) -> Result<&mut Self,String>
    where
    F: Fn(V) -> V
    {
        for point in points {
            self.replace(*point, &replace_fn)?;
        }
        Ok(self)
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
            write!(f, "\n");
        }
        write!(f, "\n");
        Ok(())
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Hash, Eq)]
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