use std::{fmt::Debug, time::Instant};

/// Runs `f`, printing its result and how long it took.
pub fn timed<T: Debug>(name: &str, f: impl FnOnce() -> T) -> T {
    let start = Instant::now();
    let result = f();
    println!("{name}: {result:?} ({:?})", start.elapsed());
    result
}


pub mod grid_utils{
    use std::fmt::{Display, Formatter};

    pub fn mid_pnt(p1: &Point, p2: &Point) -> Point{
        Point { x: (p1.x + p2.x)/2, y: (p1.y + p2.y)/2 }
    }


    pub fn x_diff(p1: &Point, p2: &Point) -> usize{
        p1.x.abs_diff(p2.x)
    }

    pub fn y_diff(p1: &Point, p2: &Point) -> usize{
        p1.y.abs_diff(p2.y)
    }

    pub fn calc_vector(p1: &Point, p2: &Point) -> Vector2D{
        Vector2D { delta_x: (p2.x as isize) - (p1.x as isize), delta_y: (p2.y as isize) - (p1.y as isize) }
    }

    pub fn are_vectors_perp(vec1: &Vector2D, vec2: &Vector2D) -> bool{
        if vec1.delta_x == 0 && vec1.delta_y != 0 {
            return vec1.delta_y == vec2.delta_x
        }
        else if vec1.delta_y == 0 && vec1.delta_x != 0{
            return vec1.delta_x == vec2.delta_y
        }

        (vec1.delta_y*vec2.delta_y)/(vec1.delta_x*vec2.delta_x) == -1
    }

    #[derive(Debug, Clone, Copy)]
    pub struct Vector2D{
        pub delta_x: isize,
        pub delta_y: isize
    }

    #[derive(Debug, Clone)]
    pub struct Grid<V: Copy> {
        internal_vec: Vec<Vec<V>>
    }

    impl<V: Copy + Display> Grid<V>{
        pub fn num_of_rows(&self) -> usize {
            self.internal_vec.len()
        }

        pub fn nums_of_columns(&self) -> usize {
            self.internal_vec.get(0).expect("Atleast 1 row required").len()
        }

        pub fn get(&self, point: Point) -> Option<&V>{
            self.internal_vec.get(point.y).and_then(|v| v.get(point.x))
        }

        pub fn replace<F>(&mut self, point: Point, replace_fn: F) -> Result<&mut Self,String>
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

        pub fn replace_multi<F>(&mut self, points: &[Point], replace_fn: F) -> Result<&mut Self,String>
        where
        F: Fn(V) -> V
        {
            for point in points {
                self.replace(*point, &replace_fn)?;
            }
            Ok(self)
        }

        pub fn items(&self) -> Vec<GridItem<V>>{
            let mut result: Vec<GridItem<V>> = Vec::new();
            for (y, r) in self.clone().internal_vec.iter().enumerate(){
                for (x, v) in r.iter().enumerate(){
                    result.push(GridItem {val: *v, coord: Point { x, y }});
                }
            }
            result.sort_by_key(|&GridItem { val, coord: Point{x, y}}| (x, y));
            result
        }

        pub fn from<I: Copy, F>(input: &str, mapping: F) -> Grid<I>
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

    impl<V: Copy + Display> Display for Grid<V> {
        fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
            for r in self.internal_vec.iter(){
                write!(f, "{}", r.clone().iter().map(ToString::to_string).collect::<Vec<_>>().join(" | "));
                write!(f, "\n");
            }
            write!(f, "\n");
            Ok(())
        }
    }

    #[derive(Debug, Clone, Copy, PartialEq, Hash, Eq)]
    pub struct Point {
        pub x: usize,
        pub y: usize
    }

    impl Display for Point{
        fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
            write!(f, "({}, {})", self.x, self.y)
        }
    }

    #[derive(Debug, Clone, Copy)]
    pub struct GridItem<V> {
        pub val: V,
        pub coord: Point
    }
}