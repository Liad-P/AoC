fn main(){

}

#[derive(Debug)]
struct Grid<V> {
    internal_vec: Vec<Vec<V>>
}

impl<V> Grid<V>{
    fn num_of_rows(&self) -> usize {
        self.internal_vec.len()
    }

    fn nums_of_columns(&self) -> usize {
        self.internal_vec.get(0).expect("Atleast 1 row required").len()
    }

    fn get(&self, point: Point) -> Option<&V>{
        self.internal_vec.get(point.y).and_then(|v| v.get(point.x))
    }
}

struct Point {
    x: usize,
    y: usize
}