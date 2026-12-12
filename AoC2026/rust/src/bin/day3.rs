use std::collections::HashSet;
use std::convert::identity;
use std::fs;

use aoc2026::grid_utils::{Grid, GridItem, Point, are_vectors_perp, calc_vector, x_diff, y_diff};
use aoc2026::timed;

fn main() {
    let f = fs::read_to_string("./inputs/day3.txt");

    let input_string = f.expect("Must be there");
    let input = input_string.as_str();

    let grid = Grid::<char>::from(input, identity);

    timed("Part 1", || part1(grid.clone()));
    timed("Part 2", || part2(grid.clone()));
}

fn part1(grid: Grid<char>) {
    let grid_trees: Vec<GridItem<char>> = grid
        .items()
        .into_iter()
        .filter(|GridItem { val, coord: _ }| *val == '#')
        .collect();

    let mut count = 0;

    for i in 0..grid.num_of_rows() {
        let points_in_row: Vec<&GridItem<char>> = grid_trees
            .iter()
            .filter(
                |GridItem {
                     val: _,
                     coord: Point { x: _, y },
                 }| *y == i,
            )
            .collect();

        for p1 in 0..points_in_row.len() {
            for p2 in p1 + 1..points_in_row.len() {
                let point1 = points_in_row[p1].coord;
                let point2 = points_in_row[p2].coord;
                let x_dist = x_diff(&point1, &point2);
                let point3 = Point {
                    x: point1.x,
                    y: point1.y + x_dist,
                };
                let point4 = Point {
                    x: point2.x,
                    y: point2.y + x_dist,
                };
                if grid.get(point3).is_some_and(|c| *c == '#')
                    && grid.get(point4).is_some_and(|c| *c == '#')
                {
                    count += 1;
                }
            }
        }
    }

    println!("Part 1: {:?}", count);
}

fn part2(grid: Grid<char>) {
    let grid_trees: Vec<GridItem<char>> = grid
        .items()
        .into_iter()
        .filter(|GridItem { val, coord: _ }| *val == '#')
        .collect();

    let mut count = 0;

    let mut square_set: HashSet<(Point, Point)> = HashSet::new();

    for p1 in 0..grid_trees.len() {
        for p2 in p1 + 1..grid_trees.len() {
            let point1 = grid_trees[p1].coord;
            let point2 = grid_trees[p2].coord;
            if (point1.x >= point2.x) && (point1.y > point2.y) {
                continue;
            }
            let x_dist = x_diff(&point1, &point2);
            let y_dist = y_diff(&point1, &point2);
            let point3 = Point {
                x: point1.x + y_dist,
                y: point1.y + x_dist,
            };
            let point4 = Point {
                x: point2.x + y_dist,
                y: point2.y + x_dist,
            };
            let vec1 = calc_vector(&point1, &point2);
            let vec2 = calc_vector(&point2, &point4);

            if grid.get(point3).is_some_and(|c| *c == '#')
                && grid.get(point4).is_some_and(|c| *c == '#')
                && are_vectors_perp(&vec1, &vec2)
                && !square_set.contains(&(point1, point4))
            {
                count += 1;
                square_set.insert((point1, point4));
            }
        }
    }

    println!("Part 2: {:?}", count);
}
