//! Voronoi area scoring, matching Elm's `Rules.Territory`.
//! Each surviving stone owns the board points nearest to its centre. Cells are
//! clipped to the full 1000-unit square, including occupied space: there is no
//! stone-count bonus or automatic removal of dead groups. `areas` and `result`
//! are raw territory; `result_with_komi` adds White's compensation for game scoring.
//!
//! Pass unique surviving stones, such as `game.position().stones()`. Scoring is
//! independent of stone radius, connectivity, and move history.
//!
//! ```
//! use continugo_rules::{Color, Game, Spot, territory};
//!
//! let game = Game::default().play(Spot { x: 500, y: 500 })?;
//! let areas = territory::areas(game.position().stones());
//! assert_eq!(territory::result(areas), territory::Outcome::Win(Color::Black, 1_000_000.0));
//! # Ok::<(), String>(())
//! ```

use crate::{COORD_RANGE, Color, Spot, Stone};

const BOARD_AREA: f64 = (COORD_RANGE * COORD_RANGE) as f64;

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Point {
    pub x: f64,
    pub y: f64,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Cell {
    pub color: Color,
    pub polygon: Vec<Point>,
}

#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct Areas {
    pub black: f64,
    pub white: f64,
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Outcome {
    Draw,
    Win(Color, f64),
}

// Keep the half-plane closer to site than other. The midpoint form avoids
// subtracting large squared distances, just as in the Elm implementation.
fn clip(site: Spot, other: Spot, polygon: &[Point]) -> Vec<Point> {
    let Some(&last) = polygon.last() else {
        return Vec::new();
    };
    let dx = f64::from(other.x) - f64::from(site.x);
    let dy = f64::from(other.y) - f64::from(site.y);
    let mx = (f64::from(site.x) + f64::from(other.x)) / 2.0;
    let my = (f64::from(site.y) + f64::from(other.y)) / 2.0;
    let side = |p: Point| (p.x - mx) * dx + (p.y - my) * dy;

    let mut clipped = Vec::new();
    let mut previous = last;
    for &current in polygon {
        let previous_side = side(previous);
        let current_side = side(current);
        if (previous_side <= 0.0) != (current_side <= 0.0) {
            let t = previous_side / (previous_side - current_side);
            clipped.push(Point {
                x: previous.x + t * (current.x - previous.x),
                y: previous.y + t * (current.y - previous.y),
            });
        }
        if current_side <= 0.0 {
            clipped.push(current);
        }
        previous = current;
    }
    clipped
}

fn polygon_area(polygon: &[Point]) -> f64 {
    let Some(&last) = polygon.last() else {
        return 0.0;
    };
    let mut previous = last;
    let mut twice_area = 0.0;
    for &current in polygon {
        twice_area += previous.x * current.y - previous.y * current.x;
        previous = current;
    }
    twice_area.abs() / 2.0
}

// Only Delaunay neighbors can bound a site's Voronoi cell.
fn neighbors(stones: &[Stone]) -> Vec<Vec<usize>> {
    let points: Vec<_> = stones
        .iter()
        .map(|s| delaunator::Point {
            x: f64::from(s.spot.x),
            y: f64::from(s.spot.y),
        })
        .collect();
    let triangulation = delaunator::triangulate(&points);
    let mut neighbors = vec![Vec::new(); stones.len()];
    if triangulation.triangles.is_empty() {
        // Collinear sites (including zero, one or two sites) form a chain.
        let mut order: Vec<_> = (0..stones.len()).collect();
        order.sort_unstable_by_key(|&i| (stones[i].spot.x, stones[i].spot.y));
        for pair in order.windows(2) {
            neighbors[pair[0]].push(pair[1]);
            neighbors[pair[1]].push(pair[0]);
        }
    } else {
        for triangle in triangulation.triangles.chunks_exact(3) {
            for (a, b) in [
                (triangle[0], triangle[1]),
                (triangle[1], triangle[2]),
                (triangle[2], triangle[0]),
            ] {
                neighbors[a].push(b);
                neighbors[b].push(a);
            }
        }
    }
    for adjacent in &mut neighbors {
        // Preserve the original clipping order to limit floating-point drift.
        adjacent.sort_unstable();
        adjacent.dedup();
    }
    neighbors
}

pub fn cells(stones: &[Stone]) -> Vec<Cell> {
    let size = f64::from(COORD_RANGE);
    let neighbors = neighbors(stones);
    stones
        .iter()
        .enumerate()
        .map(|(i, stone)| {
            let mut polygon = vec![
                Point { x: 0.0, y: 0.0 },
                Point { x: size, y: 0.0 },
                Point { x: size, y: size },
                Point { x: 0.0, y: size },
            ];
            for &other in &neighbors[i] {
                polygon = clip(stone.spot, stones[other].spot, &polygon);
            }
            Cell {
                color: stone.color,
                polygon,
            }
        })
        .collect()
}

pub fn areas(stones: &[Stone]) -> Areas {
    let mut total = Areas::default();
    for cell in cells(stones) {
        let area = polygon_area(&cell.polygon);
        match cell.color {
            Color::Black => total.black += area,
            Color::White => total.white += area,
        }
    }
    total
}

/// Komi is in SZ² point-equivalents, while Outcome margins remain coordinate area.
pub fn result_with_komi(board: crate::Board, mut territory: Areas, komi: f64) -> Outcome {
    territory.white += komi * BOARD_AREA / f64::from(board.size()).powi(2);
    result(territory)
}

pub fn result(territory: Areas) -> Outcome {
    let margin = territory.black - territory.white;
    if margin.abs() <= BOARD_AREA * 1e-10 {
        Outcome::Draw
    } else if margin > 0.0 {
        Outcome::Win(Color::Black, margin)
    } else {
        Outcome::Win(Color::White, -margin)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn check_against_all_pairs(stones: &[Stone]) {
        let cells = cells(stones);
        assert_eq!(cells.len(), stones.len());
        let size = f64::from(COORD_RANGE);
        let mut total = 0.0;
        for (stone, cell) in stones.iter().zip(cells) {
            let mut reference = vec![
                Point { x: 0.0, y: 0.0 },
                Point { x: size, y: 0.0 },
                Point { x: size, y: size },
                Point { x: 0.0, y: size },
            ];
            for other in stones {
                reference = clip(stone.spot, other.spot, &reference);
            }
            let area = polygon_area(&cell.polygon);
            assert!(
                (area - polygon_area(&reference)).abs() < 1e-5,
                "cell mismatch at {:?}: {area} vs {}",
                stone.spot,
                polygon_area(&reference)
            );
            assert_eq!(cell.color, stone.color);
            total += area;
        }
        if !stones.is_empty() {
            assert!((total - BOARD_AREA).abs() < 1e-5);
        }
    }

    fn stone(x: i32, y: i32) -> Stone {
        Stone {
            color: if (x + y) % 2 == 0 {
                Color::Black
            } else {
                Color::White
            },
            spot: Spot { x, y },
        }
    }

    #[test]
    fn delaunay_matches_all_pairs_on_degenerate_positions() {
        // Every subset includes collinear and cocircular cases, including board edges.
        for mask in 0..512 {
            let mut stones = Vec::new();
            for i in 0..9 {
                if mask & (1 << i) != 0 {
                    stones.push(stone((i % 3) * 499, (i / 3) * 499));
                }
            }
            check_against_all_pairs(&stones);
            stones.reverse();
            check_against_all_pairs(&stones);
        }
        for points in [
            vec![(0, 0), (999, 999), (500, 500), (1, 1)],
            vec![(500, 0), (500, 999), (500, 1), (500, 501)],
            vec![(0, 999), (999, 0), (500, 499), (1, 998)],
            vec![(0, 0), (999, 998), (998, 997), (1, 1)],
        ] {
            check_against_all_pairs(
                &points
                    .into_iter()
                    .map(|(x, y)| stone(x, y))
                    .collect::<Vec<_>>(),
            );
        }
    }

    #[test]
    fn delaunay_matches_all_pairs_on_random_positions() {
        let mut state = 123_u64;
        for count in [3, 10, 50, 100, 200, 254, 400] {
            for _ in 0..8 {
                let mut stones = Vec::new();
                while stones.len() < count {
                    state = state.wrapping_mul(6364136223846793005).wrapping_add(1);
                    let x = ((state >> 32) % 1000) as i32;
                    state = state.wrapping_mul(6364136223846793005).wrapping_add(1);
                    let y = ((state >> 32) % 1000) as i32;
                    if !stones.iter().any(|s: &Stone| s.spot == (Spot { x, y })) {
                        stones.push(stone(x, y));
                    }
                }
                check_against_all_pairs(&stones);
            }
        }
    }

    #[test]
    fn polygon_area_is_independent_of_orientation() {
        let mut triangle = vec![
            Point { x: 0.0, y: 0.0 },
            Point { x: 7.0, y: 0.0 },
            Point { x: 0.0, y: 3.0 },
        ];
        assert_eq!(polygon_area(&triangle), 10.5);
        triangle.reverse();
        assert_eq!(polygon_area(&triangle), 10.5);
        assert_eq!(polygon_area(&[]), 0.0);
        assert_eq!(polygon_area(&triangle[..2]), 0.0);
    }

    #[test]
    fn real_leads_are_not_confused_with_rounding_noise() {
        assert_eq!(result(Areas::default()), Outcome::Draw);
        assert_eq!(
            result(Areas {
                black: 500000.000001,
                white: 499999.999999
            }),
            Outcome::Draw
        );
        assert_eq!(
            result(Areas {
                black: 500001.0,
                white: 499999.0
            }),
            Outcome::Win(Color::Black, 2.0)
        );
        assert_eq!(
            result(Areas {
                black: 499999.0,
                white: 500001.0
            }),
            Outcome::Win(Color::White, 2.0)
        );
    }
}
