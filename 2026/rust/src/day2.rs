// Advent of Code 2026 - Day 2
use crate::util::fetch_input::fetch_input;

use std::cmp::Reverse;

fn day2_input() -> String {
    fetch_input(2).trim().to_string()
}

fn char_val(c: char) -> i32 {
    match c {
        'r' => 0,
        'o' => 1,
        'y' => 2,
        'g' => 3,
        'b' => 4,
        'v' => 5,
        _ => panic!("fuck off u stinky bastard: {}", c),
    }
}

fn dist(c: char, t: char) -> i32 {
    (char_val(t) + 6 - char_val(c) - 1) % 6 + 1
}

fn total_dist(s: &str) -> i32 {
    let mut curr  = 'r';
    s.chars().fold(0, |acc, t| {
        let d = dist(curr, t);
        curr = t;
        acc + d 
    })
}

fn sort_dists(s: &str) -> String {
    let mut dists: Vec<(i32, char)> = s.chars()
        .map(|t| (dist('r', t), t))
        .collect();
    dists.sort_by_key(|&(d, _)| Reverse(d));
    dists.into_iter()
        .map(|(_, c)| c)
        .collect()
}

pub fn day2p1() -> i32 {
    total_dist(&day2_input())
}

pub fn day2p2() -> i32 {
    total_dist(&sort_dists(&day2_input()))
}