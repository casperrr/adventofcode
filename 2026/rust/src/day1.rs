// Advent of Code 2026 - Day 1
use crate::util::fetch_input::fetch_input;

use std::collections::HashMap;
use std::cmp::Reverse;

fn day1_input() -> Vec<i32> {
    let input = fetch_input(1);
    input.lines()
         .map(|line| line.parse().expect("Invalid number"))
         .collect()
}

fn count_nums(nums: &[i32]) -> Vec<(i32, usize)> {
    let mut freq = HashMap::new();
    for &num in nums {
        *freq.entry(num).or_insert(0usize) += 1;
    }
    let mut counts: Vec<_> = freq.into_iter() .collect();
    counts.sort_by_key(|&(num, count)| (Reverse(count), num));
    counts
}

pub fn day1p1() -> i32 {
    let imp = day1_input();
    
    count_nums(&imp).into_iter()
        .take(3)
        .map(|(n, _)| n)
        .product()
}

pub fn day1p2() -> i32 {
    let imp = day1_input();

    count_nums(&imp).into_iter()
        .rev()
        .take(3)
        .map(|(n, _)| n)
        .product()
}