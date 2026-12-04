pub fn fetch_body_str(url: String) -> String {
    dotenvy::dotenv().ok();

    let session = std::env::var("AOC_SESSION")
        .expect("AOC_SESSION environment variable not set");

    reqwest::blocking::Client::new()
        .get(url)
        .header("Cookie", format!("session={session}"))
        .send()
        .expect("Failed to fetch input")
        .error_for_status()
        .expect("HTTP request failed")
        .text()
        .expect("Failed to read response")
}

pub fn input_AOC_URL(day: u32) -> String {
    format!("https://adventofcode.com/2026/day/{day}/input")
}