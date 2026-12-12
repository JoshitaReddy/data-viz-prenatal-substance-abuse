# Prenatal Substance Use Policy Atlas

An interactive visualization of state-level law enforcement referral policies concerning alleged substance use during pregnancy in the United States.

## Overview

The Prenatal Substance Use Policy Atlas is a research visualization prototype designed to make complex policy information accessible to researchers, legal professionals, policymakers, advocates, and the general public.

Using an interactive tile map representing all 50 U.S. states and Washington, D.C., the application enables users to explore, filter, and compare state-level referral policies without requiring technical or statistical expertise.

## Demo

![Interactive Dashboard Demo](demo/demo.gif)

## Features

- **Interactive Tile Map:** Explore referral policies across 51 jurisdictions.
- **Dynamic Tooltips:** Hover over states to preview policy information.
- **State-Level Exploration:** Access detailed state-specific policy summaries.
- **Multi-State Comparison:** Compare policies across selected jurisdictions.
- **Dynamic Layout:** Switch between geographic and policy-based tile arrangements.
- **Interactive Legend:** Highlight and filter jurisdictions by policy category.
- **Search and Filtering:** Explore by state, geographic region, or policy-related keywords.
- **Data Export:** Download filtered policy records in CSV format.
- **Fullscreen Mode:** Explore the visualization in an expanded view.

## Policy Categories

The visualization represents three referral policy classifications:

- Law enforcement only notified if other abuse, neglect or criminal concerns arise.
- Law enforcement notified under certain circumstances.
- Automatically/always notify law enforcement.

The color encoding represents differences in referral policy classifications, not policy effectiveness, actual referral frequency, or health outcomes.

## Data Source

The application uses publicly released research data from **The Marshall Project** on state-level law enforcement referral policies concerning alleged substance use during pregnancy.

- [Original Research and Dataset](https://www.themarshallproject.org/2026/02/18/pregnancy-drugs-law-enforcement-referral-data)
- [Research Methodology](https://www.themarshallproject.org/2026/02/10/pregnancy-drug-criminal-referrals-methodology)

The dataset contains three primary fields:

| Field | Description |
|---|---|
| State | State or jurisdiction name |
| Referral policy category | Classification of law enforcement referral policy |
| State policy summary | Description of the jurisdiction's referral practices and policies |

No synthetic policy records are used. The current visualization represents policy classifications rather than actual referral statistics.

## Tech Stack

| Tech | Purpose |
|---|---|
| R | Data processing and transformation |
| R Shiny | Reactive visualization framework |
| HTML and CSS | Interface design and styling |
| JavaScript | Interactive visualization components |
| Shinylive | Browser-based deployment |

## Running Locally

1. Clone the repository.
2. Install R and RStudio.
3. Install the Shiny package using `install.packages("shiny")`.
4. Obtain the original dataset from The Marshall Project.
5. Place `state-referral-policies-for-public-release.csv` in the application directory.
6. Open `app.R` in RStudio and select **Run App**.


## Disclaimer

This is an independently developed, non-commercial research visualization prototype. It is not affiliated with or endorsed by The Marshall Project.

The information presented reflects the source dataset and may not account for subsequent policy changes. This application is intended for informational and educational purposes and does not constitute legal or medical advice.
