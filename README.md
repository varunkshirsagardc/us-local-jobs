# Where metro areas added jobs, 2014 to 2024

R scripts by Geospatial Diagnostics LLC that place payroll jobs on census blocks in large US metro areas, find the employment clusters of each area and compare job growth inside and outside them.

## What the analysis shows

Jobs grew faster outside the established employment clusters than inside them in at least 15 of 19 large metro areas, between 2014 and 2024. The count is 17 in the records after the address check, which is what `48_screen_all_areas.R` prints. Chicago and Boston are the exceptions. In New York and Atlanta the comparison depends on a single year in which the records moved a large number of jobs, as the Limits section explains. Under the main definition of a cluster and eight alternatives, applied to the records before the address check, the count ranges from 15 to 19.

The 47 areas are built from 64 official metro areas and held about 59 percent of the nation's jobs in 2024. Across all 47 areas, the established clusters lost a share of their area's jobs in 41 after the address check, or 39 with New York and Atlanta set aside. Among the 12 areas where jobs grew by 2 percent a year or more, they lost share in 11, with Charlotte as the exception. The chart of the 47 areas leaves out Las Vegas, which stretches its scale. A note below the chart names it.

The 47 areas were also divided at their median job growth. In the faster-growing half, jobs grew in all 14 major industries, each of them faster than in the slower-growing half and faster outside the established clusters than inside them. About 82 percent of the jobs added in the faster-growing areas were outside the established clusters, where 67 percent of the jobs were in 2014.

The scripts produce these figures:

- a bar chart that compares the clusters with the rest of each of 19 large areas (`46_centers_chart.R`);
- a chart of job growth against the change in the clusters' share of jobs, for the 47 areas (`50_scatter_all_areas.R`);
- two charts of job growth by industry, in faster-growing and slower-growing areas and inside and outside the established clusters (`52_sectors_in_out.R`);
- a map of jobs added in Dallas-Fort Worth in hexagons of 2.2 square miles (`45_map_dallas.R`);
- a chart of the ten strongest growth spots of Dallas-Fort Worth before and after the address check (`59_artifact_chart.R`);
- two maps side by side, of Dallas-Fort Worth and Chicago, drawn to one scale (`53_maps_metros.R`);
- a chart that sets the jobs added in the hotspots of Dallas-Fort Worth against the built surface they gained, measured from satellite images (`56_surface_check_dallas.R` and `58_surface_chart.R`);
- two aerial photographs of one hotspot, Legacy West in Plano, in 2014 and 2024 (`57_naip_pair.R`).

## Data

All inputs are public and are downloaded by the scripts. The blocks and hexagons used here can also hold data from commercial vendors, such as travel times with congestion, foot traffic or transactions, so the analysis can complement a user's own sources.

- Jobs by census block and year: LEHD Origin-Destination Employment Statistics (LODES), version 8.5, US Census Bureau, for 2010 to 2024.
- County employment totals: Quarterly Census of Employment and Wages (QCEW), Bureau of Labor Statistics.
- Boundaries, block locations, water and highways: TIGER/Line 2020, US Census Bureau.
- Built surface: Annual National Land Cover Database (fractional impervious surface, from Landsat images), US Geological Survey, for 2014 and 2024.
- Aerial photographs: National Agriculture Imagery Program (NAIP), US Department of Agriculture, read from the Microsoft Planetary Computer.

## Method

- **Areas.** An area is an official metro area widened to nearby counties with strong commuting ties. The counties of each area are listed in `config/area_counties.csv`. The areas are listed in `config/metros.csv`.
- **Jobs.** Private jobs in each county and year are scaled to private employment in the QCEW. A county and year whose factor falls outside 0.5 to 2 is left as LODES records it. Government jobs are kept as LODES records them.
- **Employment clusters.** An employment cluster here is a place where jobs are dense, found from the data. It does not mean a group of related industries. The code and the file names call clusters "centers". Each census block is assigned to the H3 cell of 25 to 30 acres that contains its interior point. The density of a cell is measured over the cell and the two rings of cells around it, about 0.8 square miles. The densest cells that together hold half of an area's jobs are joined where they touch, except across 500 feet or more of water. A group with at least two cells and 10,000 jobs is a cluster. Clusters are fixed at their 2011 to 2012 boundaries, so no cluster is chosen for how it performed later.
- **Distance from downtown.** The center of an area is the jobs-weighted midpoint of its central business district. The district is found in the same way as a cluster, from the densest cells that together hold 20 percent of the area's jobs: groups of fewer than 10 cells are set aside and the group with the most jobs is kept. Distance is a straight line from the center to each cell. In Dallas-Fort Worth, jobs within 3 miles of the center grew by 18 percent between 2014 and 2024, jobs 3 to 10 miles out by 8 percent and jobs 10 to 25 miles out by 30 percent. In Chicago the figures are 14 and 3 percent, with almost no change at 10 to 25 miles (minus 0.5 percent). `55_readme_numbers.R` prints these figures.
- **Industries.** LODES gives the jobs of each block in 20 sectors. A major industry is a sector with at least 2 percent of all jobs. The areas are put in two groups, above and below the median job growth of the 47 areas. The jobs of the areas in a group are added together before growth is worked out. New clusters are land outside the established clusters that was part of a cluster by 2023 to 2024.
- **A check against satellite data.** For Dallas-Fort Worth, the jobs added in each hexagon of 2.2 square miles are set against the change in built surface, which uses no employer address. Each hexagon that added at least 5,000 jobs is compared with hexagons that added fewer, were built to a similar degree in 2014 (within 5 percentage points) and lie at a similar distance from downtown Dallas (within 5 miles). The 16 such hexagons that were less than 60 percent built in 2014 gained a median of 7.2 points of built surface, against 1.5 in their comparison groups. `58_surface_chart.R` prints these figures.
- **Reported addresses.** LODES places a job at the address an employer reports. A block that gains at least 3,000 jobs in one year is matched with a block within 5 miles that lost a similar number, within 25 percent, in the same year, or up to 3 years earlier when the jobs stayed away from the first block in between. The matched jobs are counted at the later block in the years before the loss. The parameters are at the top of `48_screen_all_areas.R`. Every match is listed in `relocations.csv` for each area. In Dallas-Fort Worth, which added about 850,000 jobs, or 26 percent, two of the ten hexagons with the largest gains in the records as published lose most of their gain after the check. `55_readme_numbers.R` prints these figures.

## How to run

Install R, open it in this folder and run:

```r
source("run_all.R")
```

The scripts install the packages they need. A full run takes several hours and tens of gigabytes of disk space. Each script can also be run on its own, in the order given in `run_all.R`. The figures are written to `data/derived/summary_hex/maps_note`.

The last step, `55_readme_numbers.R`, prints every figure quoted in this file and writes them to `data/derived/summary_hex/readme_numbers.txt`. It states for each figure whether it comes from the records as published or after the address check.

The parameters of each step are at the top of its script.

## Limits

- The records cover most payroll jobs. They leave out the self-employed and contract workers.
- Every job counts the same, whatever its pay or hours.
- A job is placed at the establishment it belongs to. The records cannot show whether the worker travels there or works remotely.
- The Census Bureau discourages year-over-year comparisons of these records and recommends analyzing trends over longer periods and adding blocks up before use (OnTheMap Help and Documentation, Frequently Asked Questions, https://lehd.ces.census.gov/applications/help/onthemap.html). This analysis compares 2014 with 2024, works with cells that hold thousands of jobs and treats large one-year jumps as possible artifacts. Earlier years are generally not revised when a new year is released, although files with new or corrected data are sometimes reissued, so a change in the Bureau's methods during the decade could still affect a result.
- The change in the clusters' share of jobs is a relative measure. A cluster can add jobs quickly and still lose share when the area around it grows faster.
- The industry figures use 20 broad sectors. The address check is applied to them by moving the same number of jobs between blocks, divided among industries in proportion to the block the jobs leave, since the records do not name employers. A change in the industry code of an employer that stays at its address is not corrected.
- New clusters are identified by their density at the end of the period, so their job growth is fast by construction.
- A job is recorded at the employer's reported address, which is sometimes a different site from the place of work. The address check cannot tell a changed address from a real move. A real move of a large employer within 5 miles is also held at the new address and shows no change. Two unrelated events of similar size could also be matched. The matches are therefore possible artifacts.
- The address check does not catch every case. In New York, three blocks in established clusters lost about 220,000 jobs in 2015 with no matching gain nearby. In Atlanta, a block at the airport lost about 35,000 jobs in 2018. About 22,500 of them appeared in a block outside the clusters, across a county line, and about 13,500 in another block of the same cluster. The check matches one loss with one gain, so it does not catch a loss divided between two blocks. The charts show both areas as recorded. Measured from the year after the change, the established clusters grew faster than the rest in New York (1.3 against 0.8 percent a year from 2015) and more slowly in Atlanta (1.3 against 1.7 percent a year from 2018). Over the whole decade, with the 22,500 jobs counted in Atlanta's clusters again, the gap between the clusters and the rest of the area narrows to about 0.1 percentage points a year. Atlanta is therefore too close to call. `55_readme_numbers.R` prints these figures.
- Massachusetts has almost no jobs in the files for 2010. No figure quoted here uses that year.
- Michigan has no data for 2022 to 2024, so Detroit is left out. Hartford is left out because Connecticut changed its county system.
- The check against satellite data covers one metro area. Built surface includes roads, parking and housing, and a high building adds jobs without adding surface, so the check cannot judge places that were already built. New building shows that development took place. It does not confirm the number of jobs.
- The results describe where jobs are recorded. They are associations and do not establish causes.

## How the code was written

The scripts were written with an AI coding assistant (Claude, by Anthropic) at the direction of Varun Kshirsagar, who specified the analysis, ran every script and reviewed the results.

## Support

The code and figures are free for anyone to use under the licenses below. They are provided as they are, without support. Geospatial Diagnostics LLC does not answer questions about installing or running the scripts.

## License

The code is licensed under the MIT License. The figures are licensed under CC BY 4.0, which allows reuse with credit to Geospatial Diagnostics LLC. The data belong to their public sources.

Geospatial Diagnostics LLC, https://geospatialdiagnostics.com
