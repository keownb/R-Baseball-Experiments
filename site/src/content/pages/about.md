<div class="section">

## What Is This?

I had the idea for this project in 2019 while playing around with FanGraphs'
[Cumulative WAR by Age](https://www.fangraphs.com/leaders/war-graphs?players=4772&wg=2)
charts. I was comparing charts for good Mariners at different positions across the team's history, and thought that graphing them "in time" would be an interesting storytelling visualization. There's no particular *analytical* question behind the idea, but I thought it would be a fun and unique view of the peaks and troughs in a franchise's history, and make for some interesting broad comparisons among teams.

I got partway into the project in 2020 before being derailed, partially by life but primarily by my own lack of R and programming skills. Here's an [extant graph](https://github.com/keownb/R-Baseball-Experiments/blob/master/archive/All30since1960_labels.png) from that attempt; the basic idea worked and had promise, but my R skills were lacking and soon the ratio of frustration to progress became unsustainable. Luckily, AI is good at R, and I finished my initial vision to my satisfaction in a couple weekends of work in early 2026. In November 2026, I did another round of fit and finish and consider this a 1.0 product.

As expected, there's no deep insight unlocked, but the charts are fun to look around in. Some things I've noticed:

- You can really see how scarce consistent WAR is at some positions by looking at the [Catcher graph in the expansion era](https://baseball.bricekeown.net/war_explorer?pos=c&era=1961).
- The Miami [World Series teams](https://baseball.bricekeown.net/team_breakdown?team=MIA&width=zscore&war=fg&postseason=1) were incredibly thin.
- The team pages are always going to be most interesting to fans of that team, but I've been reminded of random things looking through these. Felix wasn't an All-Star in his [Cy Young season](https://baseball.bricekeown.net/team_breakdown?team=SEA&width=zscore&war=fg&awards=1&view=2.22554_0.63299_0.82001_-12). Roger Clemens [put up 19 fWAR](https://baseball.bricekeown.net/team_breakdown?team=TOR&width=zscore&war=fg&awards=1&player=815&view=1_0.5_0.78284) in 2 seasons with TOR between NYY and BOS.



</div>

<div class="section">

## How to Read / Methodology

**Cumulative WAR (Wins Above Replacement):** These visualizations chart cumulative WAR over time
for the top players at each MLB franchise. Each line traces a player's career value as it
accumulates season by season — steeper lines mean peak performance years, flat sections mean
missed time or replacement-level play. The higher a line ends, the more total value that player
delivered to that franchise. Of course this necessarily de-emphasizes the contributions of
players who moved between teams frequently, or only had one or two standout seasons.
That is by design.

When a player is traded mid-season, their WAR is allocated to each franchise
separately, and cumulative WAR is tracked independently per franchise.

**Position Designation:**

Each non-pitching player is assigned a primary position *for each franchise*, based on where
they played the most games for that team: Alex Rodriguez is a shortstop for the Mariners
and Rangers and a third baseman for the Yankees. (A player who never took the field for
a team, a DH or pinch-hitter there, keeps the position he played most in his career.)

Outfield positions (LF, CF, RF) are consolidated into OF.

Pitchers are classified as SP or RP based on whether games started exceed
50% of total games *for that franchise*, and a pitcher's own hitting WAR counts
toward his line. This rule leads to some slightly unexpected outcomes: Derek Lowe and David Wells are relief pitchers for BOS and TOR respectively, with inflated z-scores for the seasons they were really starting. Switching to an innings pitched rule moves Eric Gagne to a starting pitcher with LAD. I haven't found a clean rule that puts every pitcher where you'd expect them, but open to good ideas here.

In team breakdowns, DH is assigned per-franchise (a player counts as
a DH for a team if more than a third of his games there, DH and fielding combined,
were at DH); the grid has no DH view and keeps those players at their fielding position.
Two-way players are split by what they did: in the team breakdowns a player's batting
WAR goes on his position's panel (DH for Ohtani) and his pitching WAR on the SP/RP
panels, while the grid's All Players view adds the two together.

**Seasons on the year axis:** each season is drawn as a rise centred on its
year, from half a year before the year's tick mark to half a year after it. A line therefore starts half a year "before" a
player's first season with the franchise, at zero (or, in a view that begins later, at the
WAR he already had), and ends half a year after his last. An award marker or postseason
line sits on the tick, in the middle of the season it belongs to. This is ultimately a compromise. If we just plot WAR per season on the year marker and connect the dots, single seasons have no slope. If we start seasons at the previous year, or end them at the next year, it looks like players were present for seasons they weren't. I experimented with drawing the segment from April to October, but this produces very ugly stair stepping and is harder to read.

On the grid, a thin dotted line carries a player's total across seasons in which he did
not play for the franchise (another team, military service, a year lost to injury), and
his line picks up again at the start of the season he came back. On the team breakdowns,
a player's separate stints with a team share one label, and a light dashed line connects the stints.

**Z-Score Line Width:** When enabled, line thickness encodes how exceptional a
player's WAR was *relative to their position and era*. For each position and year,
we compute the mean and standard deviation of WAR among qualified players at that position
(≥60 games for fielders, ≥30 for DH/RP, ≥15 GS for SP). The positional mean is smoothed
with a 3-year rolling average to reduce year-to-year noise (a neighbouring season of a
different length, such as the 60-game 2020 season, is first scaled to the same number of
games); the standard deviation is left
unsmoothed to preserve actual within-year variance. The width represents how many standard
deviations above the mean a player's season was. Thicker lines mean more dominant seasons
compared to peers at the same position. A season with no pool of its own (a player that winds up on the DH graph based on total games played but was in the field before the DH existed) is compared with the nearest season that has one.

**Overlay Markers:** Award markers can be toggled on top of the WAR lines.
**♦ Diamonds** mark MVP awards, **▲ triangles** mark Cy Young
Awards, and **● dots** mark All-Star selections. Postseason overlays add
a vertical line at each season the franchise won at least one postseason series, styled
by the biggest one it won (WS Champs, Won Pennant, Won LDS, Won Wild Card). A
pennant from before the LCS era (pre-1969) counts even when the World Series was lost;
a club that lost its first series gets no line.

**Best in gap years:** on the team breakdowns, a thinner line in the team's
second colour marks the best player of a stretch of two or more seasons in which none of
the position's top five was playing. His name is written upright beside the line, as a
rule just above its middle; the Gap-Year Names switch hides the names and leaves the
lines.

**Everyone else:** on the team breakdowns a player outside the top five has
a faint grey line for every stay of two or more seasons. A stay of a single season is
drawn when he has another stay with the club at that position (a return), in the same
style as the rest of his line, or when it was his only season there and was worth 2 WAR
or more.

</div>

<div class="cards">
  <a href="war_explorer" class="card">
    <h3>Franchise WAR Grid Explorer</h3>
    <p>
      The 30-team grid view. See all franchises side by side, filter by position
      (C, 1B, 2B, SS, 3B, OF, SP, RP) and era (1876–present). Toggle award
      markers and postseason indicators.
    </p>
    <span class="arrow">Open Explorer →</span>
  </a>
  <a href="team_breakdown" class="card">
    <h3>Team Position Breakdown</h3>
    <p>
      Dive into a single franchise with a 9-facet view — one panel per position.
      Compare how a team has built value at each position over its history, with
      linear or log scale options for the Y axis. The log scale compresses peaks,
      but makes the low-WAR positions like relief pitcher easier to read and compare.
    </p>
    <span class="arrow">Open Breakdown →</span>
  </a>
</div>

<div class="section">

## Data Sources

WAR data from
<a href="https://www.baseball-reference.com/data/" target="_blank">Baseball Reference</a>
(daily WAR tables for batters and pitchers).
An alternate set of charts uses FanGraphs WAR (fWAR), selectable from the WAR source control on each page; note that fWAR for pitchers is FIP-based, so pitcher rankings differ noticeably from Baseball-Reference's runs-allowed-based WAR.
Position classification, awards (MVP, Cy Young, All-Star), and postseason appearance data
from the
<a href="https://cran.r-project.org/package=Lahman" target="_blank">Lahman Database</a>.
Eight All-Star selections that Lahman lacks, and the club of two All-Stars traded before
the game (Harry Walker 1947, Tom Seaver 1977), are taken from MLB's own list of All-Stars.
For seasons newer than the latest Lahman release (currently 2026), position
appearances, All-Star selections, MVP/Cy Young awards, and completed postseason series
are filled in from the
<a href="https://statsapi.mlb.com/" target="_blank">MLB Stats API</a>,
so the charts run through the most recent regular season.


</div>

<div class="section">

## Known Issues

Known issues and possible quibbles:

- Position categorization is inherently fraught. See discussion in the "How to Read / Methodology" section above.
- NL teams show a DH facet in the team breakdown. This reflects interleague play (1997–2019),
  the COVID-era universal DH (2020), and the permanent universal DH (2022–present). Pre-2022
  DH data for NL teams is sparse by nature.
- The z-score comparison pool uses year-specific position qualification (not career), with
  minimum games thresholds and a 3-year rolling average for the positional mean. Pools with
  fewer than 8 qualified players use a variance floor. Despite this, z-scores for
  historically thin positions (DH before universal DH, early relief pitching) should be
  interpreted with some caution.
- The Athletics (Sacramento from 2025) remain under the OAK code throughout.
- There's no DH filter on the 30 team page. Since many of the teams have almost no history, it's not useful. Players who are classified as DH on team pages are assigned to the fielding position where they played the most games for that team.
- I have not exhaustively checked every graph for errors. If you see something that looks off, please let me know.

</div>

<div class="section">

## Thanks to

In addition to Baseball Reference and FanGraphs, I'm grateful for
<a href="https://kieranhealy.org/" target="_blank">Kieran Healy</a>'s
excellent writing on
<a href="https://socviz.co/" target="_blank">data visualization</a>,
and to Dave Cameron and Jeff Sullivan for their seminal baseball writing in the
aughts at USS Mariner and Lookout Landing.



</div>

<div class="section">

## AI use

As mentioned above, I used AI tools extensively to create the R code behind the graphs, as well as the site itself, including GitHub Copilot, Claude, and Gemini. In general I don't use AI when writing, but previous versions of the site had AI-generated placeholder explanations, so it's likely some of those word choices and framings carried into my rewrites.

The AI has [its own changelog](https://baseball.bricekeown.net/changelog), in addition to the public git history. At any rate I am responsible for the contents, and any errors.



</div>
