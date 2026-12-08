<div class="section">

## What Is This?

I had the idea for this project in 2019 while playing around with FanGraphs'
[Cumulative WAR by Age](https://www.fangraphs.com/leaders/war-graphs?players=4772&wg=2)
charts. I was comparing charts for good Mariners at different positions across the team's
history, and thought that being able to graph them "in time" would be an interesting
storytelling visualization. There's no particular *analytical* value to these, but you
can see the peaks and troughs in a franchise's history, and there are occasional surprises
and interesting players that you'll find looking through the graphs.

I got partway into the project in 2020 before being derailed by life, as well as my own lack
of R skills. Luckily Copilot is good at R, and I finished my initial vision in a couple
weekends of work in 2026.

</div>

<div class="section">

## Reading the Charts

These visualizations chart **cumulative WAR (Wins Above Replacement)** over time
for the top players at each MLB franchise. Each line traces a player's career value as it
accumulates season by season — steeper lines mean peak performance years, flat sections mean
missed time or replacement-level play. The higher a line ends, the more total value that player
delivered to that franchise. Of course this necessarily de-emphasizes the contributions of
players who moved between teams frequently, or perhaps had one or two standout seasons.
That is by design.

**Seasons on the year axis:** each season is drawn as a rise centred on its
year, from half a year before the year's tick mark to half a year after it (the way a bar
chart centres the 2010 bar on 2010). A line therefore starts half a year before a
player's first season with the franchise, at zero (or, in a view that begins later, at the
WAR he already had), and ends half a year after his last. An award marker or postseason
line sits on the tick, in the middle of the season it belongs to.
On the grid, a thin dotted line carries a player's total across seasons in which he did
not play for the franchise (another team, military service, a year lost to injury), and
his line picks up again at the start of the season he came back. On the team breakdowns
each unbroken run of seasons is its own line with its own label.

**Z-Score Line Width:** When enabled, line thickness encodes how exceptional a
player's WAR was *relative to their position and era*. For each position and year,
we compute the mean and standard deviation of WAR among qualified players at that position
(≥60 games for fielders, ≥30 for DH/RP, ≥15 GS for SP). The positional mean is smoothed
with a 3-year rolling average to reduce year-to-year noise (a neighbouring season of a
different length, such as the 60-game 2020 season, is first scaled to the same number of
games); the standard deviation is left
unsmoothed to preserve actual within-year variance. The width represents how many standard
deviations above the mean a player's season was. Thicker lines = more dominant seasons
compared to peers at the same position. A season with no pool of its own (a team's
designated hitter in his years there before 1973, when he played the field) is compared
with the nearest season that has one.
On the team pages the widths are on one scale for the whole site: a season at a given
number of standard deviations is as wide on every club's chart. A season at or below the
average is drawn at the thinnest width, and one at +4σ or more at the widest.

**Overlay Markers:** Award markers can be toggled on top of the WAR lines.
**♦ Diamonds** mark MVP awards, **▲ triangles** mark Cy Young
Awards, and **● dots** mark All-Star selections. Postseason overlays add
a vertical line at each season the franchise won at least one postseason series, styled
by the biggest one it won (World Series, pennant/LCS, Division Series, Wild Card). A
pennant from before the LCS era (pre-1969) counts even when the World Series was lost;
a club that lost its first series gets no line. Every chart carries both overlays, and
the Awards and Postseason switches show and hide them in place: nothing reloads and
the zoom stays where it is. The legend above the chart follows the switches.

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
      (C, 1B, 2B, SS, 3B, OF, SP, RP) and era (1901–present). Toggle award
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
The Athletics (Sacramento from 2025) remain under the OAK code throughout.

</div>

<div class="section">

## Methodology and Caveats

Each visualization shows the **top 5 players** per franchise (grid view)
or per position (team breakdown). Players must have at least 2 seasons with a franchise
to qualify. When a player is traded mid-season, their WAR is allocated to each franchise
separately, and cumulative WAR is tracked independently per franchise.

Each player is assigned a primary position *for each franchise*, based on where
they played the most games for that team: Alex Rodriguez is a shortstop for the Mariners
and Rangers and a third baseman for the Yankees. (A player who never took the field for
a team, a DH or pinch-hitter there, keeps the position he played most in his career.)
Outfield positions (LF, CF, RF) are consolidated into OF.
Pitchers are classified as SP or RP based on whether games started exceed
50% of total games *for that franchise*, and a pitcher's own hitting counts
toward his line. In team breakdowns, DH is assigned per-franchise (a player counts as
a DH for a team if more than a third of his games there, DH and fielding combined,
were at DH); the grid has no DH view and keeps those players at their fielding position.
Two-way players are split by what they did: in the team breakdowns a player's batting
WAR goes on his position's panel (DH for Ohtani) and his pitching WAR on the SP/RP
panels, while the grid's All Players view adds the two together.

I'm grateful to
<a href="https://kieranhealy.org/" target="_blank">Kieran Healy</a>'s
excellent writing on
<a href="https://socviz.co/" target="_blank">data visualization</a>,
and to Dave Cameron and Jeff Sullivan for their seminal baseball writing in the
oughts at USS Mariner and Lookout Landing.

Known issues and possible quibbles:

- Position categorization is somewhat fraught — we assign each player to the position where they logged the most games for that franchise.
- NL teams show a DH facet in the team breakdown. This reflects interleague play (1997–2019),
  the COVID-era universal DH (2020), and the permanent universal DH (2022–present). Pre-2022
  DH data for NL teams is sparse by nature.
- The z-score comparison pool uses year-specific position qualification (not career), with
  minimum games thresholds and a 3-year rolling average for the positional mean. Pools with
  fewer than 8 qualified players use a variance floor. Despite this, z-scores for
  historically thin positions (DH before universal DH, early relief pitching) should be
  interpreted with some caution.
- I have not exhaustively checked every graph for errors. If you see something that looks off, please let me know.

</div>
