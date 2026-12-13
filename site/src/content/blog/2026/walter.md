---
title: What's the deal with Walter Johnson?
date: 2026-12-12
summary: WAR is Weird
crosspost: true
---

On the default franchise page, [Walter Johnson](https://baseball.bricekeown.net/war_explorer?player=johnswa01) stands alone with 168.3 bWAR. On Reddit, multiple commenters mentioned surprise at this number, since he doesn't quite sit in the echelon of players even non-baseball people know. Surprisingly, if you [toggle to fWAR](https://baseball.bricekeown.net/war_explorer?war=fg&player=1006511), the number drops to 125.9: still impressive, but now comfortably below Babe Ruth, Willie Mays, and other household names. What explains this massive difference in WAR? Even to folks familiar with the shorthand "pitching bWAR measures results and fWAR only measures walks, home runs, and strikeouts, so the explanation probably has to do with defense" the difference seems too big to be believed.

First, let's remove batting WAR from the picture. That leaves us with a pitching-only bWAR of 155.4 vs fWAR of 116.4, a still-huge difference of 39.0, 25%!

Next let's drill into one season: I picked 1913, where he had a 15.2 bWAR, 8.5 fWAR, a 44% gap. Here are the raw stats:
> 36–7, 346 innings, 48 games (36 starts), 56 runs allowed (44 earned), ERA 1.14, 243 strikeouts, 38 walks, 9 hit batters, 9 home runs allowed.

I'll walk through the calculations in some detail, but if you want to jump to the conclusion feel free.

## Baseball-Reference
B-R starts by calculating how many runs a league-average pitcher would have allowed in his place over the same number of innings, in neutral parks. Then they subtract the runs saved by the Senators' above-average defense (estimated by season-level counting stats in this era, which is clearly much less accurate than recent data). They get:
> 145.9 runs allowed for a league-average pitcher with the same defense − 56 actual runs allowed = 89.9 runs allowed better than average.

There are then some minor league-wide corrections, and the Pythagorean expectation for wins with his opponents' runs per game when he pitched, after his runs saved (2.05/game) vs the average runs allowed (3.94/game) is calculated; after some leverage corrections for relief innings we get to 11.7 wins above *average*.

bWAR is wins above average + the gap between average and replacement. Replacement performance is defined by convention, and this gap is multiplied by IP; more innings pitched leads to more WAR just from being an average pitcher instead of a replacement pitcher. Walter gets 3.5 wins here.

So pitching bWAR is 11.7 + 3.5 = 15.2.

## FanGraphs

FanGraphs starts by calculating Fielding Independent Pitching, an ERA-scaled measure based only on strikeouts, walks, hit batters and home runs; his FIP is 1.83. FIP is based on *earned* runs, so FG then adds *league average* unearned runs to this rate, getting a FIPR9 of 2.83.

After a park adjustment, FanGraphs subtracts Walter's FIPR9 from the league average, getting to 1.13 runs allowed per 9 IP better than average, or 43 runs over his 346 IP. There's no defensive adjustment, because defense was already taken out at the FIP calculation.

FanGraphs then calculates how those additional runs saved contribute to wins above average, arriving at 4.8 WAA after some other corrections. Their estimate of the gap between average and replacement is very close to B-R, at 3.7 wins.

Thus pitching fWAR is 4.8 + 3.7 = 8.5. 

## Discussion

There are two contributors to the gap between fWAR and bWAR for Walter.

- His apparent ability to suppress unearned runs. bWAR is based on his actual total runs allowed, 1,902 for his career, with 478 unearned runs. fWAR adds league-average unearned runs adjusted for innings pitched instead: 620 unearned runs. This difference gives him about 18 more career bWAR than fWAR. Walter had above average strikeout rates (5.3 vs 3.5 league average, per 9 innings), which leads to more stranded runners and fewer runners on the basepaths. While FanGraphs gives him credit for strikeouts in the FIP calculation, using league average unearned runs ignores this skill.

- His career ERA (2.17) beating his FIP (2.43). This contributes the other 21 WAR of the difference, even adjusting for defense as best we can. Of course it's possible the Senators' defense was much better than we can infer from season-level stats, and the team ran unlucky with their other pitchers. Otherwise, this is an incredible streak of luck, or skill at inducing weak contact or stranding runners. 

The other factor is the incredible longevity of his career. When you pitch 5,914 innings, small differences in WAR methodology add up to a gap that exceeds the career WAR totals of about 1/6 of the Hall of Fame.

There's no right answer to which number is correct, but for this era and after looking at Walter's numbers, if I had to pick one I think I'd take B-R.





