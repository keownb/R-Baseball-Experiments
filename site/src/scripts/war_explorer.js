
    // The Grid Explorer's own part; the chart viewer it stands on is chart_viewer.js.
    const eraInfo = {
      '1876': 'National League founded (1876). Eight of today\'s franchises go back before 1901; each starts in its first season.',
      '1901': 'Modern era begins (1901): the American League joins the National. Franchises are shown under their current names.',
      '1961': 'First expansion (1961): Angels and new Senators (→ Rangers) join. Astros & Mets follow in 1962.',
      '1969': 'Divisional play begins (1969): Padres, Expos (→ Nationals), Pilots (→ Brewers), Royals join.',
      '1977': 'AL expansion (1977): Mariners and Blue Jays join, completing the 14-team AL.',
      '1993': 'NL expansion (1993): Rockies and Marlins join, bringing MLB to 28 teams.',
      '1998': 'Final expansion (1998): Diamondbacks and Devil Rays complete the current 30-team format.'
    };

    const positionSelect = document.getElementById('position');
    const eraSelect = document.getElementById('era');
    const warSelect = document.getElementById('war-source');
    const awardsCheck = document.getElementById('awards');
    const postseasonCheck = document.getElementById('postseason');
    const labelsCheck = document.getElementById('labels');
    const plotHolder = document.getElementById('plot-holder');
    const eraInfoDiv = document.getElementById('era-info');

    // --- URL state: this page's own settings, read on load (the viewer reads the shared ones) ---
    const urlParams = new URLSearchParams(window.location.search);
    if ([...positionSelect.options].some(o => o.value === urlParams.get('pos'))) positionSelect.value = urlParams.get('pos');
    if ([...eraSelect.options].some(o => o.value === urlParams.get('era'))) eraSelect.value = urlParams.get('era');
    // The team page's gap-year names have no switch here. A visitor who came from there with
    // them off gets the setting handed back on every link to the team page.
    const gapNamesOff = urlParams.get('names') === '0';

    const viewer = ChartViewer({
      chartLabel: 'Cumulative WAR by franchise',
      touchHint: 'Drag to pan · pinch to zoom · Tap a team to see its breakdown',
      overlayBoxes: [awardsCheck, postseasonCheck, labelsCheck],
      panelLabel: t => GRID_NAMES[t] || t,     // a player's panel is a club: its name
      searchPerPanel: true,
      otherOptions
    });
    // (panzoom is the page's zoom object under that name, as it always was)
    const { panzoom, imageWrapper, playerHover } = viewer;

    // What a link to the team page carries: the club if one was clicked, the WAR source and
    // the overlay checkboxes, each only when it is not the team page's default.
    function teamPageQuery(team) {
      const params = new URLSearchParams();
      if (team) params.set('team', team);
      if (warSelect.value === 'fg') params.set('war', 'fg');
      if (awardsCheck.checked) params.set('awards', '1');
      if (postseasonCheck.checked) params.set('postseason', '1');
      if (gapNamesOff) params.set('names', '0');
      if (!labelsCheck.checked) params.set('labels', '0');
      return params.toString();
    }
    let shownView = null;                       // position and era of the chart last asked for
    function updatePlot() {
      const position = positionSelect.value;
      const era = eraSelect.value;
      const sameView = `${position}_${era}` === shownView, firstChart = shownView === null;
      const war = warSelect.value;
      const showAwards = awardsCheck.checked;
      const showPostseason = postseasonCheck.checked;

      // One file per position and era: {pos}_{era}.svg
      const plotDir = war === 'fg' ? 'plots_fg' : 'plots';
      viewer.loadPlot(`${plotDir}/${position}_${era}.svg?v=__BUILD_STAMP__`, `${position}_${era}` === shownView);
      shownView = `${position}_${era}`;
      plotHolder.classList.toggle('hide-awards', !showAwards);
      plotHolder.classList.toggle('hide-postseason', !showPostseason);
      plotHolder.classList.toggle('hide-labels', !labelsCheck.checked);
      viewer.layoutLegends();

      // Update era info
      eraInfoDiv.textContent = eraInfo[era];
      // The 1876 view with the postseason lines on: a line over the chart says they are crowded
      document.getElementById('era-warning').hidden = !(era === '1876' && showPostseason);

      // Update URL without adding history entry
      const params = new URLSearchParams();
      if (position !== 'all') params.set('pos', position);
      if (era !== '1901') params.set('era', era);
      if (war === 'fg') params.set('war', 'fg');
      if (showAwards) params.set('awards', '1');
      if (showPostseason) params.set('postseason', '1');
      if (!labelsCheck.checked) params.set('labels', '0');
      viewer.playerParamInto(params, sameView, firstChart);
      const qs = params.toString();
      history.replaceState(null, '', qs ? `?${qs}` : window.location.pathname);

      // The nav link to the team breakdown carries what the two pages share: the WAR source and
      // the overlay checkboxes, as a click on a club does (teamPageQuery).
      const sharedQs = teamPageQuery(null);
      document.getElementById('nav-breakdown').href = sharedQs ? `team_breakdown?${sharedQs}` : 'team_breakdown';
    }

    positionSelect.addEventListener('change', updatePlot);
    eraSelect.addEventListener('change', updatePlot);
    warSelect.addEventListener('change', updatePlot);
    awardsCheck.addEventListener('change', updatePlot);
    postseasonCheck.addEventListener('change', updatePlot);
    labelsCheck.addEventListener('change', updatePlot);

    // --- Click-to-navigate: grid image → team breakdown ---
    // 5 cols × 6 rows, teams ordered by division (alphabetical within)
    const GRID_TEAMS = [
      ['HOU','LAA','OAK','SEA','TEX'],  // AL West
      ['CHW','CLE','DET','KCR','MIN'],  // AL Central
      ['BAL','BOS','NYY','TBR','TOR'],  // AL East
      ['ARI','COL','LAD','SDP','SFG'],  // NL West
      ['CHC','CIN','MIL','PIT','STL'],  // NL Central
      ['ATL','MIA','NYM','PHI','WSN'],  // NL East
    ];
    const GRID_NAMES = {
      HOU:'Houston Astros', LAA:'Los Angeles Angels', OAK:'Athletics',
      SEA:'Seattle Mariners', TEX:'Texas Rangers', CHW:'Chicago White Sox',
      CLE:'Cleveland Guardians', DET:'Detroit Tigers', KCR:'Kansas City Royals',
      MIN:'Minnesota Twins', BAL:'Baltimore Orioles', BOS:'Boston Red Sox',
      NYY:'New York Yankees', TBR:'Tampa Bay Rays', TOR:'Toronto Blue Jays',
      ARI:'Arizona Diamondbacks', COL:'Colorado Rockies', LAD:'Los Angeles Dodgers',
      SDP:'San Diego Padres', SFG:'San Francisco Giants', CHC:'Chicago Cubs',
      CIN:'Cincinnati Reds', MIL:'Milwaukee Brewers', PIT:'Pittsburgh Pirates',
      STL:'St. Louis Cardinals', ATL:'Atlanta Braves', MIA:'Miami Marlins',
      NYM:'New York Mets', PHI:'Philadelphia Phillies', WSN:'Washington Nationals'
    };
    // Grid bounding box as fractions of the chart (measured from rendered plots). The
    // legend row above the panels is always there: every chart carries both overlays.
    const GRID = { left: 0.0155, right: 1.0, top: 0.0446, bottom: 0.991, cols: 5, rows: 6 };

    const teamTooltip = document.getElementById('team-tooltip');

    function getGridTeam(e) {
      // Convert page coords to chart-fraction coords, from the chart's box as drawn:
      // panzoom scales around the container's centre, so the pan offset alone does
      // not locate the chart once it is zoomed
      const chart = plotHolder.querySelector('svg');
      if (!chart) return null;
      const rect = chart.getBoundingClientRect();
      if (!rect.width || !rect.height) return null;
      const fx = (e.clientX - rect.left) / rect.width;
      const fy = (e.clientY - rect.top) / rect.height;
      // Map to grid cell
      if (fx < GRID.left || fx > GRID.right || fy < GRID.top || fy > GRID.bottom) return null;
      const col = Math.floor((fx - GRID.left) / (GRID.right - GRID.left) * GRID.cols);
      const row = Math.floor((fy - GRID.top) / (GRID.bottom - GRID.top) * GRID.rows);
      if (row < 0 || row >= GRID.rows || col < 0 || col >= GRID.cols) return null;
      return GRID_TEAMS[row][col];
    }

    // Tell a click from a pan by how far the pointer travels between press and release.
    // (Panzoom's change events carry no distance, so measuring it from them counted every
    // drag as a click: releasing the mouse over a team after panning opened its page.)
    // Listening on the way down, because Panzoom stops the press from bubbling up.
    let pressAt = null;
    let travelled = 0;
    imageWrapper.addEventListener('pointerdown', (e) => {
      pressAt = { x: e.clientX, y: e.clientY };
      travelled = 0;
    }, true);
    imageWrapper.addEventListener('pointermove', (e) => {
      if (pressAt) travelled = Math.max(travelled, Math.hypot(e.clientX - pressAt.x, e.clientY - pressAt.y));
    }, true);

    imageWrapper.addEventListener('click', (e) => {
      // Only navigate if user didn't drag (pan)
      const dragged = travelled > 5;
      pressAt = null;
      travelled = 0;
      if (dragged) return;
      const team = getGridTeam(e);
      if (!team) return;
      window.location.href = `team_breakdown?${teamPageQuery(team)}`;
    });

    imageWrapper.addEventListener('mousemove', (e) => {
      // a player's line or name under the pointer (or his tooltip): his tooltip, not the team's
      if (playerHover.active || playerHover.overTip) { teamTooltip.style.display = 'none'; return; }
      const team = getGridTeam(e);
      if (team) {
        teamTooltip.textContent = GRID_NAMES[team];
        teamTooltip.style.display = 'block';
        const wrapperRect = imageWrapper.getBoundingClientRect();
        let tipLeft = e.clientX - wrapperRect.left + 12;
        let tipTop = e.clientY - wrapperRect.top - 30;
        // Keep tooltip within the wrapper bounds
        const tipW = teamTooltip.offsetWidth;
        if (tipLeft + tipW > imageWrapper.clientWidth) tipLeft = e.clientX - wrapperRect.left - tipW - 8;
        if (tipTop < 0) tipTop = e.clientY - wrapperRect.top + 16;
        teamTooltip.style.left = tipLeft + 'px';
        teamTooltip.style.top = tipTop + 'px';
        imageWrapper.style.cursor = 'pointer';
      } else {
        teamTooltip.style.display = 'none';
        imageWrapper.style.cursor = 'grab';
      }
    });

    imageWrapper.addEventListener('mouseleave', () => {
      teamTooltip.style.display = 'none';
    });

    // "On other charts" (other_charts.js): every player the index has with a chart this view does
    // not show him on: his club pages and his Bottom 5 chart, and, for a
    // player not on this view at all, his grid view (in this era if he is on it there)
    function otherOptions() {
      const here = new Map();                   // player -> the clubs he has a line for on this view
      const players = viewer.players();
      viewer.searchEntries().forEach(e => { if (!here.has(e.pk)) here.set(e.pk, new Set()); here.get(e.pk).add(players[e.row].panel); });
      const hide = () => false;                 // a club's team page is another chart, also for a player with a line in that club's panel here
      const shared = () => new URLSearchParams(teamPageQuery(null));
      return {
        era: eraSelect.value, hide,
        withGrid: p => !here.has(p.id),
        skip: p => here.has(p.id) && !p.clubs.length && !p.bot.length,
        more: p => OtherCharts.bottom5Link(p, c => GRID_NAMES[c] || c),
        teamName: c => GRID_NAMES[c] || c,
        teamHref: (c, id) => { const q = new URLSearchParams(teamPageQuery(c)); q.set('player', id); return 'team_breakdown?' + q; },
        gridHref: (pos, era, id) => {
          const q = shared();
          if (pos !== 'all') q.set('pos', pos);
          if (era !== '1901') q.set('era', era);
          q.set('player', id);
          return 'war_explorer?' + q;
        }
      };
    }

    updatePlot();
