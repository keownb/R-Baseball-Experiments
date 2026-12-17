
    // The Team Breakdown's own part; the chart viewer it stands on is chart_viewer.js.
    const teamNames = {
      BAL: 'Baltimore Orioles', BOS: 'Boston Red Sox', NYY: 'New York Yankees',
      TBR: 'Tampa Bay Rays', TOR: 'Toronto Blue Jays', CHW: 'Chicago White Sox',
      CLE: 'Cleveland Guardians', DET: 'Detroit Tigers', KCR: 'Kansas City Royals',
      MIN: 'Minnesota Twins', HOU: 'Houston Astros', LAA: 'Los Angeles Angels',
      OAK: 'Athletics', SEA: 'Seattle Mariners', TEX: 'Texas Rangers',
      ATL: 'Atlanta Braves', MIA: 'Miami Marlins', NYM: 'New York Mets',
      PHI: 'Philadelphia Phillies', WSN: 'Washington Nationals', CHC: 'Chicago Cubs',
      CIN: 'Cincinnati Reds', MIL: 'Milwaukee Brewers', PIT: 'Pittsburgh Pirates',
      STL: 'St. Louis Cardinals', ARI: 'Arizona Diamondbacks', COL: 'Colorado Rockies',
      LAD: 'Los Angeles Dodgers', SDP: 'San Diego Padres', SFG: 'San Francisco Giants'
    };

    // The clubs that moved to the city they play in now, and their first season there: each
    // has a second set of charts that counts only the seasons since ({TEAM}_{scale}_{width}_current.svg;
    // the same six as CURRENT_CLUB_SINCE in pipeline_jobs.R, the build's output check compares).
    const currentEra = {
      BAL: { city: 'Baltimore', since: 1954 },
      MIN: { city: 'Minnesota', since: 1961 },
      ATL: { city: 'Atlanta', since: 1966 },
      WSN: { city: 'Washington', since: 2005 },
      LAD: { city: 'Los Angeles', since: 1958 },
      SFG: { city: 'San Francisco', since: 1958 }
    };
    // The switch's words, here and nowhere else (the label beside the checkbox and its tooltip)
    const currentLabelText = e => `${e.city} era only (${e.since}–)`;
    const currentTitleText = e => `Count only the seasons since the club moved to ${e.city} in ${e.since}. Everything starts from zero in ${e.since}.`;

    const teamSelect = document.getElementById('team');
    const scaleSelect = document.getElementById('scale');
    const widthSelect = document.getElementById('line-width');
    const warSelect = document.getElementById('war-source');
    const awardsCheck = document.getElementById('awards');
    const postseasonCheck = document.getElementById('postseason');
    const namesCheck = document.getElementById('names');
    const labelsCheck = document.getElementById('labels');
    const currentCheck = document.getElementById('current');
    const currentGroup = document.getElementById('current-group'), currentLabel = document.getElementById('current-label');
    const plotHolder = document.getElementById('plot-holder');

    // --- URL state: this page's own settings, read on load (the viewer reads the shared ones) ---
    const urlParams = new URLSearchParams(window.location.search);
    if (urlParams.has('team') && teamNames[urlParams.get('team')]) teamSelect.value = urlParams.get('team');
    if (['linear', 'log'].includes(urlParams.get('scale'))) scaleSelect.value = urlParams.get('scale');
    if (['const', 'zscore'].includes(urlParams.get('width'))) widthSelect.value = urlParams.get('width');
    if (urlParams.has('names')) namesCheck.checked = urlParams.get('names') !== '0';
    // current=1: the current club only. It counts for a club that has the switch, and is dropped for any other
    currentCheck.checked = urlParams.get('current') === '1' && !!currentEra[teamSelect.value];
    // view=<zoom>_<x>_<y>[_<top>]: the view a copied link asks for (Copy link, below). It is
    // gone to once, when the link's chart has been drawn; the address itself does not keep it.
    let wantView = parseView(urlParams.get('view'));

    const viewer = ChartViewer({
      chartLabel: 'Team breakdown chart',
      touchHint: 'Drag to pan · pinch to zoom',
      overlayBoxes: [awardsCheck, postseasonCheck, namesCheck, labelsCheck],
      panelLabel: p => p,                      // a player's panel is his position
      searchPerPanel: false,
      otherOptions,
      shareUrl,
      onChartShown: wantedViewSoon,            // a link's view, after the chart's own start
      onPlayers: buildPills,
      linkNamesView: () => !!wantView,         // such a link's player is held in its view, not gone to
      onLinkDropped: () => { wantView = null; }
    });
    const { panzoom, imageWrapper, panzoomContainer, legendPin, playerHover, afterFrames, clientBox, panelBox, seenFrame, pinBarHeight } = viewer;

    let shownTeam = null;                       // the team of the chart last asked for
    let shownCurrent = false;                   // ...and whether it was its current-club chart
    function updatePlot() {
      const team = teamSelect.value;
      const sameTeam = team === shownTeam, firstChart = shownTeam === null;
      // The current-club switch: shown for the six clubs that moved, with that club's city and
      // year. Its tick is kept while it is hidden, so it holds from one such club to the next;
      // a club without the switch shows its one chart and its address does not carry the tick.
      const era = currentEra[team];
      currentGroup.hidden = !era;
      if (era) { currentLabel.textContent = currentLabelText(era); currentLabel.title = currentTitleText(era); }
      const current = !!era && currentCheck.checked;
      const scale = scaleSelect.value;
      const width = widthSelect.value;
      const war = warSelect.value;
      const showAwards = awardsCheck.checked;
      const showPostseason = postseasonCheck.checked;
      const showNames = namesCheck.checked;

      // One file per team, scale and line width: {TEAM}_{scale}_{width}.svg, and for the current
      // club only {TEAM}_{scale}_{width}_current.svg. The view is kept within one of the two
      // (the years stand elsewhere in the other).
      const plotDir = war === 'fg' ? 'team_breakdowns_fg' : 'team_breakdowns';
      const keepView = team === shownTeam && current === shownCurrent;
      if (current) viewer.loadPlot(`${plotDir}/${team}_${scale}_${width}_current.svg?v=__BUILD_STAMP__`, keepView);
      else viewer.loadPlot(`${plotDir}/${team}_${scale}_${width}.svg?v=__BUILD_STAMP__`, keepView);
      shownTeam = team; shownCurrent = current;
      plotHolder.classList.toggle('hide-awards', !showAwards);
      plotHolder.classList.toggle('hide-postseason', !showPostseason);
      plotHolder.classList.toggle('hide-names', !showNames);
      plotHolder.classList.toggle('hide-labels', !labelsCheck.checked);
      viewer.layoutLegends();

      // Update URL without adding history entry
      const params = new URLSearchParams();
      params.set('team', team);
      if (scale !== 'linear') params.set('scale', scale);
      if (width !== 'const') params.set('width', width);
      if (war === 'fg') params.set('war', 'fg');
      if (current) params.set('current', '1');
      if (showAwards) params.set('awards', '1');
      if (showPostseason) params.set('postseason', '1');
      if (!showNames) params.set('names', '0');
      if (!labelsCheck.checked) params.set('labels', '0');
      viewer.playerParamInto(params, sameTeam, firstChart);
      const qs = params.toString();
      history.replaceState(null, '', qs ? `?${qs}` : window.location.pathname);

      // The nav link to the grid explorer carries what the two pages share: the WAR source and
      // the overlay checkboxes (as a click on a club in the grid does on the way here). The
      // gap-year names have no switch there; the explorer hands the setting back on its own links.
      const shared = new URLSearchParams();
      if (war === 'fg') shared.set('war', 'fg');
      if (showAwards) shared.set('awards', '1');
      if (showPostseason) shared.set('postseason', '1');
      if (!showNames) shared.set('names', '0');
      if (!labelsCheck.checked) shared.set('labels', '0');
      const sharedQs = shared.toString();
      document.getElementById('nav-explorer').href = sharedQs ? `war_explorer?${sharedQs}` : 'war_explorer';
    }

    teamSelect.addEventListener('change', updatePlot);
    scaleSelect.addEventListener('change', updatePlot);
    widthSelect.addEventListener('change', updatePlot);
    warSelect.addEventListener('change', updatePlot);
    awardsCheck.addEventListener('change', updatePlot);
    postseasonCheck.addEventListener('change', updatePlot);
    namesCheck.addEventListener('change', updatePlot);
    labelsCheck.addEventListener('change', updatePlot);
    currentCheck.addEventListener('change', updatePlot);

    // --- Copy link: the address, with the view added ---
    // The address says which chart is on show and how (updatePlot; the viewer's syncPlayerParam). The link
    // that is copied adds where the reader is looking, as view=<zoom>_<x>_<y>[_<top>]: the
    // zoom; the point of the chart, as parts of its width and of its height, that stands in
    // the middle of what the window shows of the frame; and, when the page is scrolled, where
    // the frame's top stands in the window (px). Nothing is added while the chart stands as it
    // started and the page is at its top. A link with a view goes there once, when its chart
    // has been drawn (wantedViewSoon); in a window of another size the same point of the chart
    // is in the middle at the same zoom. The address itself never carries the view.
    function frameMiddle() {
      const f = imageWrapper.getBoundingClientRect();
      const top = Math.max(f.top, 0), bottom = Math.min(f.bottom, window.innerHeight);
      return { x: f.left + f.width / 2, y: bottom > top ? (top + bottom) / 2 : f.top + f.height / 2, frame: f };
    }
    function viewParam() {
      const chart = plotHolder.querySelector('svg, img');
      if (!chart || typeof panzoom.zoom !== 'function') return null;       // no chart on show, or no zoom
      const r = chart.getBoundingClientRect(), m = frameMiddle(), f = m.frame;
      if (!(r.width > 0 && r.height > 0)) return null;
      const scrolled = window.scrollY > 0.5;
      const asStarted = Math.abs(r.left - f.left - imageWrapper.clientLeft) < 1 && Math.abs(r.top - f.top - imageWrapper.clientTop) < 1 &&
                        Math.abs(r.width - imageWrapper.clientWidth) < 1;
      if (asStarted && !scrolled) return null;
      const num = (v, digits) => String(+v.toFixed(digits));
      return [num(panzoom.getScale(), 5), num((m.x - r.left) / r.width, 5), num((m.y - r.top) / r.height, 5)]
        .concat(scrolled ? [num(f.top, 1)] : []).join('_');
    }
    function parseView(text) {
      const a = text ? text.split('_').map(Number) : [];
      if ((a.length !== 3 && a.length !== 4) || !a.every(Number.isFinite) || !(a[0] > 0)) return null;
      const part = v => Math.min(1, Math.max(0, v));
      return { zoom: a[0], x: part(a[1]), y: part(a[2]), top: a.length === 4 ? a[3] : null };
    }
    // the zoom first, and the page's scroll; once that is drawn, the chart is moved so that
    // the link's point stands in the middle of what the window shows of the frame
    function applyView(v) {
      const chart = plotHolder.querySelector('svg, img');
      if (!chart || typeof panzoom.zoom !== 'function') return;
      panzoom.zoom(v.zoom, { animate: false });
      if (v.top !== null) window.scrollTo({ top: window.scrollY + imageWrapper.getBoundingClientRect().top - v.top, behavior: 'instant' });
      afterFrames(2, () => {
        const r = chart.getBoundingClientRect(), m = frameMiddle(), s = panzoom.getScale(), p = panzoom.getPan();
        panzoom.pan(p.x + (m.x - r.left - v.x * r.width) / s, p.y + (m.y - r.top - v.y * r.height) / s, { animate: false });
      });
    }
    // the first chart of a link that names a view: after the chart's own start (resetZoom) has been drawn
    function wantedViewSoon() {
      const v = wantView;
      wantView = null;
      if (v) afterFrames(3, () => applyView(v));
    }

    // what Copy link copies: the address, with the view
    function shareUrl(url) {
      const view = viewParam();
      if (!view) return url;
      const link = new URL(url);
      link.searchParams.set('view', view);
      return link.toString();
    }

    // "On other charts" (other_charts.js): every player the index has on another club's page, with
    // those clubs, his Bottom 5 chart and his grid view; and a player who is on a Bottom 5 chart only
    function otherOptions() {
      const team = teamSelect.value;
      const shared = () => {
        const q = new URLSearchParams();
        if (warSelect.value === 'fg') q.set('war', 'fg');
        if (awardsCheck.checked) q.set('awards', '1');
        if (postseasonCheck.checked) q.set('postseason', '1');
        if (!namesCheck.checked) q.set('names', '0');
        if (!labelsCheck.checked) q.set('labels', '0');
        return q;
      };
      return {
        era: '1901', hide: (p, c) => c === team, withGrid: () => true,
        skip: p => !p.clubs.some(c => c !== team) && !(p.b5.length && !p.clubs.includes(team)),
        more: p => OtherCharts.bottom5Link(p, c => teamNames[c] || c),
        teamName: c => teamNames[c] || c,
        teamHref: (c, id) => {
          const q = new URLSearchParams(window.location.search);
          q.set('team', c); q.delete('panel'); q.delete('view'); q.delete('current'); q.set('player', id);   // another club's page opens on its whole history
          return 'team_breakdown?' + q;
        },
        gridHref: (pos, era, id) => {
          const q = shared();
          if (pos !== 'all') q.set('pos', pos);
          if (era !== '1901') q.set('era', era);
          q.set('player', id);
          return 'war_explorer?' + q;
        }
      };
    }

    // --- Position pills ---
    // One pill per panel of the chart on show, in the chart's order, in the chart bar over the
    // frame, beside Find a player; the bar sticks to the top of the window (under the pinned
    // legend when that is shown: the viewer's updateLegendPin). A click pans the chart so that the panel's title is just under the
    // bar; the pill of the panel at the top of what is seen is marked. Near the chart's foot
    // the chart cannot be panned far enough for the last panels to reach the top: there the
    // pill clicked stays marked until the chart or the page is moved again (pillAt: where
    // the chart and the page stood once the click's own move was done).
    const pillsEl = document.getElementById('pos-pills'), chartBar = document.getElementById('chart-bar');
    const PANEL_HEAD = 24;                 // chart points from a panel's plot area up to the top of its title
    let pillPanels = [], pillPick = null, pillAt = null, pillFrame = 0;
    const viewKey = () => { const p = panzoom.getPan(); return `${Math.round(p.x)}|${Math.round(p.y)}|${panzoom.getScale().toFixed(3)}|${Math.round(window.scrollY)}`; };
    function buildPills() {
      pillPanels = []; pillPick = null;
      if (playerHover.svg) {
        const players = viewer.players(), rowLines = viewer.rowLines();
        for (const name of viewer.panels()) {
          const row = players.findIndex((p, r) => p.panel === name && rowLines.has(r));
          const b = row < 0 ? null : panelBox(rowLines.get(row)[0].parentNode);
          if (b) pillPanels.push({ name, box: b, head: { x: b.x, y: b.y - PANEL_HEAD, w: b.w, h: PANEL_HEAD } });
        }
      }
      pillsEl.replaceChildren(...pillPanels.map(panel => {
        const btn = document.createElement('button');
        btn.type = 'button'; btn.className = 'pill'; btn.textContent = panel.name; btn.dataset.panel = panel.name;
        btn.title = `Jump to the ${panel.name} panel`;
        btn.addEventListener('click', () => jumpToPanel(panel));
        return btn;
      }));
      pillsEl.hidden = !pillPanels.length;
      markPillSoon();
    }
    function jumpToPanel(panel) {
      const seen = seenFrame();
      const s = panzoom.getScale(), p = panzoom.getPan();
      // the first panel: the chart's own top (its title and legend row) comes with it
      const up = panel === pillPanels[0] ? imageWrapper.getBoundingClientRect().top - playerHover.svg.getBoundingClientRect().top
                                         : seen.top - clientBox(panel.head).top;
      panzoom.pan(p.x, p.y + up / s, { animate: false });
      pillPick = panel.name; pillAt = null;         // null: on its way
      // a panel near the chart's foot cannot reach the bar; if its foot is still below the
      // window, the page is scrolled for the rest (never past the bar)
      afterFrames(2, () => {
        const head = clientBox(panel.head), foot = clientBox(panel.box);
        const below = foot.top + foot.height + 8 - window.innerHeight;
        const room = head.top - (legendPin.offsetHeight + chartBar.offsetHeight + 4);
        if (below > 0 && room > 0) window.scrollBy({ top: Math.min(below, room), behavior: 'instant' });
        pillAt = viewKey();
        markPillSoon();
      });
    }
    function markPill() {
      let current = null;
      if (pillPick && (pillAt === null || pillAt === viewKey())) current = pillPick;
      else if (pillPanels.length) {
        pillPick = null;
        const f = imageWrapper.getBoundingClientRect(), line = Math.max(f.top, 0) + pinBarHeight() + 4 + 12;
        current = pillPanels[0].name;
        for (const panel of pillPanels) if (clientBox(panel.head).top <= line) current = panel.name;
      }
      for (const btn of pillsEl.children) {
        if (btn.dataset.panel === current) btn.setAttribute('aria-current', 'true'); else btn.removeAttribute('aria-current');
      }
    }
    function markPillSoon() {
      if (pillFrame) return;
      pillFrame = requestAnimationFrame(() => { pillFrame = 0; afterFrames(1, markPill); });
    }
    window.addEventListener('scroll', markPillSoon, { passive: true });
    window.addEventListener('resize', markPillSoon);
    panzoomContainer.addEventListener('panzoomchange', markPillSoon);

    // --- Previous, next and random team ---
    // The menu's own order, wrapping at its ends; the other settings and the address follow
    // as with a choice from the menu (updatePlot).
    function stepTeam(by) {
      const n = teamSelect.options.length;
      teamSelect.selectedIndex = (teamSelect.selectedIndex + by + n) % n;
      updatePlot();
    }
    document.getElementById('team-prev').addEventListener('click', () => stepTeam(-1));
    document.getElementById('team-next').addEventListener('click', () => stepTeam(1));
    document.getElementById('team-random').addEventListener('click', () => stepTeam(1 + Math.floor(Math.random() * (teamSelect.options.length - 1))));

    updatePlot();
  
