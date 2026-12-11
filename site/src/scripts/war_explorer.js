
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
    const imageWrapper = document.getElementById('image-wrapper');
    const panzoomContainer = document.getElementById('panzoom-container');
    const resetBtn = document.getElementById('reset-zoom');

    // Zoom and pan come from the Panzoom script, which is served with the site (vendor/).
    // If it did not arrive the chart is still shown, just without zoom.
    const panzoom = typeof Panzoom === 'function'
      ? Panzoom(panzoomContainer, { maxScale: 5, minScale: 0.5, contain: 'outside' })
      : { reset() {}, zoomWithWheel() {}, pan() {}, getPan() { return { x: 0, y: 0 }; }, getScale() { return 1; } };
    // The wheel over the chart pans it (zooms it with Ctrl or Cmd). When a mostly vertical
    // move cannot pan the chart any further that way (it is at its top or bottom edge), the
    // move is left to the page, which scrolls: decided for each wheel event from the pan
    // before and after it, so the hand-over has no threshold to get stuck at.
    imageWrapper.addEventListener('wheel', (e) => {
      if (e.ctrlKey || e.metaKey) {
        e.preventDefault();
        panzoom.zoomWithWheel(e);
        return;
      }
      const before = panzoom.getPan();
      panzoom.pan(before.x - e.deltaX, before.y - e.deltaY, { animate: false });
      const after = panzoom.getPan();
      const vertical = e.deltaY !== 0 && Math.abs(e.deltaY) >= Math.abs(e.deltaX);
      if (vertical && Math.abs(after.y - before.y) < 0.01) return;      // the page takes it
      e.preventDefault();
    }, { passive: false });
    // The mirror of that: the wheel over the page, outside the chart, scrolls the page; when
    // the page cannot scroll any further that way (it is at its top or bottom, or does not
    // scroll at all), the move pans the chart, if the chart can still pan that way. Never
    // with Ctrl or Cmd, and never over something that scrolls by itself (a list, a menu).
    function scrollsByItself(el) {
      for (let n = el; n && n.nodeType === 1 && n !== document.body && n !== document.documentElement; n = n.parentElement) {
        if (n.tagName === 'SELECT' || n.tagName === 'TEXTAREA') return true;
        const oy = getComputedStyle(n).overflowY;
        if ((oy === 'auto' || oy === 'scroll') && n.scrollHeight > n.clientHeight + 1) return true;
      }
      return false;
    }
    window.addEventListener('wheel', (e) => {
      if (e.ctrlKey || e.metaKey || e.defaultPrevented) return;
      if (!(e.target instanceof Element) || imageWrapper.contains(e.target)) return;
      if (e.deltaY === 0 || Math.abs(e.deltaY) < Math.abs(e.deltaX)) return;
      if (scrollsByItself(e.target)) return;
      const page = document.scrollingElement || document.documentElement;
      const atTop = page.scrollTop <= 0;
      const atBottom = page.scrollTop + page.clientHeight >= page.scrollHeight - 1;
      if (e.deltaY < 0 ? !atTop : !atBottom) return;                    // the page still scrolls
      const pan = panzoom.getPan();
      panzoom.pan(pan.x, pan.y - e.deltaY, { animate: false });         // clamped at the chart's edge
    }, { passive: true });
    resetBtn.addEventListener('click', resetZoom);

    function resetZoom() {
      panzoom.reset({ animate: false });
      // With contain: 'outside' the start scale can be above 1 (a phone's frame is taller than
      // the chart at its width). reset() works out how far the chart may be moved from its size
      // at the old scale, so the chart lands off the frame's top-left corner. Once the new scale
      // is drawn, put the corner back (nothing to do at scale 1, as on a desktop window).
      requestAnimationFrame(() => {
        const scale = panzoom.getScale();
        if (!(scale > 1.0001)) return;
        panzoom.pan((scale - 1) * panzoomContainer.offsetWidth / 2, (scale - 1) * panzoomContainer.offsetHeight / 2, { animate: false });
      });
    }

    // On a touch screen the hint should not talk about a mouse wheel
    if (window.matchMedia('(hover: none) and (pointer: coarse)').matches) {
      document.querySelector('.zoom-hint').textContent = 'Drag to pan · pinch to zoom · Tap a team to see its breakdown';
    }

    // --- URL state: read params on load ---
    const urlParams = new URLSearchParams(window.location.search);
    if ([...positionSelect.options].some(o => o.value === urlParams.get('pos'))) positionSelect.value = urlParams.get('pos');
    if ([...eraSelect.options].some(o => o.value === urlParams.get('era'))) eraSelect.value = urlParams.get('era');
    if (urlParams.get('war') === 'fg') warSelect.value = 'fg';
    if (urlParams.has('awards')) awardsCheck.checked = urlParams.get('awards') === '1';
    if (urlParams.has('postseason')) postseasonCheck.checked = urlParams.get('postseason') === '1';
    if (urlParams.has('labels')) labelsCheck.checked = urlParams.get('labels') !== '0';
    // The team page's gap-year names have no switch here. A visitor who came from there with
    // them off gets the setting handed back on every link to the team page.
    const gapNamesOff = urlParams.get('names') === '0';

    // The chart is one SVG with every overlay drawn in it as a group of its own
    // (award markers, postseason lines). It is fetched and placed in the page
    // itself, not shown as an image, so that the checkboxes can show and hide those
    // groups: switching one neither loads another file nor resets the zoom.
    let currentUrl = null;
    let loadSeq = 0;
    // keepView: the chart asked for is another variant of the one on show (the same position and era in the other WAR source),
    // drawn on the same sheet with its panels in the same places, so the zoom and the place
    // panned to are kept and the reader stays on the panel they were looking at. Anything
    // else (another position or era, or no chart on show yet) starts from the whole chart again;
    // viewReset remembers that such a start is still owed while its chart is on the way.
    let viewReset = true;
    async function loadPlot(url, keepView) {
      // every request outdates the ones before it, also a request for the chart already
      // shown: without that, going A -> B -> A quickly let B's late reply replace A
      const seq = ++loadSeq;
      if (!keepView) viewReset = true;
      if (url === currentUrl) return;
      try {
        const res = await fetch(url);
        if (!res.ok) throw new Error(`HTTP ${res.status}`);
        const svg = new DOMParser().parseFromString(await res.text(), 'image/svg+xml').documentElement;
        if (seq !== loadSeq) return;                  // a newer chart was asked for meanwhile
        if (svg.nodeName !== 'svg') throw new Error('not an SVG');
        svg.removeAttribute('width');                 // sized by CSS; the viewBox keeps the proportions
        svg.removeAttribute('height');
        svg.setAttribute('role', 'img');
        svg.setAttribute('aria-label', 'Cumulative WAR by franchise');
        const hadChart = !!plotHolder.querySelector('svg');
        plotHolder.replaceChildren(document.importNode(svg, true));
        currentUrl = url;
        setSwitchable(true);
        layoutLegends();
        initPlayers(plotHolder.querySelector('svg'));   // hover names: this chart's players
        // Panzoom applies a transform on the next animation frame and works out the
        // allowed zoom from the chart's size as drawn at that moment, so the reset gets
        // a frame of its own, after any transform still waiting (frames wait while the
        // page sits in a background tab; resetting at once left such a tab zoomed in).
        if (viewReset || !hadChart) { viewReset = false; requestAnimationFrame(resetZoom); }
        else legendPinSoon();                         // the view is kept: only the pinned legend looks again
      } catch (err) {
        if (seq !== loadSeq) return;
        currentUrl = null;
        // The chart could not be read into the page (a page opened straight from disk may
        // not fetch files, for one). Show the file as a picture if it loads that way:
        // every overlay is then on, and the checkboxes that would switch them are greyed.
        const img = new Image();
        img.alt = 'Cumulative WAR by franchise';
        img.style.cssText = 'width:100%; display:block;';
        img.onload = () => {
          if (seq !== loadSeq) return;
          plotHolder.replaceChildren(img);
          initPlayers(null);                          // a picture has no hover names
          currentUrl = url;                           // this chart is on show: asking for it again changes nothing
          setSwitchable(false);
          requestAnimationFrame(resetZoom);
        };
        img.onerror = () => {
          if (seq !== loadSeq) return;
          const p = document.createElement('p');
          p.className = 'plot-message';
          p.textContent = 'Chart not found. Rebuild the site with ./build.sh.';
          plotHolder.replaceChildren(p);
          initPlayers(null);
          requestAnimationFrame(resetZoom);           // so the message is not left zoomed or panned out of sight
        };
        img.src = url;
      }
    }

    // The overlay checkboxes work on a chart placed in the page, not on a picture of one
    function setSwitchable(on) {
      for (const box of [awardsCheck, postseasonCheck, labelsCheck]) {
        box.disabled = !on;
        box.title = on ? '' : 'The chart is shown as a picture, with every overlay on: it could not be read into the page (as happens when the page is opened from a file).';
      }
    }

    // The legend row follows the checkboxes. Each legend is a group of its own in the
    // chart (class lgd, with its left edge and the distance to the next legend's): an
    // overlay that is switched off takes its legend with it, and the legends to its
    // right move left by that much, which is where the chart itself would draw them.
    function layoutLegends() {
      const groups = [...plotHolder.querySelectorAll('g.lgd')];
      const off = g => (g.classList.contains('lgd-awards') && !awardsCheck.checked) ||
                       (g.classList.contains('lgd-postseason') && !postseasonCheck.checked);
      for (const g of groups) {
        const x = parseFloat(g.getAttribute('data-x'));
        let dx = 0;
        for (const h of groups) {
          if (off(h) && parseFloat(h.getAttribute('data-x')) < x) dx += parseFloat(h.getAttribute('data-w')) || 0;
        }
        if (dx) g.setAttribute('transform', `translate(${-dx},0)`); else g.removeAttribute('transform');
      }
      renderLegendPin();
    }

    // The pinned legend: the chart's own legend row, copied out of the chart as it stands
    // (so its wording and keys are the chart's), in a strip over the frame that neither pans
    // nor zooms and stays at the top of the window when the page is scrolled. The chart
    // keeps its row. Copied: the legend groups, with the places layoutLegends() gave them,
    // and whatever else the chart draws in that row beside them (the team chart's line
    // legends). A legend that is switched off is hidden in the strip by the same classes.
    const legendPin = document.getElementById('legend-pin');
    let pinRow = null, pinFrame = 0;          // the chart's legend row in chart points; a pending look at it
    const PIN_ABOVE = 15, PIN_BELOW = 7;      // the row, in chart points above and below a legend title's baseline
    function renderLegendPin() {
      const chart = plotHolder.querySelector('svg');
      const groups = chart ? [...chart.querySelectorAll('g.lgd')] : [];
      const title = groups.length ? groups[0].querySelector('text') : null;
      legendPin.replaceChildren();
      if (!title || !chart.viewBox.baseVal.width) { legendPin.hidden = true; pinRow = null; return; }
      const base = parseFloat(title.getAttribute('y')), top = base - PIN_ABOVE, height = PIN_ABOVE + PIN_BELOW;
      pinRow = { top, height };
      const strip = document.createElementNS('http://www.w3.org/2000/svg', 'svg');
      strip.setAttribute('viewBox', `${chart.viewBox.baseVal.x} ${top} ${chart.viewBox.baseVal.width} ${height}`);
      strip.setAttribute('role', 'img');
      strip.setAttribute('aria-label', 'Legend');
      const inRow = el => {
        if (typeof el.getBBox !== 'function') return false;
        const b = el.getBBox();
        return (b.width > 0 || b.height > 0) && b.y >= top - 0.5 && b.y + b.height <= top + height + 0.5;
      };
      // the chart's own style sheet goes along (its rules are written for .svglite): without
      // it the keys would lose their outlines
      const sheet = chart.querySelector('style');
      if (sheet) strip.appendChild(sheet.cloneNode(true));
      const row = document.createElementNS('http://www.w3.org/2000/svg', 'g');
      row.setAttribute('class', 'svglite');
      strip.appendChild(row);
      for (const el of groups[0].parentNode.children) {
        if (el.classList.contains('lgd')) row.appendChild(el.cloneNode(true));
        else if (el.tagName !== 'g' && el.tagName !== 'defs' && inRow(el)) row.appendChild(el.cloneNode(true));
      }
      for (const el of strip.querySelectorAll('[data-e], [data-d]')) { el.removeAttribute('data-e'); el.removeAttribute('data-d'); }
      legendPin.className = 'legend-pin ' + [...plotHolder.classList].filter(c => c.startsWith('hide-')).join(' ');
      legendPin.appendChild(strip);
      legendPin.hidden = false;
      updateLegendPin();
    }

    // The strip is shown only while the chart's own legend row is out of sight: scrolled out
    // of the window with the page, or panned or zoomed out of the frame. It takes no room of
    // its own (it lies over the top of the frame), so nothing moves when it fades in or out.
    function updateLegendPin() {
      const chart = plotHolder.querySelector('svg');
      let show = false;
      if (!legendPin.hidden && chart && pinRow && chart.viewBox.baseVal.height) {
        legendPin.style.marginBottom = -legendPin.offsetHeight + 'px';
        const box = chart.getBoundingClientRect(), view = chart.viewBox.baseVal;
        const top = box.top + (pinRow.top - view.y) / view.height * box.height;
        const bottom = top + pinRow.height / view.height * box.height;
        const frame = imageWrapper.getBoundingClientRect();
        const seen = Math.min(bottom, frame.bottom, window.innerHeight) - Math.max(top, frame.top, 0);
        show = seen < (bottom - top) / 2;            // less than half of the chart's own row is in sight
      }
      legendPin.classList.toggle('is-shown', show);
      legendPin.setAttribute('aria-hidden', show ? 'false' : 'true');
    }
    function legendPinSoon() {
      if (pinFrame) return;
      pinFrame = requestAnimationFrame(() => { pinFrame = 0; updateLegendPin(); });
    }
    window.addEventListener('scroll', legendPinSoon, { passive: true });
    window.addEventListener('resize', legendPinSoon);
    panzoomContainer.addEventListener('panzoomchange', legendPinSoon);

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
      loadPlot(`${plotDir}/${position}_${era}.svg?v=__BUILD_STAMP__`, `${position}_${era}` === shownView);
      shownView = `${position}_${era}`;
      plotHolder.classList.toggle('hide-awards', !showAwards);
      plotHolder.classList.toggle('hide-postseason', !showPostseason);
      plotHolder.classList.toggle('hide-labels', !labelsCheck.checked);
      layoutLegends();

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
      playerParamInto(params, sameView, firstChart);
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

    document.getElementById('share-link').addEventListener('click', () => {
      const btn = document.getElementById('share-link');
      const url = window.location.href;
      const byHand = () => window.prompt('Copy this link:', url);
      // the clipboard API exists only on https and localhost
      if (!navigator.clipboard) { byHand(); return; }
      navigator.clipboard.writeText(url).then(() => {
        btn.textContent = 'Copied';
        setTimeout(() => { btn.textContent = 'Copy link'; }, 1500);
      }, byHand);
    });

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
      HOU:'Houston Astros', LAA:'Los Angeles Angels', OAK:'Oakland Athletics',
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


    // a player's panel as the tooltip names it: the club's name on the grid
    const PANEL_LABEL = t => GRID_NAMES[t] || t;

    // --- Hover names and player links ---
    // Every player line in the chart (a top player's line, his dotted years away, a season
    // segment of a z-score chart, a gap-year run, a faint grey roster line) carries a tag,
    // data-e, naming a row of the chart's own table of players (the script.chart-entities
    // inside the SVG, written by the build: tag_svg.R). Pointing at a line draws it thicker
    // and darker and shows the player's name, his years with the club and his total WAR there;
    // a click on the line, on his label or gap-year name, or on the name in the tooltip opens
    // his page at Baseball-Reference (bWAR) or FanGraphs (fWAR) in a new tab. Lines drawn
    // exactly on top of each other (data-d) list every player on them, each name a link; a
    // click on such a line opens nothing. A line answers within 12 px on screen at any zoom,
    // the nearest line winning; a drag is never a click.
    const SVGNS = 'http://www.w3.org/2000/svg';
    const HIT_PX = 12;                       // hit target width on screen, whatever the zoom
    let PLAYERS = [], DUPS = [], PLAYER_SITE = '', WAR_LABEL = '';
    const playerHover = { active: null, svg: null, hideTimer: null, overTip: false, tipKey: null };
    let pressDown = null, dragDist = 0;      // this block's own press and travel (a drag is not a click)
    const playerTip = document.createElement('div');
    playerTip.className = 'player-tip panzoom-exclude';
    imageWrapper.appendChild(playerTip);
    playerTip.addEventListener('pointerenter', () => { playerHover.overTip = true; clearTimeout(playerHover.hideTimer); });
    playerTip.addEventListener('pointerleave', () => { playerHover.overTip = false; scheduleHide(); });

    const brUrl = id => `https://www.baseball-reference.com/players/${id[0]}/${id}.shtml`;
    const fgUrl = id => `https://www.fangraphs.com/statss.aspx?playerid=${id}`;

    // The chart's table of players: ids only; the addresses are built here. A player
    // without an id has no address: his name is shown, but is not a link.
    function readEntities(svg) {
      const s = svg.querySelector('script.chart-entities');
      if (!s) return { players: [], dups: [], src: '' };
      const J = JSON.parse(s.textContent);
      const F = J.fields.reduce((o, f, i) => (o[f] = i, o), {});
      const players = J.e.map(r => {
        const id = r[F.id], name = r[F.name];
        const url = !id ? null : J.src === 'br' ? brUrl(id) : fgUrl(id);
        return { id, name, panel: J.panels[r[F.panel]], years: r[F.years], war: r[F.war], url };
      });
      return { players, dups: J.dups || [], src: J.src };
    }

    function svgUnitsPerPx(svg) {
      const r = svg.getBoundingClientRect();
      return r.width ? svg.viewBox.baseVal.width / r.width : 1;
    }
    function updateHitWidth() {
      const svg = playerHover.svg; if (!svg) return;
      svg.style.setProperty('--hitw', (HIT_PX * svgUnitsPerPx(svg)).toFixed(3) + 'px');
    }
    function parsePts(el) {
      if (el.tagName === 'line') return [[+el.getAttribute('x1'), +el.getAttribute('y1')], [+el.getAttribute('x2'), +el.getAttribute('y2')]];
      return el.getAttribute('points').trim().split(/\s+/).map(p => p.split(',').map(Number));
    }
    function distToPts(pts, x, y) {
      let best = Infinity;
      for (let i = 0; i < pts.length - 1; i++) {
        const [ax, ay] = pts[i], [bx, by] = pts[i + 1];
        const dx = bx - ax, dy = by - ay, L = dx * dx + dy * dy;
        const t = L ? Math.max(0, Math.min(1, ((x - ax) * dx + (y - ay) * dy) / L)) : 0;
        best = Math.min(best, Math.hypot(ax + t * dx - x, ay + t * dy - y));
      }
      return best;
    }
    function darker(c, f) {
      const m = /^#([0-9a-f]{6})$/i.exec(c || ''); if (!m) return '#333333';
      const n = parseInt(m[1], 16), ch = s => Math.round(((n >> s) & 255) * f);
      return `rgb(${ch(16)},${ch(8)},${ch(0)})`;
    }
    function rgbToHex(s) {
      const m = /rgb\((\d+),\s*(\d+),\s*(\d+)/.exec(s || ''); if (!m) return s;
      return '#' + [m[1], m[2], m[3]].map(v => (+v).toString(16).padStart(2, '0')).join('');
    }

    // A chart placed in the page (or null: none, or a picture of one, which has no players)
    function initPlayers(svg) {
      clearTimeout(playerHover.hideTimer);       // whatever was shown for the last chart goes
      playerTip.style.display = 'none'; playerTip.replaceChildren();
      playerHover.svg = svg; playerHover.active = null; playerHover.overTip = false; playerHover.tipKey = null;
      PLAYERS = []; DUPS = [];
      if (!svg) { renderLegendPin(); searchChartLoaded(); return; }       // no chart in the page (or a picture of one): no pinned legend
      const ent = readEntities(svg);
      PLAYERS = ent.players; DUPS = ent.dups;
      PLAYER_SITE = ent.src === 'fg' ? 'FanGraphs' : 'Baseball-Reference';
      WAR_LABEL = ent.src === 'fg' ? 'fWAR' : 'bWAR';
      // each panel's lines get an invisible wide twin in a hit layer, over the lines but
      // under that panel's award markers and labels
      const byPanel = new Map();
      for (const el of svg.querySelectorAll('polyline[data-e], line[data-e]')) {
        const panel = el.parentNode;
        if (!byPanel.has(panel)) byPanel.set(panel, []);
        byPanel.get(panel).push(el);
      }
      for (const [panel, els] of byPanel) {
        const firstLayer = [...panel.children].find(c => c.tagName === 'g' && /\blyr-/.test(c.getAttribute('class') || ''));
        const before = firstLayer || els[els.length - 1].nextSibling;
        const hl = document.createElementNS(SVGNS, 'g'); hl.setAttribute('class', 'hl-layer');
        const hit = document.createElementNS(SVGNS, 'g'); hit.setAttribute('class', 'hit-layer');
        panel.insertBefore(hl, before); panel.insertBefore(hit, before);
        for (const el of els) {
          const h = el.cloneNode(false);
          h.removeAttribute('style'); h.setAttribute('class', 'hit');
          h._src = el; h._pts = parsePts(el);
          hit.appendChild(h);
        }
        panel._hl = hl;
      }
      // every name in the chart (top players' labels, gap-year names) becomes a link
      for (const t of svg.querySelectorAll('text[data-e]')) {
        const p = PLAYERS[+t.dataset.e];
        if (!p.url) continue;
        const a = document.createElementNS(SVGNS, 'a');
        a.setAttribute('href', p.url); a.setAttribute('target', '_blank'); a.setAttribute('rel', 'noopener');
        a.setAttribute('class', 'plink'); a.dataset.e = t.dataset.e;
        const box = t.previousElementSibling && t.previousElementSibling.dataset.e === t.dataset.e ? t.previousElementSibling : null;
        t.parentNode.insertBefore(a, box || t);
        if (box) a.appendChild(box);
        a.appendChild(t);
      }
      updateHitWidth();
      searchChartLoaded();
    }

    // What is under the pointer: a name if one is on top, else the nearest line whose hit
    // target the pointer is on. {es (rows of the table), key, panel} or null.
    function pickAt(cx, cy) {
      const svg = playerHover.svg; if (!svg) return null;
      const stack = document.elementsFromPoint(cx, cy);
      const top = stack[0];
      if (top && top.closest) {
        const a = top.closest('a.plink');
        if (a) return { es: [+a.dataset.e], key: 'e' + a.dataset.e, panel: a.closest('g[clip-path]'), link: a };
      }
      const hits = stack.filter(el => el.classList && el.classList.contains('hit'));
      if (!hits.length) return null;
      const r = svg.getBoundingClientRect(), vb = svg.viewBox.baseVal;
      const x = vb.x + (cx - r.left) * vb.width / r.width, y = vb.y + (cy - r.top) * vb.height / r.height;
      let best = null, bd = Infinity;
      for (const h of hits) { const d = distToPts(h._pts, x, y); if (d < bd) { bd = d; best = h; } }
      const d = best.dataset.d;
      if (d !== undefined) return { es: DUPS[+d].slice(), key: 'd' + d, panel: best._src.parentNode };
      return { es: [+best.dataset.e], key: 'e' + best.dataset.e, panel: best._src.parentNode };
    }

    // The pointed-at player's lines, and every line of the player held by the search box
    // (lock), drawn again 2 px wider and darker on top, each in its own panel
    function highlight(sel) {
      const svg = playerHover.svg; if (!svg) return;
      for (const g of svg.querySelectorAll('g.hl-layer')) g.replaceChildren();
      const es = [...new Set([...(lock ? lock.es : []), ...(sel && sel.panel && sel.panel._hl ? sel.es : [])])];
      if (!es.length) return;
      const q = es.map(e => `polyline[data-e="${e}"]:not(.hit), line[data-e="${e}"]:not(.hit)`).join(', ');
      for (const el of svg.querySelectorAll(q)) {
        const layer = el.parentNode._hl; if (!layer) continue;
        const c = el.cloneNode(false);
        const st = el.style;
        const w = parseFloat(st.strokeWidth) || 1;
        const grey = /^#(BFBFBF|C0C0C0)/i.test(st.stroke) || st.strokeOpacity && +st.strokeOpacity < 1;
        c.removeAttribute('data-e'); c.removeAttribute('data-d');
        c.setAttribute('style', `stroke-width: ${Math.max(w + 2, 2.6)}; stroke: ${grey ? '#3a3a3a' : darker(rgbToHex(st.stroke), 0.72)}; stroke-linecap: round;` +
          (st.strokeDasharray && st.strokeDasharray !== 'none' ? ` stroke-dasharray: ${st.strokeDasharray};` : ''));
        layer.appendChild(c);
      }
    }

    function tipEntry(p) {
      const a = document.createElement(p.url ? 'a' : 'span');
      if (p.url) { a.href = p.url; a.target = '_blank'; a.rel = 'noopener'; }
      a.textContent = p.name; a.className = 'tip-name';
      const d = document.createElement('div'); d.className = 'tip-meta';
      d.textContent = `${PANEL_LABEL(p.panel)} · ${p.years} · ${p.war.toFixed(1)} ${WAR_LABEL}`;
      return [a, d];
    }
    function showTip(sel, cx, cy) {
      // the content is rebuilt only when the player (or players) under the pointer change
      const tipKey = sel.key + (sel.link ? ':name' : ':line');
      if (playerHover.tipKey !== tipKey) {
        playerTip.replaceChildren();
        if (sel.es.length > 1) {
          const h = document.createElement('div'); h.className = 'tip-dup';
          h.textContent = `${sel.es.length} players on this exact line:`;
          playerTip.append(h);
        }
        for (const e of sel.es) playerTip.append(...tipEntry(PLAYERS[e]));
        const s = document.createElement('div'); s.className = 'tip-site';
        const p = PLAYERS[sel.es[0]];
        // the line says what to click: the line pointed at, or the name pointed at (a name in
        // the chart is itself a link); several players on one line: their names, listed above
        s.textContent = sel.es.length > 1 ? `Click a name above to open its ${PLAYER_SITE} page ↗` :
          !p.url ? `No ${PLAYER_SITE} page known` :
          sel.link ? `Click name to open ${PLAYER_SITE} page ↗` : `Click line to open ${PLAYER_SITE} page ↗`;
        playerTip.append(s);
        playerHover.tipKey = tipKey;
      }
      playerTip.style.display = 'block';
      const wr = imageWrapper.getBoundingClientRect();
      let left = cx - wr.left + 14, top = cy - wr.top + 14;
      if (left + playerTip.offsetWidth > imageWrapper.clientWidth) left = cx - wr.left - playerTip.offsetWidth - 10;
      if (top + playerTip.offsetHeight > imageWrapper.clientHeight) top = cy - wr.top - playerTip.offsetHeight - 10;
      playerTip.style.left = left + 'px'; playerTip.style.top = top + 'px';
    }
    // the tooltip stays a moment after the pointer leaves, so that its name can be clicked
    function scheduleHide() {
      clearTimeout(playerHover.hideTimer);
      playerHover.hideTimer = setTimeout(() => {
        if (playerHover.overTip || playerHover.active) return;
        if (lock) { showLockTip(); return; }          // back to the held player's tooltip
        playerTip.style.display = 'none';
      }, 350);
    }

    imageWrapper.addEventListener('pointermove', (e) => {
      if (e.target.closest && e.target.closest('.player-tip')) return;
      if (pressDown && dragDist > 5) return;          // panning: no hover changes
      const sel = pickAt(e.clientX, e.clientY);
      if ((sel && sel.key) !== (playerHover.active && playerHover.active.key)) highlight(sel);
      playerHover.active = sel;
      if (sel) {
        clearTimeout(playerHover.hideTimer);
        showTip(sel, e.clientX, e.clientY);
        imageWrapper.style.cursor = 'pointer';
      } else {
        imageWrapper.style.cursor = '';
        scheduleHide();
      }
    });
    imageWrapper.addEventListener('pointerleave', () => { playerHover.active = null; highlight(null); scheduleHide(); });

    // Clicks, heard on the way down so that they come before the page's own: a drag is never
    // a click; a name opens its page (the link's own action); a line opens its player's page
    // in a new tab (a line shared by several players opens nothing: its tooltip lists them);
    // either way the page's own click (on the grid: open the team) is not run.
    imageWrapper.addEventListener('pointerdown', (e) => { pressDown = { x: e.clientX, y: e.clientY }; dragDist = 0; }, true);
    imageWrapper.addEventListener('pointermove', (e) => { if (pressDown) dragDist = Math.max(dragDist, Math.hypot(e.clientX - pressDown.x, e.clientY - pressDown.y)); }, true);
    imageWrapper.addEventListener('click', (e) => {
      const dragged = dragDist > 5; pressDown = null;
      const link = e.target.closest && (e.target.closest('a.plink') || e.target.closest('.player-tip a'));
      if (link) { if (dragged) e.preventDefault(); e.stopPropagation(); return; }
      if (e.target.closest && e.target.closest('.player-tip')) { e.stopPropagation(); return; }
      if (dragged) return;
      const sel = pickAt(e.clientX, e.clientY);
      if (sel) {
        if (sel.es.length === 1 && PLAYERS[sel.es[0]].url) window.open(PLAYERS[sel.es[0]].url, '_blank', 'noopener');
        e.stopPropagation();
      } else if (lock) {                              // an empty spot: the held player is let go (and nothing else happens)
        releaseLock();
        e.stopPropagation();
      }
    }, true);
    panzoomContainer.addEventListener('panzoomchange', updateHitWidth);
    window.addEventListener('resize', updateHitWidth);

    // Initialize
    // --- Find a player ---
    // The box in the controls row lists players of the chart on show, from the chart's own
    // table (PLAYERS), matching any part of the name whatever the case and the accents.
    // Choosing one brings his line into view (the page is scrolled and the chart panned; the
    // zoom is kept if the line fits, else the chart is zoomed out to fit his panel), keeps
    // every line he has in the chart highlighted (highlight() draws the held player's lines
    // with whatever is pointed at) and shows his tooltip at the end of his line. Escape, a
    // click on an empty spot of the chart, or another choice lets him go. The address carries
    // player=<his id in the chart's table> (and panel=<panel> when the place gone to is not
    // his panel with most WAR), so that Copy link gives the same view.
    const SEARCH_PER_PANEL = true;           // a player is listed once for each club he has a panel line with
    const searchInput = document.getElementById('player-search');
    const searchList = document.getElementById('player-results');
    const fold = s => s.normalize('NFD').replace(/[\u0300-\u036f]/g, '').toLowerCase();
    const playerKey = p => p.id || 'name:' + p.name;
    let searchEntries = [], searchShown = [], searchOther = [], searchActive = -1;
    let rowLines = new Map();            // a row of the table -> its lines in the chart
    let lock = null;                     // the held player: { pk, name, row, es, key, panelParam }
    let lockKeep = false;                // the chart on its way is a variant of the one on show: hold the same player
    let wantPlayer = urlParams.get('player'), wantPanel = urlParams.get('panel');
    const afterFrames = (n, fn) => n <= 0 ? fn() : requestAnimationFrame(() => afterFrames(n - 1, fn));

    // called with every chart placed in the page (initPlayers)
    function searchChartLoaded() {
      const svg = playerHover.svg;
      const fromLink = wantPlayer, kept = !fromLink && lockKeep && lock ? lock : null, panel = fromLink ? wantPanel : kept && kept.panelParam;
      wantPlayer = wantPanel = null;
      lock = null; searchEntries = []; rowLines = new Map();
      closeSearch();
      searchInput.disabled = !svg;
      if (!svg) { searchInput.value = ''; syncPlayerParam(); return; }
      for (const el of svg.querySelectorAll('polyline[data-e]:not(.hit), line[data-e]:not(.hit)')) {
        const row = +el.dataset.e;
        if (!rowLines.has(row)) rowLines.set(row, []);
        rowLines.get(row).push(el);
      }
      const groups = new Map();
      PLAYERS.forEach((p, row) => {
        if (!rowLines.has(row)) return;
        const k = playerKey(p) + (SEARCH_PER_PANEL ? '|' + p.panel : '');
        const g = groups.get(k);
        if (!g) groups.set(k, { pk: playerKey(p), row, folded: fold(p.name) });
        else if (p.war > PLAYERS[g.row].war) g.row = row;
      });
      searchEntries = [...groups.values()];
      // the player a link names, or the one held on the chart this one replaces (the same club
      // in another scale, width or WAR source: by id, or by name where the other source has other ids)
      let pk = fromLink || (kept && kept.pk);
      if (kept && !PLAYERS.some((p, row) => playerKey(p) === pk && rowLines.has(row))) {
        const same = PLAYERS.find((p, row) => p.name === kept.name && rowLines.has(row));
        pk = same ? playerKey(same) : null;
      }
      if (!pk || !lockPlayer(pk, panel, false)) { searchInput.value = ''; syncPlayerParam(); return; }
      // a link's player is gone to once the new chart's own start (resetZoom) has been drawn
      if (fromLink) afterFrames(3, () => { if (lock && lock.pk === pk) goToRow(lock.row, showLockTip); });
    }

    // "On other charts" (other_charts.js): every player the index has with a chart this view does
    // not show him on: his club pages, without the clubs he has a panel line for here, and, for a
    // player not on this view at all, his grid view (in this era if he is on it there)
    function otherOptions() {
      const here = new Map();                   // player -> the clubs he has a line for on this view
      searchEntries.forEach(e => { if (!here.has(e.pk)) here.set(e.pk, new Set()); here.get(e.pk).add(PLAYERS[e.row].panel); });
      const hide = (p, c) => here.has(p.id) && here.get(p.id).has(c);
      const shared = () => new URLSearchParams(teamPageQuery(null));
      return {
        era: eraSelect.value, hide,
        withGrid: p => !here.has(p.id),
        skip: p => here.has(p.id) && !p.clubs.some(c => !hide(p, c)),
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

    function renderSearch() {
      const q = fold(searchInput.value.trim());
      const src = warSelect.value;
      searchShown = []; searchOther = [];
      if (q) {
        const toks = q.split(/\s+/);
        const rank = e => e.folded.startsWith(q) ? 0 : e.folded.split(/[\s-]+/).some(w => w.startsWith(toks[0])) ? 1 : 2;
        searchShown = searchEntries.filter(e => toks.every(t => e.folded.includes(t)))
          .map(e => [rank(e), e]).sort((a, b) => a[0] - b[0] || PLAYERS[b[1].row].war - PLAYERS[a[1].row].war)
          .slice(0, 8).map(x => x[1]);
      }
      searchList.replaceChildren(...searchShown.map((e, i) => {
        const p = PLAYERS[e.row], li = document.createElement('li');
        li.id = 'player-opt-' + i; li.setAttribute('role', 'option'); li.dataset.i = i;
        const name = document.createElement('span'); name.className = 'opt-name'; name.textContent = p.name;
        const meta = document.createElement('span'); meta.className = 'opt-meta'; meta.textContent = ` · ${PANEL_LABEL(p.panel)} · ${p.years}`;
        li.append(name, meta);
        return li;
      }));
      if (q) {
        if (!OtherCharts.index(src)) {           // not here yet: drawn again once it is
          OtherCharts.load(src).then(list => { if (list && fold(searchInput.value.trim()) === q && !searchList.hidden) renderSearch(); });
        }
        const opt = otherOptions();
        const others = OtherCharts.find(src, q, opt.skip, 6);
        if (others.length) {
          searchList.append(OtherCharts.header());
          others.forEach((p, k) => { const r = OtherCharts.row(p, searchShown.length + k, opt); searchOther.push(r.href); searchList.append(r.li); });
        }
      }
      if (q && !searchShown.length && !searchOther.length) {
        const li = document.createElement('li');
        li.className = 'none'; li.setAttribute('role', 'option'); li.setAttribute('aria-disabled', 'true');
        li.textContent = OtherCharts.anyMatch(src, q) === false ? OtherCharts.NONE_ANYWHERE : 'No player with that name on this chart';
        searchList.append(li);
      }
      searchList.hidden = !q;
      searchInput.setAttribute('aria-expanded', q ? 'true' : 'false');
      setSearchActive(searchShown.length + searchOther.length ? 0 : -1);
    }
    function setSearchActive(i) {
      searchActive = i;
      [...searchList.children].forEach(li => { if (li.dataset.i !== undefined) li.setAttribute('aria-selected', +li.dataset.i === i ? 'true' : 'false'); });
      if (i >= 0) searchInput.setAttribute('aria-activedescendant', 'player-opt-' + i); else searchInput.removeAttribute('aria-activedescendant');
    }
    function closeSearch() {
      searchList.hidden = true; searchList.replaceChildren(); searchShown = []; searchOther = []; searchActive = -1;
      searchInput.setAttribute('aria-expanded', 'false'); searchInput.removeAttribute('aria-activedescendant');
    }
    function chooseSearch(i) {
      if (i >= searchShown.length) { const href = searchOther[i - searchShown.length]; if (href) window.location.href = href; return; }
      const e = searchShown[i]; if (!e) return;
      const p = PLAYERS[e.row];
      closeSearch();
      lockPlayer(e.pk, p.panel, true);
    }
    searchInput.addEventListener('input', renderSearch);
    searchInput.addEventListener('focus', () => { OtherCharts.load(warSelect.value); });   // the index is here by the time a name is typed
    searchInput.addEventListener('blur', closeSearch);
    searchInput.addEventListener('keydown', (e) => {
      if (e.key === 'ArrowDown' || e.key === 'ArrowUp') {
        e.preventDefault();
        if (searchList.hidden) { renderSearch(); return; }
        const n = searchShown.length + searchOther.length; if (!n) return;
        setSearchActive((searchActive + (e.key === 'ArrowDown' ? 1 : n - 1)) % n);
      } else if (e.key === 'Enter') {
        if (!searchList.hidden && searchActive >= 0) { e.preventDefault(); chooseSearch(searchActive); }
      }
    });
    searchList.addEventListener('mousedown', (e) => e.preventDefault());      // the box keeps the focus through a click on the list
    searchList.addEventListener('click', (e) => {
      if (e.target.closest('a')) return;                  // a club or grid link of an "other charts" row goes where it says
      const li = e.target.closest('li[data-i]'); if (li) chooseSearch(+li.dataset.i);
    });
    // Escape: first the list, then the held player
    document.addEventListener('keydown', (e) => {
      if (e.key !== 'Escape') return;
      if (!searchList.hidden) closeSearch(); else if (lock) releaseLock();
    });

    // Hold a player: every row of the table that is his (the same id) and has lines. The place
    // gone to is his row in the panel asked for, else the row with most WAR.
    function lockPlayer(pk, panel, go) {
      const rows = [];
      PLAYERS.forEach((p, row) => { if (playerKey(p) === pk && rowLines.has(row)) rows.push(row); });
      if (!rows.length) return false;
      const best = a => a.reduce((m, r) => PLAYERS[r].war > PLAYERS[m].war ? r : m, a[0]);
      const inPanel = rows.filter(r => PLAYERS[r].panel === panel);
      const row = best(inPanel.length ? inPanel : rows);
      lock = { pk, name: PLAYERS[row].name, row, es: rows, key: 'lock' + row, panelParam: row !== best(rows) ? PLAYERS[row].panel : null };
      searchInput.value = lock.name;
      highlight(playerHover.active);
      syncPlayerParam();
      if (go) goToRow(row, showLockTip); else afterFrames(2, showLockTip);
      return true;
    }
    function releaseLock() {
      if (!lock) return;
      lock = null;
      searchInput.value = '';
      highlight(playerHover.active);
      if (!playerHover.active && !playerHover.overTip) playerTip.style.display = 'none';
      syncPlayerParam();
    }
    // the address follows the held player; the other parameters stay as they are
    function syncPlayerParam() {
      const params = new URLSearchParams(window.location.search);
      params.delete('player'); params.delete('panel');
      addPlayerParam(params, lock && lock.pk, lock && lock.panelParam);
      const qs = params.toString();
      history.replaceState(null, '', qs ? `?${qs}` : window.location.pathname);
    }
    function addPlayerParam(params, pk, panel) {
      if (pk) { params.set('player', pk); if (panel) params.set('panel', panel); }
    }
    // for updatePlot(), which writes the address anew: the player a link named while his chart
    // is still on its way; the held player while the chart stays the same club's (sameChart)
    function playerParamInto(params, sameChart, firstChart) {
      lockKeep = sameChart;
      if (!sameChart && !firstChart) wantPlayer = wantPanel = null;   // another chart was chosen before the link's had come
      if (wantPlayer) addPlayerParam(params, wantPlayer, wantPanel);
      else if (sameChart && lock) addPlayerParam(params, lock.pk, lock.panelParam);
    }

    // chart points -> window pixels, of the chart as it is drawn now
    function clientBox(b) {
      const svg = playerHover.svg, r = svg.getBoundingClientRect(), vb = svg.viewBox.baseVal, k = r.width / vb.width;
      return { left: r.left + (b.x - vb.x) * k, top: r.top + (b.y - vb.y) * k, width: b.w * k, height: b.h * k };
    }
    function rowBox(row) {
      let x0 = Infinity, y0 = Infinity, x1 = -Infinity, y1 = -Infinity;
      for (const el of rowLines.get(row)) for (const [x, y] of parsePts(el)) { x0 = Math.min(x0, x); y0 = Math.min(y0, y); x1 = Math.max(x1, x); y1 = Math.max(y1, y); }
      return { x: x0, y: y0, w: x1 - x0, h: y1 - y0 };
    }
    // a panel's plot area: the rectangle its group is clipped to
    function panelBox(group) {
      const m = /#([^"')]+)/.exec(group.getAttribute('clip-path') || '');
      const clip = m && document.getElementById(m[1]), r = clip && clip.querySelector('rect');
      if (!r) return null;
      return { x: +r.getAttribute('x'), y: +r.getAttribute('y'), w: +r.getAttribute('width'), h: +r.getAttribute('height') };
    }
    // the height the pinned legend takes over the frame when it is shown
    function pinBarHeight() { return legendPin.offsetHeight; }
    // the part of the frame that is seen: inside the window, under the pinned bar. A frame of
    // which little is in the window is scrolled to the window's top first.
    function seenFrame() {
      let f = imageWrapper.getBoundingClientRect();
      if (Math.min(f.bottom, window.innerHeight) - Math.max(f.top, 0) < Math.min(f.height, 320)) {
        window.scrollTo({ top: window.scrollY + f.top, behavior: 'instant' });
        f = imageWrapper.getBoundingClientRect();
      }
      const top = Math.max(f.top, 0) + pinBarHeight() + 4, bottom = Math.min(f.bottom, window.innerHeight);
      return { left: f.left, top, width: f.width, height: bottom - top };
    }
    function goToRow(row, done) {
      const seen = seenFrame();
      let box = clientBox(rowBox(row));
      const pb = panelBox(rowLines.get(row)[0].parentNode);
      const pan = () => {
        box = clientBox(rowBox(row));
        const inSight = box.left >= seen.left + 8 && box.left + box.width <= seen.left + seen.width - 8 &&
                        box.top >= seen.top + 8 && box.top + box.height <= seen.top + seen.height - 8;
        if (!inSight) {
          const s = panzoom.getScale(), p = panzoom.getPan();
          panzoom.pan(p.x + (seen.left + seen.width / 2 - box.left - box.width / 2) / s,
                      p.y + (seen.top + seen.height / 2 - box.top - box.height / 2) / s, { animate: false });
        }
        // where the chart cannot be panned that far (its foot stands at the frame's foot, and
        // the frame reaches below the window), the page is scrolled for the rest
        afterFrames(2, () => {
          const b = clientBox(rowBox(row)), top = pinBarHeight() + 8;
          if (b.top + b.height > window.innerHeight - 8 || b.top < top) {
            window.scrollBy({ top: b.top + b.height / 2 - (top + window.innerHeight) / 2, behavior: 'instant' });
          }
          done();
        });
      };
      // the line does not fit in what is seen at this zoom: zoom out until his panel fits
      if ((box.width > seen.width - 24 || box.height > seen.height - 24) && pb && typeof panzoom.zoom === 'function') {
        const pc = clientBox(pb);
        panzoom.zoom(panzoom.getScale() * Math.min(1, (seen.width - 24) / pc.width, (seen.height - 24) / pc.height), { animate: false });
        afterFrames(2, pan);
      } else pan();
    }
    // the held player's tooltip, at the end of his line (not while something else is pointed at)
    function showLockTip() {
      if (!lock || playerHover.active || playerHover.overTip) return;
      let end = null;
      for (const el of rowLines.get(lock.row)) for (const pt of parsePts(el)) if (!end || pt[0] > end[0]) end = pt;
      const at = clientBox({ x: end[0], y: end[1], w: 0, h: 0 }), f = imageWrapper.getBoundingClientRect();
      if (at.left < f.left || at.left > f.right || at.top < f.top || at.top > f.bottom) { playerTip.style.display = 'none'; return; }
      showTip({ es: [lock.row], key: lock.key }, at.left, at.top);
    }
    panzoomContainer.addEventListener('panzoomchange', () => { if (lock) afterFrames(1, showLockTip); });

    updatePlot();
  