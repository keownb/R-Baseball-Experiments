
    // The "On other charts" rows of the Find a player box, shared by the Grid Explorer and the Team
    // Breakdown and the Bottom 5 page (each page puts this script in before its own). The site's player index
    // (data/players.json, data_fg/players.json; written by player_index.R from the charts
    // themselves) says which club pages and which grid position each drawn player is on. It is
    // fetched once per WAR source, when the box first gets the focus.
    window.OtherCharts = (() => {
      const fold = s => s.normalize('NFD').replace(/[̀-ͯ]/g, '').toLowerCase();
      const loaded = {}, pending = {};
      function load(src) {
        if (loaded[src] || pending[src]) return pending[src] || Promise.resolve(loaded[src]);
        pending[src] = fetch(`${src === 'fg' ? 'data_fg' : 'data'}/players.json?v=__BUILD_STAMP__`)
          .then(r => r.ok ? r.json() : null)
          .then(d => {
            loaded[src] = d && Array.isArray(d.p) ? d.p.map(r => ({
              id: r[0], name: r[1], war: r[2], folded: fold(r[1]),
              clubs: r[3] ? r[3].split(' ') : [],
              // his clubs on the Bottom 5 charts (1: the same as clubs; none on FanGraphs)
              b5: r[5] === 1 ? r[3].split(' ') : r[5] ? r[5].split(' ') : [],
              // the clubs where he is one of a position's Bottom 5 (not a greyed Top 5 line)
              bot: r[6] ? r[6].split(' ') : [],
              grid: r[4] ? { pos: r[4].split(' ')[0], eras: r[4].split(' ').slice(1) } : null
            })) : null;
            return loaded[src];
          })
          .catch(() => null)
          .finally(() => { delete pending[src]; });
        return pending[src];
      }
      // The index of a source if it is here (null while it loads or if it could not be had)
      const index = src => loaded[src] || null;

      // Players matching the query q (folded) by the same rule as the chart's own list, best
      // first, without those `skip` says are listed already; at most n.
      function find(src, q, skip, n) {
        const list = index(src); if (!list || !q) return [];
        const toks = q.split(/\s+/);
        const rank = p => p.folded.startsWith(q) ? 0 : p.folded.split(/[\s-]+/).some(w => w.startsWith(toks[0])) ? 1 : 2;
        const out = [];
        for (const p of list) if (toks.every(t => p.folded.includes(t)) && !skip(p)) out.push([rank(p), p]);
        return out.sort((a, b) => a[0] - b[0] || b[1].war - a[1].war).slice(0, n).map(x => x[1]);
      }
      // A matching name anywhere in the index (for "not on any chart")
      function anyMatch(src, q) {
        const list = index(src); if (!list || !q) return null;
        const toks = q.split(/\s+/);
        return list.some(p => toks.every(t => p.folded.includes(t)));
      }
      // The grid era to link to: the one asked for if he is on it, else 1901, else his first
      function gridEra(p, era) {
        if (!p.grid) return null;
        return p.grid.eras.includes(era) ? era : p.grid.eras.includes('1901') ? '1901' : p.grid.eras[0];
      }
      const POS_LABEL = { all: 'All players', batters: 'Batters', pitchers: 'Pitchers' };
      const gridLabel = pos => (POS_LABEL[pos] || pos.toUpperCase()) + ' on the grid';

      // One row: the name, then his clubs (most WAR first; past four, "+N" with the rest in its
      // title), then the page's own further links (opt.more: the Bottom 5 chart from a WAR
      // page, the Team Breakdown from the Bottom 5 page), then at most one grid view. On the
      // Bottom 5 page the clubs are those of the Bottom 5 charts (opt.clubs). Each is a link; the row's own target (Enter, or a
      // click beside the links) is the first of them.
      // The Athletics' charts are filed under OAK; the row shows the club's code of today.
      const CLUB_LABEL = { OAK: 'ATH' };
      function row(p, i, opt) {
        const li = document.createElement('li');
        li.id = 'player-opt-' + i; li.setAttribute('role', 'option'); li.dataset.i = i; li.className = 'other';
        const name = document.createElement('span'); name.className = 'opt-name'; name.textContent = p.name;
        const meta = document.createElement('span'); meta.className = 'opt-meta';
        const links = [];
        const add = (text, href, title) => {
          meta.append(' · ');
          const a = document.createElement('a'); a.href = href; a.textContent = text; if (title) a.title = title;
          meta.append(a); links.push(href);
        };
        const clubs = (opt.clubs ? opt.clubs(p) : p.clubs).filter(c => !opt.hide(p, c));
        clubs.slice(0, clubs.length > 4 ? 3 : 4).forEach(c => add(CLUB_LABEL[c] || c, opt.teamHref(c, p.id), opt.teamName(c)));
        if (clubs.length > 4) {
          const rest = clubs.slice(3);
          meta.append(' · ');
          const more = document.createElement('span'); more.className = 'opt-more';
          more.textContent = '+' + rest.length; more.title = rest.map(opt.teamName).join(', ');
          meta.append(more);
        }
        (opt.more ? opt.more(p) : []).forEach(l => add(l.text, l.href, l.title));
        const era = opt.withGrid(p) ? gridEra(p, opt.era) : null;
        if (era) add(gridLabel(p.grid.pos), opt.gridHref(p.grid.pos, era, p.id), null);
        li.append(name, meta);
        return { li, href: links[0] || null };
      }
      function header() {
        const li = document.createElement('li');
        li.className = 'group'; li.setAttribute('role', 'presentation'); li.textContent = 'On other charts';
        return li;
      }
      const NONE_ANYWHERE = 'No player with that name on any chart (one-season stays under 2 WAR aren’t drawn)';
      // The link to a Bottom 5 chart from a WAR page, for a Bottom 5 player only: his first such club, the
      // others in its title. None on FanGraphs (the index has no Bottom 5 clubs there).
      function bottom5Link(p, teamName) {
        if (!p.bot.length) return [];
        const q = new URLSearchParams(); q.set('team', p.bot[0]); q.set('player', p.id);
        return [{ text: 'Bottom 5', href: 'bottom5?' + q,
                  title: p.bot.length > 1 ? 'Bottom 5 charts: ' + p.bot.map(teamName).join(', ') : teamName(p.bot[0]) + ' Bottom 5 chart' }];
      }
      return { load, index, find, anyMatch, row, header, bottom5Link, NONE_ANYWHERE };
    })();
