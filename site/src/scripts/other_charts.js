
    // The "On other charts" rows of the Find a player box, shared by the Grid Explorer and the Team
    // Breakdown (each page puts this script in before its own). The site's player index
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
      // title), then at most one grid view. Each is a link; the row's own target (Enter, or a
      // click beside the links) is the first of them.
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
        const clubs = p.clubs.filter(c => !opt.hide(p, c));
        clubs.slice(0, clubs.length > 4 ? 3 : 4).forEach(c => add(c, opt.teamHref(c, p.id), opt.teamName(c)));
        if (clubs.length > 4) {
          const rest = clubs.slice(3);
          meta.append(' · ');
          const more = document.createElement('span'); more.className = 'opt-more';
          more.textContent = '+' + rest.length; more.title = rest.map(opt.teamName).join(', ');
          meta.append(more);
        }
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
      return { load, index, find, anyMatch, row, header, NONE_ANYWHERE };
    })();
