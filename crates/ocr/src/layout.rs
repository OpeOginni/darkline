//! Blocks and reading order.
//!
//! Lines are deskewed by the page's dominant text angle, grouped into blocks
//! (paragraphs, labels), and blocks are ordered by a recursive XY-cut that
//! prefers column splits when both sides hold running text, so multi-column
//! pages read column by column while tables and figure labels read by rows.

use crate::types::{Block, Direction, Line, Point, Quad, Rect};

fn rotate(p: Point, c: f32, s: f32) -> Point {
    Point::new(p.x * c - p.y * s, p.x * s + p.y * c)
}

fn median(mut v: Vec<f32>) -> Option<f32> {
    if v.is_empty() {
        return None;
    }
    v.sort_by(|a, b| a.partial_cmp(b).unwrap());
    Some(v[v.len() / 2])
}

struct Item {
    rect: Rect,
    /// Top to bottom.
    lines: Vec<usize>,
}

struct Page<'a> {
    lines: &'a [Line],
    rects: &'a [Rect],
    items: &'a [Item],
    vertical: bool,
    rtl: bool,
    med_h: f32,
}

pub(crate) fn build_blocks(lines: Vec<Line>) -> Vec<Block> {
    if lines.is_empty() {
        return Vec::new();
    }
    // Dominant angle of horizontal-script lines (vertical lines count as -90).
    let angles: Vec<f32> = lines
        .iter()
        .filter(|l| l.quad.length() > 1.5 * l.quad.thickness() || l.direction == Direction::Ttb)
        .map(|l| {
            let a = l.quad.angle();
            if l.direction == Direction::Ttb { a - std::f32::consts::FRAC_PI_2 } else { a }
        })
        .collect();
    let theta = median(angles).unwrap_or(0.0);
    let (c, s) = ((-theta).cos(), (-theta).sin());
    let lines = merge_fragments(lines, c, s);
    let vertical = lines.iter().filter(|l| l.direction == Direction::Ttb).count() * 2 > lines.len();
    let rtl = lines.iter().filter(|l| l.direction == Direction::Rtl).count() * 2 > lines.len();

    // Deskewed rect per line; for vertical pages transpose so columns become rows.
    // Each line's own length and thickness around its deskewed centre, so
    // residual slant (perspective, curl) does not inflate the boxes.
    let rects: Vec<Rect> = lines
        .iter()
        .map(|l| {
            let cen = rotate(l.quad.center(), c, s);
            let (len, th) = (l.quad.length(), l.quad.thickness());
            let r = if l.direction == Direction::Ttb {
                Rect::new(cen.x - th / 2.0, cen.y - len / 2.0, th, len)
            } else {
                Rect::new(cen.x - len / 2.0, cen.y - th / 2.0, len, th)
            };
            if vertical { Rect::new(r.y, -r.right(), r.height, r.width) } else { r }
        })
        .collect();
    let med_h = median(rects.iter().map(|r| r.height).collect()).unwrap_or(10.0).max(1.0);

    // Group lines into blocks, top to bottom.
    let mut order: Vec<usize> = (0..lines.len()).collect();
    order.sort_by(|&a, &b| rects[a].y.partial_cmp(&rects[b].y).unwrap());
    let cy = |i: usize| rects[i].y + rects[i].height / 2.0;
    // Whether a line well before `i` on its row is over or under `j` too: of a title and its dates,
    // read a pixel higher or lower, it's the title that goes under the block above and has the text
    // below. Not a sentence read in two pieces.
    let first = |i: usize, j: usize| {
        order.iter().any(|&m| {
            let gap = if rtl { rects[m].x - rects[i].right() } else { rects[i].x - rects[m].right() };
            let h = rects[m].height.min(rects[i].height);
            gap > 3.0 * h && (cy(m) - cy(i)).abs() < 0.4 * h && rects[m].right().min(rects[j].right()) > rects[m].x.max(rects[j].x)
        })
    };
    let mut blocks: Vec<Vec<usize>> = Vec::new();
    for &i in &order {
        let ri = rects[i];
        let mut best: Option<(usize, f32)> = None;
        for (bi, b) in blocks.iter().enumerate() {
            let j = *b.last().unwrap();
            let rj = rects[j];
            if lines[i].direction != lines[j].direction {
                continue;
            }
            let (hi, hj) = (ri.height, rj.height);
            if hi.max(hj) / hi.min(hj).max(0.1) > 1.7 {
                continue;
            }
            let h = hi.min(hj);
            let gap = ri.y - rj.bottom();
            if gap < -0.4 * h || gap > 1.0 * h {
                continue;
            }
            let overlap = ri.right().min(rj.right()) - ri.x.max(rj.x);
            let aligned = (ri.x - rj.x).abs() < 1.5 * h || (ri.right() - rj.right()).abs() < 1.5 * h;
            if overlap < 0.3 * ri.width.min(rj.width) && !aligned {
                continue;
            }
            if overlap <= 0.0 {
                continue;
            }
            if first(i, j) || first(j, i) {
                continue;
            }
            if best.is_none_or(|(_, g)| gap < g) {
                best = Some((bi, gap));
            }
        }
        match best {
            Some((bi, _)) => blocks[bi].push(i),
            None => blocks.push(vec![i]),
        }
    }

    let items: Vec<Item> = blocks
        .into_iter()
        .map(|mut b| {
            b.sort_by(|&a, &b| cy(a).partial_cmp(&cy(b)).unwrap());
            Item { rect: b.iter().skip(1).fold(rects[b[0]], |r, &i| r.union(&rects[i])), lines: b }
        })
        .collect();
    let mut idx: Vec<usize> = (0..items.len()).collect();
    let mut ordered = Vec::with_capacity(items.len());
    let mut asides = vec![Vec::new(); lines.len()];
    xy_cut(&Page { lines: &lines, rects: &rects, items: &items, vertical, rtl, med_h }, &mut idx, &mut asides, &mut ordered);
    // A line with others at its right is a block of its own, with them.
    let mut blocks: Vec<Vec<usize>> = Vec::with_capacity(items.len());
    for b in ordered {
        blocks.push(Vec::new());
        for &i in &items[b].lines {
            if asides[i].is_empty() {
                blocks.last_mut().unwrap().push(i);
            } else {
                let mut row = vec![i];
                let mut k = 0;
                while let Some(&i) = row.get(k) {
                    row.extend(&asides[i]);
                    k += 1;
                }
                blocks.extend([row, Vec::new()]);
            }
        }
    }
    blocks.retain(|b| !b.is_empty());

    let mut lines: Vec<Option<Line>> = lines.into_iter().map(Some).collect();
    let (ci, si) = (theta.cos(), theta.sin());
    blocks
        .into_iter()
        .map(|members| {
            // Block quad: deskewed bounds of its lines' corners.
            let pts: Vec<Point> = members.iter().flat_map(|&i| lines[i].as_ref().unwrap().quad.0).map(|p| rotate(p, c, s)).collect();
            let r = Quad([pts[0], pts[0], pts[0], pts[0]]).bounds();
            let r = pts.iter().fold(r, |r, p| r.union(&Rect::new(p.x, p.y, 0.0, 0.0)));
            let quad = Quad::from_rect(r).map(|p| rotate(p, ci, si));
            let mut block_lines: Vec<Line> = members.into_iter().map(|i| lines[i].take().unwrap()).collect();
            mark_hyphens(&mut block_lines);
            let direction = block_lines[0].direction;
            Block { quad, direction, lines: block_lines }
        })
        .collect()
}

/// Join pieces of one visual line that an engine reported separately (wide
/// justified gaps): same row, similar height, a gap narrower than a column
/// gutter.
fn merge_fragments(mut lines: Vec<Line>, c: f32, s: f32) -> Vec<Line> {
    if lines.len() < 2 {
        return lines;
    }
    let frame = |l: &Line| {
        let cen = rotate(l.quad.center(), c, s);
        let (len, th) = (l.quad.length(), l.quad.thickness());
        (cen.x - len / 2.0, cen.x + len / 2.0, cen.y, th)
    };
    loop {
        let mut merged = false;
        let mut order: Vec<usize> = (0..lines.len()).collect();
        order.sort_by(|&a, &b| frame(&lines[a]).0.partial_cmp(&frame(&lines[b]).0).unwrap());
        'outer: for (k, &i) in order.iter().enumerate() {
            if lines[i].direction == Direction::Ttb {
                continue;
            }
            let (_, r0, y0, h0) = frame(&lines[i]);
            for &j in &order[k + 1..] {
                if lines[j].direction != lines[i].direction {
                    continue;
                }
                let (l1, _, y1, h1) = frame(&lines[j]);
                let h = h0.min(h1);
                let gap = l1 - r0;
                if (y0 - y1).abs() < 0.35 * h && h0.max(h1) / h.max(0.1) < 1.4 && gap > -0.3 * h && gap < 1.2 * h {
                    let right = lines.remove(j.max(i));
                    let left = lines.remove(j.min(i));
                    let (first, second) = if left.direction == Direction::Rtl { (right, left) } else { (left, right) };
                    lines.push(join_lines(first, second));
                    merged = true;
                    break 'outer;
                }
            }
        }
        if !merged {
            return lines;
        }
    }
}

/// `a` then `b` in reading order (for RTL, `a` is the right-hand piece).
fn join_lines(a: Line, b: Line) -> Line {
    let rtl = a.direction == Direction::Rtl;
    let off = a.text.chars().count() as u32 + 1;
    let n = (a.text.chars().count() + b.text.chars().count()) as f32;
    let conf = (a.confidence * a.text.chars().count() as f32 + b.confidence * b.text.chars().count() as f32) / n.max(1.0);
    let quad = if rtl {
        Quad([b.quad.0[0], a.quad.0[1], a.quad.0[2], b.quad.0[3]])
    } else {
        Quad([a.quad.0[0], b.quad.0[1], b.quad.0[2], a.quad.0[3]])
    };
    let mut words = a.words;
    words.extend(b.words.into_iter().map(|mut w| {
        w.range = [w.range[0] + off, w.range[1] + off];
        w
    }));
    Line { text: format!("{} {}", a.text, b.text), quad, confidence: conf, direction: a.direction, hyphenated: false, words }
}

fn mark_hyphens(lines: &mut [Line]) {
    for k in 0..lines.len().saturating_sub(1) {
        let mut it = lines[k].text.chars().rev();
        let (last, before) = (it.next(), it.next());
        let next_first = lines[k + 1].text.chars().next();
        if let (Some(h), Some(b), Some(n)) = (last, before, next_first)
            && matches!(h, '-' | '\u{2010}' | '\u{00AD}') && b.is_alphabetic() && n.is_lowercase() {
                lines[k].hyphenated = true;
            }
    }
}

/// Split `idx` into groups along one axis wherever there is a gap wider than `min_gap`.
fn split(items: &[Item], idx: &[usize], x_axis: bool, min_gap: f32) -> Vec<Vec<usize>> {
    let span = |i: usize| {
        let r = items[i].rect;
        if x_axis { (r.x, r.right()) } else { (r.y, r.bottom()) }
    };
    let mut sorted = idx.to_vec();
    sorted.sort_by(|&a, &b| span(a).0.partial_cmp(&span(b).0).unwrap());
    let mut groups: Vec<Vec<usize>> = Vec::new();
    let mut end = f32::MIN;
    for i in sorted {
        let (a, b) = span(i);
        if groups.is_empty() || a - end > min_gap {
            groups.push(vec![i]);
            end = b;
        } else {
            groups.last_mut().unwrap().push(i);
            end = end.max(b);
        }
    }
    groups
}

/// The lines of `idx`'s blocks that have another alone at their right, and that one: a job's title
/// and its dates, a label and its amount. Several under one another go one to a row when they end
/// at one edge, as a column's lines don't. All of a block's or none: beside a column it has none,
/// nor where a line beside a note in the margin goes on below.
fn beside(page: &Page, idx: &[usize]) -> Vec<(usize, usize)> {
    let &Page { lines, rects, items, .. } = page;
    if page.vertical {
        return Vec::new();
    }
    // Where a line starts and ends along the page, mirrored for right to left.
    let span = |i: usize| if page.rtl { (-rects[i].right(), -rects[i].x) } else { (rects[i].x, rects[i].right()) };
    let cy = |i: usize| rects[i].y + rects[i].height / 2.0;
    // A hollow bullet is often read as an "o", an arrow as ">".
    let bullet = |i: usize| {
        let text = lines[i].text.trim_start();
        text.starts_with(['•', '◦', '▪', '●', '■', '·', '-', '–', '*', '>']) || text.strip_prefix("o ").is_some_and(|t| t.starts_with(char::is_uppercase))
    };
    let value = |i: usize| {
        let year = |w: &str| w.len() == 4 && (w.starts_with("19") || w.starts_with("20")) && w.bytes().all(|b| b.is_ascii_digit());
        !lines[i].text.contains(char::is_alphabetic) || lines[i].text.split(|c: char| !c.is_alphanumeric()).any(year)
    };
    let all: Vec<(usize, usize)> = idx.iter().flat_map(|&b| items[b].lines.iter().map(move |&i| (b, i))).collect();
    let mut found: Vec<(usize, usize)> = Vec::new();
    for &b in idx.iter().filter(|&&b| items[b].lines.len() > 1) {
        let ls = &items[b].lines;
        let edge = ls.iter().map(|&i| span(i).1).fold(f32::MIN, f32::max);
        // The line ends on purpose: the next is a bullet, or its first word would have fitted.
        let ends = |i: usize, next: usize| {
            let text = lines[next].text.trim_start();
            let word = text.split_whitespace().next().unwrap_or("").chars().count() + 1;
            let room = rects[next].width * word as f32 / text.chars().count().max(1) as f32;
            bullet(next) || !text.starts_with(char::is_lowercase) && span(i).1 + room + rects[i].height < edge
        };
        // Where in the block, the line at its right, and that one's block.
        let mut pairs: Vec<(usize, usize, usize)> = Vec::new();
        let fits = ls.iter().enumerate().all(|(k, &i)| {
            let h = rects[i].height;
            let mut right = all.iter().filter(|&&(o, j)| o != b && (cy(j) - cy(i)).abs() < 0.4 * h.min(rects[j].height) && span(j).0 >= span(i).1);
            let Some(&(o, j)) = right.next() else { return true };
            // The dates under a place are the job's, not its first point's.
            let point = bullet(i) && pairs.last().is_some_and(|p| p.2 == o);
            pairs.push((k, j, o));
            let stack = &items[o].lines;
            right.next().is_none()
                && !point
                && !found.iter().any(|f| f.1 == j)
                && stack.iter().all(|&m| (span(m).1 - span(stack[0]).1).abs() < 0.25 * h)
                && ls.get(k + 1).is_none_or(|&next| ends(i, next))
        });
        let whole = pairs.chunk_by(|x, y| x.2 == y.2).all(|p| p.len() == items[p[0].2].lines.len());
        // Dates or amounts down a list, or text under each: a letter's date stays out of the
        // address beside it.
        let listed = pairs.len() > 1 && pairs.iter().all(|p| value(p.1));
        let filled = pairs.iter().enumerate().all(|(n, &(k, j, _))| {
            let next = pairs.get(n + 1).map(|p| p.0);
            next == Some(k + 1) || ls[k + 1..next.unwrap_or(ls.len())].iter().any(|&i| bullet(i) || span(i).1 > span(j).0)
        });
        if fits && whole && (listed || filled) {
            found.extend(pairs.iter().map(|p| (ls[p.0], p.1)));
        }
    }
    found
}

/// The blocks of `idx` in reading order. A block read a line at a time with those at its right
/// (`beside`) has them in `asides`, and they're not in `out`.
fn xy_cut(page: &Page, idx: &mut [usize], asides: &mut [Vec<usize>], out: &mut Vec<usize>) {
    let &Page { items, rtl, med_h, .. } = page;
    if idx.len() <= 1 {
        out.extend_from_slice(idx);
        return;
    }
    let cols = split(items, idx, true, 0.5 * med_h);
    let rows = split(items, idx, false, 0.0);
    // Right-hand lines alone make no column. With no gap down or across the page, all are taken in.
    let found = beside(page, idx);
    let aside = |b: usize| found.iter().any(|f| items[b].lines.contains(&f.1));
    let mut take: Vec<usize> = cols.iter().filter(|g| g.iter().all(|&b| aside(b))).flatten().copied().collect();
    if cols.len() == 1 && rows.len() == 1 {
        take = idx.iter().copied().filter(|&b| aside(b)).collect();
    }
    if !take.is_empty() {
        for &(i, j) in found.iter().filter(|f| take.iter().any(|&b| items[b].lines.contains(&f.1))) {
            asides[i].push(j);
        }
        let mut rest: Vec<usize> = idx.iter().copied().filter(|b| !take.contains(b)).collect();
        return xy_cut(page, &mut rest, asides, out);
    }
    let running_text = |g: &Vec<usize>| {
        let lines: usize = g.iter().map(|&i| items[i].lines.len()).sum();
        lines >= 2 * g.len().min(3) && lines >= 3
    };
    let prefer_cols = cols.len() > 1 && cols.iter().filter(|g| running_text(g)).count() >= 2;
    let groups = if prefer_cols {
        cols
    } else if rows.len() > 1 {
        rows
    } else if cols.len() > 1 {
        cols
    } else {
        let mut v = idx.to_vec();
        v.sort_by(|&a, &b| {
            let (ra, rb) = (items[a].rect, items[b].rect);
            let ka = (ra.y / med_h).round();
            let kb = (rb.y / med_h).round();
            ka.partial_cmp(&kb).unwrap().then(if rtl {
                rb.x.partial_cmp(&ra.x).unwrap()
            } else {
                ra.x.partial_cmp(&rb.x).unwrap()
            })
        });
        out.extend(v);
        return;
    };
    let is_cols = groups.len() > 1 && {
        // Column groups are sorted by x; reverse them for right-to-left pages.
        let a = items[groups[0][0]].rect;
        let b = items[groups[1][0]].rect;
        a.right() <= b.x + 0.01 || prefer_cols
    };
    let mut groups = groups;
    if rtl && is_cols && groups.len() > 1 && items[groups[0][0]].rect.x < items[groups[1][0]].rect.x {
        groups.reverse();
    }
    for mut g in groups {
        xy_cut(page, &mut g, asides, out);
    }
}
