# short headers print in the console and in Typst

    Code
      print(.bat_tbl(by = sex, level_headers = "codes", top = top))
    Output
      Item battery by sex
      
                                      Female           Male              
                                  ──────────────  ──────────────         
       Variable                 │  5 + 4     n     5 + 4     n      p    
      ──────────────────────────┼────────────────────────────────────────
       life_sat_health          │  52.9     616    56.1     576    .798  
       life_sat_work            │  49.1     615    50.4     577    .052  
       life_sat_relationships   │  59.8     615    59.4     577    .798  
       life_sat_standard        │  50.9     615    50.1     577    .397  
      
      Note. Percentages are row percentages. Base: respondents who answered the item. Item p-values: Pearson chi-squared test of each item by group. Adjusted for 4 tests (Holm method). 4 = Satisfied; 5 = Very satisfied.

---

    Code
      print(.bat_tbl(level_headers = c(`Very satisfied` = "VS", `Very dissatisfied` = "VD")))
    Output
      Item battery
      
       Variable               │ VD   Dissatisfied  Neutral  Satisfied   VS    n   
      ────────────────────────┼───────────────────────────────────────────────────
       life_sat_health        │ 7.4      14.2       24.0      25.1     29.4  1192 
       life_sat_work          │ 7.6      16.3       26.4      30.3     19.5  1192 
       life_sat_relationships │ 3.1      10.9       26.3      29.7     29.9  1192 
       life_sat_standard      │ 6.4      17.1       26.0      31.5     19.0  1192 
      
      Note. Percentages are row percentages. Base: respondents who answered the item. VD = Very dissatisfied; VS = Very satisfied.

---

    Code
      cat(tinytable::save_tt(tt, output = "typst"), sep = "\n")
    Output
      #show figure: set block(breakable: false)
      #figure( // start preamble figure
        caption: text([Item battery]),
        kind: table, // end preamble figure
      
      block[ // start block
        #set par(justify: false)
      
        #let style-dict = (
          // tinytable style-dict after
          "0_1": 0, "1_1": 0, "2_1": 0, "3_1": 0, "4_1": 0, "0_2": 0, "1_2": 0, "2_2": 0, "3_2": 0, "4_2": 0, "0_3": 0, "1_3": 0, "2_3": 0, "3_3": 0, "4_3": 0, "0_4": 0, "1_4": 0, "2_4": 0, "3_4": 0, "4_4": 0, "0_5": 0, "1_5": 0, "2_5": 0, "3_5": 0, "4_5": 0, "0_6": 0, "1_6": 0, "2_6": 0, "3_6": 0, "4_6": 0, "0_7": 0, "1_7": 0, "2_7": 0, "3_7": 0, "4_7": 0, "0_0": 1, "1_0": 1, "2_0": 1, "3_0": 1, "4_0": 1
        )
      
        #let style-array = ( 
          // tinytable cell style after
          (align: center,),
          (align: left,),
        )
      
        // Helper function to get cell style
        #let get-style(x, y) = {
          let key = str(y) + "_" + str(x)
          if key in style-dict { style-array.at(style-dict.at(key)) } else { none }
        }
      
        #show table.cell: it => {
          if style-array.len() == 0 { return it }
          
          let style = get-style(it.x, it.y)
          if style == none { return it }
          
          let tmp = it
          if ("fontsize" in style) { tmp = text(size: style.fontsize, tmp) }
          if ("color" in style) { tmp = text(fill: style.color, tmp) }
          if ("indent" in style and it.body != []) { tmp = pad(left: style.indent, tmp) }
          if ("underline" in style) { tmp = underline(tmp) }
          if ("italic" in style) { tmp = emph(tmp) }
          if ("bold" in style) { tmp = strong(tmp) }
          if ("mono" in style) { tmp = math.mono(tmp) }
          if ("strikeout" in style) { tmp = strike(tmp) }
          if ("smallcaps" in style) { tmp = smallcaps(tmp) }
          tmp
        }
      
        // tinytable align-figure before
        #let tinytable-coldata = (
          ([Variable], [life\_sat\_health], [life\_sat\_work], [life\_sat\_relationships], [life\_sat\_standard],),
          ([1], [7.4], [7.6], [3.1], [6.4],),
          ([2], [14.2], [16.3], [10.9], [17.1],),
          ([3], [24.0], [26.4], [26.3], [26.0],),
          ([4], [25.1], [30.3], [29.7], [31.5],),
          ([5], [29.4], [19.5], [29.9], [19.0],),
          ([5 \+ 4], [54.4], [49.7], [59.6], [50.5],),
          ([n], [1192], [1192], [1192], [1192],),
        )
      
        #context layout(size => {
          // spicy: each column measured at its place in a table
          let spicy_n = tinytable-coldata.len()
          let spicy_inset = measure(table(columns: 1, stroke: none, table.cell(x: 0, y: 0, []))).width
          let spicy_blank = measure(table(columns: spicy_n, stroke: none, ..range(spicy_n).map(spicy_x => table.cell(x: spicy_x, y: 0, [])))).width
          let spicy_width(spicy_x, spicy_col, spicy_least) = {
            let spicy_t = table(columns: spicy_n, stroke: none, ..spicy_col.enumerate().map(((spicy_k, spicy_cell)) => table.cell(x: spicy_x, y: spicy_k + 0, spicy_cell)))
            measure(if spicy_least { show " ": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_inset
          }
          let tinytable-naturals = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) => spicy_width(spicy_x, spicy_col, false))
          // spicy: a table wider than the space shrinks by the role of its columns
          let spicy_hyphen = false
          let spicy_wide = false
          if tinytable-naturals.sum() > size.width {
            let spicy_nat = tinytable-naturals
            let spicy_floor = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) =>
              calc.min(spicy_width(spicy_x, spicy_col, true), spicy_nat.at(spicy_x)))
            let spicy_two = range(spicy_n).map(spicy_k => (spicy_nat.at(spicy_k) + spicy_floor.at(spicy_k)) / 2)
            let spicy_three = range(spicy_n).map(spicy_k => (spicy_nat.at(spicy_k) + 2 * spicy_floor.at(spicy_k)) / 3)
            let spicy_sum(spicy_cols, spicy_w) = spicy_cols.map(spicy_k => spicy_w.at(spicy_k)).sum(default: 0pt)
            let spicy_fit(spicy_cols, spicy_target, spicy_low, spicy_high) = {
              if spicy_sum(spicy_cols, spicy_high) <= spicy_target {
                return spicy_cols.map(spicy_k => spicy_high.at(spicy_k))
              }
              let spicy_at(spicy_t) = spicy_cols.map(spicy_k =>
                calc.max(spicy_low.at(spicy_k), calc.min(spicy_high.at(spicy_k), spicy_t)))
              let spicy_lo = 0pt
              let spicy_hi = calc.max(..spicy_cols.map(spicy_k => spicy_high.at(spicy_k)))
              for _ in range(30) {
                let spicy_mid = (spicy_lo + spicy_hi) / 2
                if spicy_at(spicy_mid).sum() > spicy_target { spicy_hi = spicy_mid } else { spicy_lo = spicy_mid }
              }
              spicy_at(spicy_lo)
            }
            let spicy_stub = if 1 > 0 and 1 < spicy_n { 1 } else { 0 }
            let spicy_s = range(0, spicy_stub)
            let spicy_d = range(spicy_stub, spicy_n)
            let spicy_room = size.width
            let spicy_three_s = spicy_sum(spicy_s, spicy_three)
            let spicy_two_s = spicy_sum(spicy_s, spicy_two)
            let spicy_floor_s = spicy_sum(spicy_s, spicy_floor)
            let spicy_nat_d = spicy_sum(spicy_d, spicy_nat)
            let spicy_two_d = spicy_sum(spicy_d, spicy_two)
            let spicy_floor_d = spicy_sum(spicy_d, spicy_floor)
            if spicy_room - spicy_nat_d >= spicy_three_s {
              tinytable-naturals = spicy_fit(spicy_s, spicy_room - spicy_nat_d, spicy_three, spicy_nat) + spicy_d.map(spicy_k => spicy_nat.at(spicy_k))
            } else if spicy_room - spicy_two_d >= spicy_three_s {
              let spicy_data = spicy_d.map(spicy_k => spicy_nat.at(spicy_k))
              let spicy_order = range(spicy_d.len()).sorted(key: spicy_i =>
                spicy_two.at(spicy_d.at(spicy_i)) - spicy_nat.at(spicy_d.at(spicy_i)))
              for spicy_i in spicy_order {
                if spicy_room - spicy_data.sum(default: 0pt) >= spicy_three_s { break }
                spicy_data.at(spicy_i) = spicy_two.at(spicy_d.at(spicy_i))
              }
              tinytable-naturals = spicy_fit(spicy_s, spicy_room - spicy_data.sum(default: 0pt), spicy_three, spicy_nat) + spicy_data
            } else if spicy_room - spicy_floor_d >= spicy_two_s {
              tinytable-naturals = spicy_s.map(spicy_k => spicy_two.at(spicy_k)) + spicy_fit(spicy_d, spicy_room - spicy_two_s, spicy_floor, spicy_two)
            } else if spicy_room - spicy_floor_d >= spicy_three_s {
              let spicy_data = spicy_fit(spicy_d, spicy_room - spicy_three_s, spicy_floor, spicy_two)
              tinytable-naturals = spicy_fit(spicy_s, spicy_room - spicy_data.sum(default: 0pt), spicy_three, spicy_two) + spicy_data
            } else if spicy_room - spicy_floor_d >= spicy_floor_s {
              tinytable-naturals = spicy_fit(spicy_s, spicy_room - spicy_floor_d, spicy_floor, spicy_two) + spicy_d.map(spicy_k => spicy_floor.at(spicy_k))
            } else {
              // spicy: steps 6 and 7, no data column under the width of its cells
              let spicy_hyph(spicy_c, spicy_w) = measure(width: spicy_w - spicy_inset, text(hyphenate: true, spicy_c)).width < spicy_w - spicy_inset - 0.01pt
              let spicy_low = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) => {
                let spicy_lo = spicy_inset
                let spicy_hi = spicy_floor.at(spicy_x)
                while spicy_hi - spicy_lo > 0.5pt {
                  let spicy_mid = (spicy_lo + spicy_hi) / 2
                  if spicy_hyph(spicy_col.first(), spicy_mid) { spicy_hi = spicy_mid } else { spicy_lo = spicy_mid }
                }
                calc.min(spicy_floor.at(spicy_x), calc.max(spicy_hi, spicy_width(spicy_x, ([],) + spicy_col.slice(1), false)))
              })
              spicy_hyphen = true
              if spicy_room - spicy_sum(spicy_d, spicy_low) >= spicy_floor_s {
                tinytable-naturals = spicy_s.map(spicy_k => spicy_floor.at(spicy_k)) + spicy_fit(spicy_d, spicy_room - spicy_floor_s, spicy_low, spicy_floor)
              } else {
                tinytable-naturals = spicy_s.map(spicy_k => spicy_floor.at(spicy_k)) + spicy_d.map(spicy_k => spicy_low.at(spicy_k))
                size.width = tinytable-naturals.sum()
                spicy_wide = true
              }
            }
            // spicy: steps 2 to 4, each data column at its narrowest width for its lines
            if spicy_room - spicy_nat_d < spicy_three_s and spicy_room - spicy_floor_d >= spicy_three_s {
              let spicy_height(spicy_k, spicy_w) = measure(table(columns: range(spicy_k).map(_ => 0pt) + (spicy_w,), stroke: none, ..tinytable-coldata.at(spicy_k).enumerate().map(((spicy_i, spicy_cell)) => table.cell(x: spicy_k, y: spicy_i + 0, spicy_cell)))).height
              let spicy_least(spicy_k, spicy_lo, spicy_hi, spicy_h) = {
                if spicy_height(spicy_k, spicy_lo) <= spicy_h { return spicy_lo }
                while spicy_hi - spicy_lo > 0.5pt {
                  let spicy_mid = (spicy_lo + spicy_hi) / 2
                  if spicy_height(spicy_k, spicy_mid) <= spicy_h { spicy_hi = spicy_mid } else { spicy_lo = spicy_mid }
                }
                spicy_hi
              }
              let spicy_next(spicy_k, spicy_w) = {
                let spicy_h = spicy_height(spicy_k, spicy_w) - 1pt
                if spicy_w < spicy_nat.at(spicy_k) and spicy_height(spicy_k, spicy_nat.at(spicy_k)) <= spicy_h { spicy_least(spicy_k, spicy_w, spicy_nat.at(spicy_k), spicy_h) }
              }
              let spicy_w = tinytable-naturals
              for spicy_k in spicy_d.filter(spicy_k => spicy_floor.at(spicy_k) < spicy_w.at(spicy_k) and spicy_w.at(spicy_k) < spicy_nat.at(spicy_k)) {
                spicy_w.at(spicy_k) = spicy_least(spicy_k, spicy_floor.at(spicy_k), spicy_w.at(spicy_k), spicy_height(spicy_k, spicy_w.at(spicy_k)))
              }
              spicy_w = spicy_fit(spicy_s, spicy_room - spicy_sum(spicy_d, spicy_w), spicy_w, spicy_nat) + spicy_d.map(spicy_k => spicy_w.at(spicy_k))
              let spicy_gain = if spicy_sum(spicy_s, spicy_w) < spicy_sum(spicy_s, spicy_nat) { () } else { spicy_d.map(spicy_k => spicy_next(spicy_k, spicy_w.at(spicy_k))) }
              while spicy_gain.len() > 0 {
                let spicy_ok = range(spicy_d.len()).filter(spicy_i => spicy_gain.at(spicy_i) != none and spicy_gain.at(spicy_i) - spicy_w.at(spicy_d.at(spicy_i)) <= spicy_room - spicy_w.sum())
                if spicy_ok.len() == 0 { break }
                let spicy_i = spicy_ok.sorted(key: spicy_i => spicy_gain.at(spicy_i) - spicy_w.at(spicy_d.at(spicy_i))).first()
                spicy_w.at(spicy_d.at(spicy_i)) = spicy_gain.at(spicy_i)
                spicy_gain.at(spicy_i) = spicy_next(spicy_d.at(spicy_i), spicy_gain.at(spicy_i))
              }
              tinytable-naturals = spicy_w
            }
          }
          show table.cell: it => if spicy_hyphen and it.y <= 0 { set text(hyphenate: true); it } else { it }
          show: it => if spicy_wide { align(left, it) } else { it }
          let tinytable-total = calc.min(tinytable-naturals.sum(), size.width)
          block(width: tinytable-total)[
      
        #table( // tinytable table start
          columns: tinytable-naturals.map(w => w.pt() * 1fr),
          stroke: none,
          rows: auto,
          align: (x, y) => {
            let style = get-style(x, y)
            if style != none and "align" in style { style.align } else { left }
          },
          fill: (x, y) => {
            let style = get-style(x, y)
            if style != none and "background" in style { style.background }
          },
       table.hline(y: 1, start: 0, end: 8, stroke: 0.06em),
       table.hline(y: 5, start: 0, end: 8, stroke: 0.06em),
       table.hline(y: 0, start: 0, end: 8, stroke: 0.06em),
          // tinytable lines before
      
          // tinytable header start
          table.header(
            repeat: true,
      [Variable], [1], [2], [3], [4], [5], [5 \+ 4], [n],
          ),
          // tinytable header end
      
          // tinytable cell content after
      [life\_sat\_health], [7.4], [14.2], [24.0], [25.1], [29.4], [54.4], [1192],
      [life\_sat\_work], [7.6], [16.3], [26.4], [30.3], [19.5], [49.7], [1192],
      [life\_sat\_relationships], [3.1], [10.9], [26.3], [29.7], [29.9], [59.6], [1192],
      [life\_sat\_standard], [6.4], [17.1], [26.0], [31.5], [19.0], [50.5], [1192],
      
          // tinytable footer after
      
          table.footer(
            repeat: false,
            // tinytable notes after
          table.cell(align: left, colspan: 8, text(size: 0.9em, [#emph[Note.] Percentages are row percentages. Base: respondents who answered the item. 1 \= Very dissatisfied; 2 \= Dissatisfied; 3 \= Neutral; 4 \= Satisfied; 5 \= Very satisfied.])),
          ),
          
      
        ) // end table
      
        ]
        })
      
        // tinytable align-figure after
      
      ] // end block
      ) // end figure

