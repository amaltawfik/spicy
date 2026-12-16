# the Typst source of a French note opened by the colon lead-in

    Code
      cat(.pt_nbsp(.pt_typst(table_categorical(d, x, by = g, style = spicy_style(
        note_label = "Note:"), output = "tinytable"))))
    Output
      #show figure: set block(breakable: false)
      #figure( // start preamble figure
        caption: text([Tableau des variables catégorielles selon g]),
        kind: table, // end preamble figure
      
      block[ // start block
        #set par(justify: false)
      
        #let style-dict = (
          // tinytable style-dict after
          "0_1": 0, "1_1": 0, "2_1": 0, "3_1": 0, "4_1": 0, "0_2": 0, "1_2": 0, "2_2": 0, "3_2": 0, "4_2": 0, "0_3": 0, "1_3": 0, "2_3": 0, "3_3": 0, "4_3": 0, "0_4": 0, "1_4": 0, "2_4": 0, "3_4": 0, "4_4": 0, "0_5": 0, "1_5": 0, "2_5": 0, "3_5": 0, "4_5": 0, "0_6": 0, "1_6": 0, "2_6": 0, "3_6": 0, "4_6": 0, "0_7": 0, "1_7": 0, "2_7": 0, "3_7": 0, "4_7": 0, "0_8": 0, "1_8": 0, "2_8": 0, "3_8": 0, "4_8": 0, "0_0": 1, "1_0": 1, "2_0": 1, "3_0": 2, "4_0": 2
        )
      
        #let style-array = ( 
          // tinytable cell style after
          (align: center,),
          (align: left,),
          (align: left, indent: 1em,),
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
          ([Variable], [x], [non], [oui]),
          ([n], [], [10], [10]),
          ([%], [], [50,0], [50,0]),
          ([n], [], [13], [#hide[1];7]),
          ([%], [], [65,0], [35,0]),
          ([n], [], [23], [17]),
          ([%], [], [57,5], [42,5]),
          ([p], [0,337], [], []),
          ([φ], [0,15], [], []),
        )
      
        #context layout(size => {
          // spicy: a cell that spans columns is measured with none of them
          let tinytable-coldata = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) => spicy_col.enumerate().map(((spicy_k, spicy_cell)) => {
            if (spicy_x, spicy_k) in ((0, 1),) { [] } else { spicy_cell }
          }))
          // spicy: each column measured at its place in a table
          let spicy_n = tinytable-coldata.len()
          let spicy_inset = measure(table(columns: 1, stroke: none, table.cell(x: 0, y: 0, []))).width
          let spicy_blank = measure(table(columns: spicy_n, stroke: none, ..range(spicy_n).map(spicy_x => table.cell(x: spicy_x, y: 0, [])))).width
          let spicy_width(spicy_x, spicy_col, spicy_least) = {
            let spicy_t = table(columns: spicy_n, stroke: none, ..spicy_col.enumerate().map(((spicy_k, spicy_cell)) => table.cell(x: spicy_x, y: spicy_k + 1, spicy_cell)))
            measure(if spicy_least { show " ": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_inset
          }
          let tinytable-naturals = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) => spicy_width(spicy_x, spicy_col, false))
          // spicy: a column-group label wider than its columns widens them
          let spicy_spans = ((1, 2, 0, [A]), (3, 4, 0, [B]), (5, 6, 0, [Total]),)
          let spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, spicy_least) = {
            let spicy_span = spicy_to - spicy_from + 1
            let spicy_t = table(columns: spicy_n, stroke: none, table.cell(x: spicy_from, y: spicy_row, colspan: spicy_span, spicy_label))
            measure(if spicy_least { show " ": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_span * spicy_inset
          }
          for (spicy_from, spicy_to, spicy_row, spicy_label) in spicy_spans {
            let spicy_span = spicy_to - spicy_from + 1
            let spicy_need = spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, false)
            let spicy_have = tinytable-naturals.slice(spicy_from, spicy_to + 1).sum()
            if spicy_need > spicy_have {
              for k in range(spicy_from, spicy_to + 1) {
                tinytable-naturals.at(k) += (spicy_need - spicy_have) / spicy_span
              }
            }
          }
          // spicy: a table wider than the space shrinks by the role of its columns
          let spicy_hyphen = false
          let spicy_wide = false
          if tinytable-naturals.sum() > size.width {
            let spicy_nat = tinytable-naturals
            let spicy_floor = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) =>
              calc.min(spicy_width(spicy_x, spicy_col, true), spicy_nat.at(spicy_x)))
            for (spicy_from, spicy_to, spicy_row, spicy_label) in spicy_spans {
              let spicy_span = spicy_to - spicy_from + 1
              let spicy_need = spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, true)
              let spicy_have = spicy_floor.slice(spicy_from, spicy_to + 1).sum()
              if spicy_need > spicy_have {
                for k in range(spicy_from, spicy_to + 1) {
                  spicy_floor.at(k) = calc.min(spicy_nat.at(k), spicy_floor.at(k) + (spicy_need - spicy_have) / spicy_span)
                }
              }
            }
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
              let spicy_height(spicy_k, spicy_w) = measure(table(columns: range(spicy_k).map(_ => 0pt) + (spicy_w,), stroke: none, ..tinytable-coldata.at(spicy_k).enumerate().map(((spicy_i, spicy_cell)) => table.cell(x: spicy_k, y: spicy_i + 1, spicy_cell)))).height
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
          show table.cell: it => if spicy_hyphen and it.y <= 1 { set text(hyphenate: true); it } else { it }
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
       table.hline(y: 1, start: 1, end: 7, stroke: 0.06em),
       table.hline(y: 2, start: 0, end: 9, stroke: 0.06em),
       table.hline(y: 5, start: 0, end: 9, stroke: 0.06em),
       table.hline(y: 0, start: 0, end: 9, stroke: 0.06em),
          // tinytable lines before
      
          // tinytable header start
          table.header(
            repeat: true,
      [ ], table.cell(colspan: 2, align: center)[A], table.cell(colspan: 2, align: center)[B], table.cell(colspan: 2, align: center)[Total], [ ], [ ],
      [Variable], [n], [%], [n], [%], [n], [%], [p], [φ],
          ),
          // tinytable header end
      
          // tinytable cell content after
      table.cell(colspan: 7)[x], [0,337], [0,15],
      [non], [10], [50,0], [13], [65,0], [23], [57,5], [], [],
      [oui], [10], [50,0], [#hide[1];7], [35,0], [17], [42,5], [], [],
      
          // tinytable footer after
      
          table.footer(
            repeat: false,
            // tinytable notes after
          table.cell(align: left, colspan: 9, text(size: 0.9em, [#emph[Note<U+00A0>:] N<U+00A0>\=<U+00A0>40<U+00A0>: A (n<U+00A0>\=<U+00A0>20), B (n<U+00A0>\=<U+00A0>20). Pourcentages en colonne. Valeur<U+00A0>p<U+00A0>: test du khi\-deux de Pearson.])),
          ),
          
      
        ) // end table
      
        ]
        })
      
        // tinytable align-figure after
      
      ] // end block
      ) // end figure

# the Typst source of a note that defines every abbreviation

    Code
      cat(.pt_nbsp(.pt_typst(table_continuous_lm(d, y, by = g, effect_size = "omega2",
        style = spicy_style(abbreviations = "all"), output = "tinytable"))))
    Output
      #show figure: set block(breakable: false)
      #figure( // start preamble figure
        caption: text([Variables dépendantes continues selon g]),
        kind: table, // end preamble figure
      
      block[ // start block
        #set par(justify: false)
      
        #let style-dict = (
          // tinytable style-dict after
          "0_1": 0, "1_1": 0, "2_1": 0, "0_2": 0, "1_2": 0, "2_2": 0, "0_3": 0, "1_3": 0, "2_3": 0, "0_4": 0, "1_4": 0, "2_4": 0, "0_5": 0, "1_5": 0, "2_5": 0, "0_6": 0, "1_6": 0, "2_6": 0, "0_7": 0, "1_7": 0, "2_7": 0, "0_0": 1, "1_0": 1, "2_0": 1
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
          ([Variable], [y]),
          ([A], [53,46]),
          ([B], [48,80]),
          ([C], [44,73]),
          ([p], [0,216]),
          ([R²], [0,11]),
          ([ω²], [0,04]),
          ([n], [30]),
        )
      
        #context layout(size => {
          // spicy: each column measured at its place in a table
          let spicy_n = tinytable-coldata.len()
          let spicy_inset = measure(table(columns: 1, stroke: none, table.cell(x: 0, y: 0, []))).width
          let spicy_blank = measure(table(columns: spicy_n, stroke: none, ..range(spicy_n).map(spicy_x => table.cell(x: spicy_x, y: 0, [])))).width
          let spicy_width(spicy_x, spicy_col, spicy_least) = {
            let spicy_t = table(columns: spicy_n, stroke: none, ..spicy_col.enumerate().map(((spicy_k, spicy_cell)) => table.cell(x: spicy_x, y: spicy_k + 1, spicy_cell)))
            measure(if spicy_least { show " ": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_inset
          }
          let tinytable-naturals = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) => spicy_width(spicy_x, spicy_col, false))
          // spicy: a column-group label wider than its columns widens them
          let spicy_spans = ((1, 3, 0, [M]),)
          let spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, spicy_least) = {
            let spicy_span = spicy_to - spicy_from + 1
            let spicy_t = table(columns: spicy_n, stroke: none, table.cell(x: spicy_from, y: spicy_row, colspan: spicy_span, spicy_label))
            measure(if spicy_least { show " ": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_span * spicy_inset
          }
          for (spicy_from, spicy_to, spicy_row, spicy_label) in spicy_spans {
            let spicy_span = spicy_to - spicy_from + 1
            let spicy_need = spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, false)
            let spicy_have = tinytable-naturals.slice(spicy_from, spicy_to + 1).sum()
            if spicy_need > spicy_have {
              for k in range(spicy_from, spicy_to + 1) {
                tinytable-naturals.at(k) += (spicy_need - spicy_have) / spicy_span
              }
            }
          }
          // spicy: a table wider than the space shrinks by the role of its columns
          let spicy_hyphen = false
          let spicy_wide = false
          if tinytable-naturals.sum() > size.width {
            let spicy_nat = tinytable-naturals
            let spicy_floor = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) =>
              calc.min(spicy_width(spicy_x, spicy_col, true), spicy_nat.at(spicy_x)))
            for (spicy_from, spicy_to, spicy_row, spicy_label) in spicy_spans {
              let spicy_span = spicy_to - spicy_from + 1
              let spicy_need = spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, true)
              let spicy_have = spicy_floor.slice(spicy_from, spicy_to + 1).sum()
              if spicy_need > spicy_have {
                for k in range(spicy_from, spicy_to + 1) {
                  spicy_floor.at(k) = calc.min(spicy_nat.at(k), spicy_floor.at(k) + (spicy_need - spicy_have) / spicy_span)
                }
              }
            }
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
              let spicy_height(spicy_k, spicy_w) = measure(table(columns: range(spicy_k).map(_ => 0pt) + (spicy_w,), stroke: none, ..tinytable-coldata.at(spicy_k).enumerate().map(((spicy_i, spicy_cell)) => table.cell(x: spicy_k, y: spicy_i + 1, spicy_cell)))).height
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
          show table.cell: it => if spicy_hyphen and it.y <= 1 { set text(hyphenate: true); it } else { it }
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
       table.hline(y: 1, start: 1, end: 4, stroke: 0.06em),
       table.hline(y: 2, start: 0, end: 8, stroke: 0.06em),
       table.hline(y: 3, start: 0, end: 8, stroke: 0.06em),
       table.hline(y: 0, start: 0, end: 8, stroke: 0.06em),
          // tinytable lines before
      
          // tinytable header start
          table.header(
            repeat: true,
      [ ], table.cell(colspan: 3, align: center)[M], [ ], [ ], [ ], [ ],
      [Variable], [A], [B], [C], [p], [R²], [ω²], [n],
          ),
          // tinytable header end
      
          // tinytable cell content after
      [y], [53,46], [48,80], [44,73], [0,216], [0,11], [0,04], [30],
      
          // tinytable footer after
      
          table.footer(
            repeat: false,
            // tinytable notes after
          table.cell(align: left, colspan: 8, text(size: 0.9em, [#emph[Note.] N<U+00A0>\=<U+00A0>30<U+00A0>: A (n<U+00A0>\=<U+00A0>10), B (n<U+00A0>\=<U+00A0>10), C (n<U+00A0>\=<U+00A0>10). Valeur<U+00A0>p<U+00A0>: test F issu du modèle linéaire. M<U+00A0>\=<U+00A0>moyenne<U+00A0>; R²<U+00A0>\=<U+00A0>coefficient de détermination<U+00A0>; ω²<U+00A0>\=<U+00A0>oméga\-carré.])),
          ),
          
      
        ) // end table
      
        ]
        })
      
        // tinytable align-figure after
      
      ] // end block
      ) // end figure

# the Typst source of a table with a long level label

    Code
      cat(.pt_typst(table_categorical(.pt_long_level(), parents, by = grp, output = "tinytable")))
    Output
      #show figure: set block(breakable: false)
      #figure( // start preamble figure
        caption: text([Categorical table by grp]),
        kind: table, // end preamble figure
      
      block[ // start block
        #set par(justify: false)
      
        #let style-dict = (
          // tinytable style-dict after
          "0_1": 0, "1_1": 0, "2_1": 0, "3_1": 0, "4_1": 0, "0_2": 0, "1_2": 0, "2_2": 0, "3_2": 0, "4_2": 0, "0_3": 0, "1_3": 0, "2_3": 0, "3_3": 0, "4_3": 0, "0_4": 0, "1_4": 0, "2_4": 0, "3_4": 0, "4_4": 0, "0_5": 0, "1_5": 0, "2_5": 0, "3_5": 0, "4_5": 0, "0_6": 0, "1_6": 0, "2_6": 0, "3_6": 0, "4_6": 0, "0_7": 0, "1_7": 0, "2_7": 0, "3_7": 0, "4_7": 0, "0_8": 0, "1_8": 0, "2_8": 0, "3_8": 0, "4_8": 0, "0_0": 1, "1_0": 1, "2_0": 1, "3_0": 2, "4_0": 2
        )
      
        #let style-array = ( 
          // tinytable cell style after
          (align: center,),
          (align: left,),
          (align: left, indent: 1em,),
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
          ([Variable], [parents], [At least one parent holds a university degree], [None]),
          ([n], [], [14], [#hide[1];6]),
          ([%], [], [70.0], [30.0]),
          ([n], [], [10], [10]),
          ([%], [], [50.0], [50.0]),
          ([n], [], [24], [16]),
          ([%], [], [60.0], [40.0]),
          ([p], [.197], [], []),
          ([φ], [.20], [], []),
        )
      
        #context layout(size => {
          // spicy: a cell that spans columns is measured with none of them
          let tinytable-coldata = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) => spicy_col.enumerate().map(((spicy_k, spicy_cell)) => {
            if (spicy_x, spicy_k) in ((0, 1),) { [] } else { spicy_cell }
          }))
          // spicy: each column measured at its place in a table
          let spicy_n = tinytable-coldata.len()
          let spicy_inset = measure(table(columns: 1, stroke: none, table.cell(x: 0, y: 0, []))).width
          let spicy_blank = measure(table(columns: spicy_n, stroke: none, ..range(spicy_n).map(spicy_x => table.cell(x: spicy_x, y: 0, [])))).width
          let spicy_width(spicy_x, spicy_col, spicy_least) = {
            let spicy_t = table(columns: spicy_n, stroke: none, ..spicy_col.enumerate().map(((spicy_k, spicy_cell)) => table.cell(x: spicy_x, y: spicy_k + 1, spicy_cell)))
            measure(if spicy_least { show " ": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_inset
          }
          let tinytable-naturals = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) => spicy_width(spicy_x, spicy_col, false))
          // spicy: a column-group label wider than its columns widens them
          let spicy_spans = ((1, 2, 0, [A]), (3, 4, 0, [B]), (5, 6, 0, [Total]),)
          let spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, spicy_least) = {
            let spicy_span = spicy_to - spicy_from + 1
            let spicy_t = table(columns: spicy_n, stroke: none, table.cell(x: spicy_from, y: spicy_row, colspan: spicy_span, spicy_label))
            measure(if spicy_least { show " ": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_span * spicy_inset
          }
          for (spicy_from, spicy_to, spicy_row, spicy_label) in spicy_spans {
            let spicy_span = spicy_to - spicy_from + 1
            let spicy_need = spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, false)
            let spicy_have = tinytable-naturals.slice(spicy_from, spicy_to + 1).sum()
            if spicy_need > spicy_have {
              for k in range(spicy_from, spicy_to + 1) {
                tinytable-naturals.at(k) += (spicy_need - spicy_have) / spicy_span
              }
            }
          }
          // spicy: a table wider than the space shrinks by the role of its columns
          let spicy_hyphen = false
          let spicy_wide = false
          if tinytable-naturals.sum() > size.width {
            let spicy_nat = tinytable-naturals
            let spicy_floor = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) =>
              calc.min(spicy_width(spicy_x, spicy_col, true), spicy_nat.at(spicy_x)))
            for (spicy_from, spicy_to, spicy_row, spicy_label) in spicy_spans {
              let spicy_span = spicy_to - spicy_from + 1
              let spicy_need = spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, true)
              let spicy_have = spicy_floor.slice(spicy_from, spicy_to + 1).sum()
              if spicy_need > spicy_have {
                for k in range(spicy_from, spicy_to + 1) {
                  spicy_floor.at(k) = calc.min(spicy_nat.at(k), spicy_floor.at(k) + (spicy_need - spicy_have) / spicy_span)
                }
              }
            }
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
              let spicy_height(spicy_k, spicy_w) = measure(table(columns: range(spicy_k).map(_ => 0pt) + (spicy_w,), stroke: none, ..tinytable-coldata.at(spicy_k).enumerate().map(((spicy_i, spicy_cell)) => table.cell(x: spicy_k, y: spicy_i + 1, spicy_cell)))).height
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
          show table.cell: it => if spicy_hyphen and it.y <= 1 { set text(hyphenate: true); it } else { it }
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
       table.hline(y: 1, start: 1, end: 7, stroke: 0.06em),
       table.hline(y: 2, start: 0, end: 9, stroke: 0.06em),
       table.hline(y: 5, start: 0, end: 9, stroke: 0.06em),
       table.hline(y: 0, start: 0, end: 9, stroke: 0.06em),
          // tinytable lines before
      
          // tinytable header start
          table.header(
            repeat: true,
      [ ], table.cell(colspan: 2, align: center)[A], table.cell(colspan: 2, align: center)[B], table.cell(colspan: 2, align: center)[Total], [ ], [ ],
      [Variable], [n], [%], [n], [%], [n], [%], [p], [φ],
          ),
          // tinytable header end
      
          // tinytable cell content after
      table.cell(colspan: 7)[parents], [.197], [.20],
      [At least one parent holds a university degree], [14], [70.0], [10], [50.0], [24], [60.0], [], [],
      [None], [#hide[1];6], [30.0], [10], [50.0], [16], [40.0], [], [],
      
          // tinytable footer after
      
          table.footer(
            repeat: false,
            // tinytable notes after
          table.cell(align: left, colspan: 9, text(size: 0.9em, [#emph[Note.] N \= 40: A (n \= 20), B (n \= 20). Percentages are column percentages. P\-value: Pearson chi\-squared test.])),
          ),
          
      
        ) // end table
      
        ]
        })
      
        // tinytable align-figure after
      
      ] // end block
      ) // end figure

# the Typst source of a table whose variable label spans its groups

    Code
      cat(.pt_typst(table_categorical(.pt_long_group(), parents, by = grp, labels = c(
        parents = .pt_group_label), output = "tinytable")))
    Output
      #show figure: set block(breakable: false)
      #figure( // start preamble figure
        caption: text([Categorical table by grp]),
        kind: table, // end preamble figure
      
      block[ // start block
        #set par(justify: false)
      
        #let style-dict = (
          // tinytable style-dict after
          "0_1": 0, "1_1": 0, "2_1": 0, "3_1": 0, "4_1": 0, "0_2": 0, "1_2": 0, "2_2": 0, "3_2": 0, "4_2": 0, "0_3": 0, "1_3": 0, "2_3": 0, "3_3": 0, "4_3": 0, "0_4": 0, "1_4": 0, "2_4": 0, "3_4": 0, "4_4": 0, "0_5": 0, "1_5": 0, "2_5": 0, "3_5": 0, "4_5": 0, "0_6": 0, "1_6": 0, "2_6": 0, "3_6": 0, "4_6": 0, "0_7": 0, "1_7": 0, "2_7": 0, "3_7": 0, "4_7": 0, "0_8": 0, "1_8": 0, "2_8": 0, "3_8": 0, "4_8": 0, "0_0": 1, "1_0": 1, "2_0": 1, "3_0": 2, "4_0": 2
        )
      
        #let style-array = ( 
          // tinytable cell style after
          (align: center,),
          (align: left,),
          (align: left, indent: 1em,),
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
          ([Variable], [Parents holding a university degree], [At least one], [None]),
          ([n], [], [14], [#hide[1];6]),
          ([%], [], [70.0], [30.0]),
          ([n], [], [10], [10]),
          ([%], [], [50.0], [50.0]),
          ([n], [], [24], [16]),
          ([%], [], [60.0], [40.0]),
          ([p], [.197], [], []),
          ([φ], [.20], [], []),
        )
      
        #context layout(size => {
          // spicy: a cell that spans columns is measured with none of them
          let tinytable-coldata = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) => spicy_col.enumerate().map(((spicy_k, spicy_cell)) => {
            if (spicy_x, spicy_k) in ((0, 1),) { [] } else { spicy_cell }
          }))
          // spicy: each column measured at its place in a table
          let spicy_n = tinytable-coldata.len()
          let spicy_inset = measure(table(columns: 1, stroke: none, table.cell(x: 0, y: 0, []))).width
          let spicy_blank = measure(table(columns: spicy_n, stroke: none, ..range(spicy_n).map(spicy_x => table.cell(x: spicy_x, y: 0, [])))).width
          let spicy_width(spicy_x, spicy_col, spicy_least) = {
            let spicy_t = table(columns: spicy_n, stroke: none, ..spicy_col.enumerate().map(((spicy_k, spicy_cell)) => table.cell(x: spicy_x, y: spicy_k + 1, spicy_cell)))
            measure(if spicy_least { show " ": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_inset
          }
          let tinytable-naturals = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) => spicy_width(spicy_x, spicy_col, false))
          // spicy: a column-group label wider than its columns widens them
          let spicy_spans = ((1, 2, 0, [A]), (3, 4, 0, [B]), (5, 6, 0, [Total]),)
          let spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, spicy_least) = {
            let spicy_span = spicy_to - spicy_from + 1
            let spicy_t = table(columns: spicy_n, stroke: none, table.cell(x: spicy_from, y: spicy_row, colspan: spicy_span, spicy_label))
            measure(if spicy_least { show " ": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_span * spicy_inset
          }
          for (spicy_from, spicy_to, spicy_row, spicy_label) in spicy_spans {
            let spicy_span = spicy_to - spicy_from + 1
            let spicy_need = spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, false)
            let spicy_have = tinytable-naturals.slice(spicy_from, spicy_to + 1).sum()
            if spicy_need > spicy_have {
              for k in range(spicy_from, spicy_to + 1) {
                tinytable-naturals.at(k) += (spicy_need - spicy_have) / spicy_span
              }
            }
          }
          // spicy: a table wider than the space shrinks by the role of its columns
          let spicy_hyphen = false
          let spicy_wide = false
          if tinytable-naturals.sum() > size.width {
            let spicy_nat = tinytable-naturals
            let spicy_floor = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) =>
              calc.min(spicy_width(spicy_x, spicy_col, true), spicy_nat.at(spicy_x)))
            for (spicy_from, spicy_to, spicy_row, spicy_label) in spicy_spans {
              let spicy_span = spicy_to - spicy_from + 1
              let spicy_need = spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, true)
              let spicy_have = spicy_floor.slice(spicy_from, spicy_to + 1).sum()
              if spicy_need > spicy_have {
                for k in range(spicy_from, spicy_to + 1) {
                  spicy_floor.at(k) = calc.min(spicy_nat.at(k), spicy_floor.at(k) + (spicy_need - spicy_have) / spicy_span)
                }
              }
            }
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
              let spicy_height(spicy_k, spicy_w) = measure(table(columns: range(spicy_k).map(_ => 0pt) + (spicy_w,), stroke: none, ..tinytable-coldata.at(spicy_k).enumerate().map(((spicy_i, spicy_cell)) => table.cell(x: spicy_k, y: spicy_i + 1, spicy_cell)))).height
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
          show table.cell: it => if spicy_hyphen and it.y <= 1 { set text(hyphenate: true); it } else { it }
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
       table.hline(y: 1, start: 1, end: 7, stroke: 0.06em),
       table.hline(y: 2, start: 0, end: 9, stroke: 0.06em),
       table.hline(y: 5, start: 0, end: 9, stroke: 0.06em),
       table.hline(y: 0, start: 0, end: 9, stroke: 0.06em),
          // tinytable lines before
      
          // tinytable header start
          table.header(
            repeat: true,
      [ ], table.cell(colspan: 2, align: center)[A], table.cell(colspan: 2, align: center)[B], table.cell(colspan: 2, align: center)[Total], [ ], [ ],
      [Variable], [n], [%], [n], [%], [n], [%], [p], [φ],
          ),
          // tinytable header end
      
          // tinytable cell content after
      table.cell(colspan: 7)[Parents holding a university degree], [.197], [.20],
      [At least one], [14], [70.0], [10], [50.0], [24], [60.0], [], [],
      [None], [#hide[1];6], [30.0], [10], [50.0], [16], [40.0], [], [],
      
          // tinytable footer after
      
          table.footer(
            repeat: false,
            // tinytable notes after
          table.cell(align: left, colspan: 9, text(size: 0.9em, [#emph[Note.] N \= 40: A (n \= 20), B (n \= 20). Percentages are column percentages. P\-value: Pearson chi\-squared test.])),
          ),
          
      
        ) // end table
      
        ]
        })
      
        // tinytable align-figure after
      
      ] // end block
      ) // end figure

# the Typst source of a difference column, its order in the note

    Code
      cat(.pt_typst(table_continuous_lm(d, y, by = g, ci = FALSE, r2 = "none",
        show_n = FALSE, output = "tinytable")))
    Output
      #show figure: set block(breakable: false)
      #figure( // start preamble figure
        caption: text([Continuous outcomes by g]),
        kind: table, // end preamble figure
      
      block[ // start block
        #set par(justify: false)
      
        #let style-dict = (
          // tinytable style-dict after
          "0_1": 0, "1_1": 0, "2_1": 0, "0_2": 0, "1_2": 0, "2_2": 0, "0_3": 0, "1_3": 0, "2_3": 0, "0_4": 0, "1_4": 0, "2_4": 0, "0_0": 1, "1_0": 1, "2_0": 1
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
          ([Variable], [y]),
          ([A], [55.40]),
          ([B], [48.30]),
          ([Δ], [−7.10]),
          ([p], [.237]),
        )
      
        #context layout(size => {
          // spicy: each column measured at its place in a table
          let spicy_n = tinytable-coldata.len()
          let spicy_inset = measure(table(columns: 1, stroke: none, table.cell(x: 0, y: 0, []))).width
          let spicy_blank = measure(table(columns: spicy_n, stroke: none, ..range(spicy_n).map(spicy_x => table.cell(x: spicy_x, y: 0, [])))).width
          let spicy_width(spicy_x, spicy_col, spicy_least) = {
            let spicy_t = table(columns: spicy_n, stroke: none, ..spicy_col.enumerate().map(((spicy_k, spicy_cell)) => table.cell(x: spicy_x, y: spicy_k + 1, spicy_cell)))
            measure(if spicy_least { show " ": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_inset
          }
          let tinytable-naturals = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) => spicy_width(spicy_x, spicy_col, false))
          // spicy: a column-group label wider than its columns widens them
          let spicy_spans = ((1, 2, 0, [M]),)
          let spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, spicy_least) = {
            let spicy_span = spicy_to - spicy_from + 1
            let spicy_t = table(columns: spicy_n, stroke: none, table.cell(x: spicy_from, y: spicy_row, colspan: spicy_span, spicy_label))
            measure(if spicy_least { show " ": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_span * spicy_inset
          }
          for (spicy_from, spicy_to, spicy_row, spicy_label) in spicy_spans {
            let spicy_span = spicy_to - spicy_from + 1
            let spicy_need = spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, false)
            let spicy_have = tinytable-naturals.slice(spicy_from, spicy_to + 1).sum()
            if spicy_need > spicy_have {
              for k in range(spicy_from, spicy_to + 1) {
                tinytable-naturals.at(k) += (spicy_need - spicy_have) / spicy_span
              }
            }
          }
          // spicy: a table wider than the space shrinks by the role of its columns
          let spicy_hyphen = false
          let spicy_wide = false
          if tinytable-naturals.sum() > size.width {
            let spicy_nat = tinytable-naturals
            let spicy_floor = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) =>
              calc.min(spicy_width(spicy_x, spicy_col, true), spicy_nat.at(spicy_x)))
            for (spicy_from, spicy_to, spicy_row, spicy_label) in spicy_spans {
              let spicy_span = spicy_to - spicy_from + 1
              let spicy_need = spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, true)
              let spicy_have = spicy_floor.slice(spicy_from, spicy_to + 1).sum()
              if spicy_need > spicy_have {
                for k in range(spicy_from, spicy_to + 1) {
                  spicy_floor.at(k) = calc.min(spicy_nat.at(k), spicy_floor.at(k) + (spicy_need - spicy_have) / spicy_span)
                }
              }
            }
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
              let spicy_height(spicy_k, spicy_w) = measure(table(columns: range(spicy_k).map(_ => 0pt) + (spicy_w,), stroke: none, ..tinytable-coldata.at(spicy_k).enumerate().map(((spicy_i, spicy_cell)) => table.cell(x: spicy_k, y: spicy_i + 1, spicy_cell)))).height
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
          show table.cell: it => if spicy_hyphen and it.y <= 1 { set text(hyphenate: true); it } else { it }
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
       table.hline(y: 1, start: 1, end: 3, stroke: 0.06em),
       table.hline(y: 2, start: 0, end: 5, stroke: 0.06em),
       table.hline(y: 3, start: 0, end: 5, stroke: 0.06em),
       table.hline(y: 0, start: 0, end: 5, stroke: 0.06em),
          // tinytable lines before
      
          // tinytable header start
          table.header(
            repeat: true,
      [ ], table.cell(colspan: 2, align: center)[M], [ ], [ ],
      [Variable], [A], [B], [Δ], [p],
          ),
          // tinytable header end
      
          // tinytable cell content after
      [y], [55.40], [48.30], [−7.10], [.237],
      
          // tinytable footer after
      
          table.footer(
            repeat: false,
            // tinytable notes after
          table.cell(align: left, colspan: 5, text(size: 0.9em, [#emph[Note.] N \= 20: A (n \= 10), B (n \= 10). P\-value: t\-test from the linear model. Δ \= B − A.])),
          ),
          
      
        ) // end table
      
        ]
        })
      
        // tinytable align-figure after
      
      ] // end block
      ) // end figure

# the Typst source of decked heads, M over the groups and the difference alone

    Code
      cat(.pt_typst(.pt_decked(output = "tinytable")))
    Output
      #show figure: set block(breakable: false)
      #figure( // start preamble figure
        caption: text([Continuous outcomes by smoking]),
        kind: table, // end preamble figure
      
      block[ // start block
        #set par(justify: false)
      
        #let style-dict = (
          // tinytable style-dict after
          "0_1": 0, "1_1": 0, "2_1": 0, "3_1": 0, "0_2": 0, "1_2": 0, "2_2": 0, "3_2": 0, "0_3": 0, "1_3": 0, "2_3": 0, "3_3": 0, "0_4": 0, "1_4": 0, "2_4": 0, "3_4": 0, "0_5": 0, "1_5": 0, "2_5": 0, "3_5": 0, "0_6": 0, "1_6": 0, "2_6": 0, "3_6": 0, "0_7": 0, "1_7": 0, "2_7": 0, "3_7": 0, "0_8": 0, "1_8": 0, "2_8": 0, "3_8": 0, "0_0": 1, "1_0": 1, "2_0": 1, "3_0": 1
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
          ([Variable], [Well\-being score (WHO\-5 index)], [Perceived stress, PSS\-10 score]),
          ([Never smoker], [58.05], [19.38]),
          ([Current smoker], [65.96], [16.13]),
          ([Δ], [#hide[−];7.91], [−3.26]),
          ([LL], [#hide[−];2.38], [−5.45]),
          ([UL], [13.44], [−1.06]),
          ([p], [.006], [.004]),
          ([R²], [0.09], [0.10]),
          ([n], [80], [80]),
        )
      
        #context layout(size => {
          // spicy: each column measured at its place in a table
          let spicy_n = tinytable-coldata.len()
          let spicy_inset = measure(table(columns: 1, stroke: none, table.cell(x: 0, y: 0, []))).width
          let spicy_blank = measure(table(columns: spicy_n, stroke: none, ..range(spicy_n).map(spicy_x => table.cell(x: spicy_x, y: 0, [])))).width
          let spicy_width(spicy_x, spicy_col, spicy_least) = {
            let spicy_t = table(columns: spicy_n, stroke: none, ..spicy_col.enumerate().map(((spicy_k, spicy_cell)) => table.cell(x: spicy_x, y: spicy_k + 1, spicy_cell)))
            measure(if spicy_least { show " ": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_inset
          }
          let tinytable-naturals = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) => spicy_width(spicy_x, spicy_col, false))
          // spicy: a column-group label wider than its columns widens them
          let spicy_spans = ((1, 2, 0, [M]), (4, 5, 0, [95% CI]),)
          let spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, spicy_least) = {
            let spicy_span = spicy_to - spicy_from + 1
            let spicy_t = table(columns: spicy_n, stroke: none, table.cell(x: spicy_from, y: spicy_row, colspan: spicy_span, spicy_label))
            measure(if spicy_least { show " ": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_span * spicy_inset
          }
          for (spicy_from, spicy_to, spicy_row, spicy_label) in spicy_spans {
            let spicy_span = spicy_to - spicy_from + 1
            let spicy_need = spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, false)
            let spicy_have = tinytable-naturals.slice(spicy_from, spicy_to + 1).sum()
            if spicy_need > spicy_have {
              for k in range(spicy_from, spicy_to + 1) {
                tinytable-naturals.at(k) += (spicy_need - spicy_have) / spicy_span
              }
            }
          }
          // spicy: a table wider than the space shrinks by the role of its columns
          let spicy_hyphen = false
          let spicy_wide = false
          if tinytable-naturals.sum() > size.width {
            let spicy_nat = tinytable-naturals
            let spicy_floor = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) =>
              calc.min(spicy_width(spicy_x, spicy_col, true), spicy_nat.at(spicy_x)))
            for (spicy_from, spicy_to, spicy_row, spicy_label) in spicy_spans {
              let spicy_span = spicy_to - spicy_from + 1
              let spicy_need = spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, true)
              let spicy_have = spicy_floor.slice(spicy_from, spicy_to + 1).sum()
              if spicy_need > spicy_have {
                for k in range(spicy_from, spicy_to + 1) {
                  spicy_floor.at(k) = calc.min(spicy_nat.at(k), spicy_floor.at(k) + (spicy_need - spicy_have) / spicy_span)
                }
              }
            }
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
              let spicy_height(spicy_k, spicy_w) = measure(table(columns: range(spicy_k).map(_ => 0pt) + (spicy_w,), stroke: none, ..tinytable-coldata.at(spicy_k).enumerate().map(((spicy_i, spicy_cell)) => table.cell(x: spicy_k, y: spicy_i + 1, spicy_cell)))).height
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
          show table.cell: it => if spicy_hyphen and it.y <= 1 { set text(hyphenate: true); it } else { it }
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
       table.hline(y: 1, start: 1, end: 3, stroke: 0.06em), table.hline(y: 1, start: 4, end: 6, stroke: 0.06em),
       table.hline(y: 2, start: 0, end: 9, stroke: 0.06em),
       table.hline(y: 4, start: 0, end: 9, stroke: 0.06em),
       table.hline(y: 0, start: 0, end: 9, stroke: 0.06em),
          // tinytable lines before
      
          // tinytable header start
          table.header(
            repeat: true,
      [ ], table.cell(colspan: 2, align: center)[M], [ ], table.cell(colspan: 2, align: center)[95% CI], [ ], [ ], [ ],
      [Variable], [Never smoker], [Current smoker], [Δ], [LL], [UL], [p], [R²], [n],
          ),
          // tinytable header end
      
          // tinytable cell content after
      [Well\-being score (WHO\-5 index)], [58.05], [65.96], [#hide[−];7.91], [#hide[−];2.38], [13.44], [.006], [0.09], [80],
      [Perceived stress, PSS\-10 score], [19.38], [16.13], [−3.26], [−5.45], [−1.06], [.004], [0.10], [80],
      
          // tinytable footer after
      
          table.footer(
            repeat: false,
            // tinytable notes after
          table.cell(align: left, colspan: 9, text(size: 0.9em, [#emph[Note.] N \= 80: Never smoker (n \= 40), Current smoker (n \= 40). P\-values: t\-test from the linear model. Δ \= Current smoker − Never smoker. CI \= confidence interval; LL \= lower limit; UL \= upper limit.])),
          ),
          
      
        ) // end table
      
        ]
        })
      
        // tinytable align-figure after
      
      ] // end block
      ) // end figure

# the Typst source of an association measure headed by its symbol

    Code
      cat(.pt_typst(table_categorical(d, x, by = g, assoc_measure = "cramer_v",
        output = "tinytable")))
    Output
      #show figure: set block(breakable: false)
      #figure( // start preamble figure
        caption: text([Categorical table by g]),
        kind: table, // end preamble figure
      
      block[ // start block
        #set par(justify: false)
      
        #let style-dict = (
          // tinytable style-dict after
          "0_1": 0, "1_1": 0, "2_1": 0, "3_1": 0, "4_1": 0, "5_1": 0, "0_2": 0, "1_2": 0, "2_2": 0, "3_2": 0, "4_2": 0, "5_2": 0, "0_3": 0, "1_3": 0, "2_3": 0, "3_3": 0, "4_3": 0, "5_3": 0, "0_4": 0, "1_4": 0, "2_4": 0, "3_4": 0, "4_4": 0, "5_4": 0, "0_5": 0, "1_5": 0, "2_5": 0, "3_5": 0, "4_5": 0, "5_5": 0, "0_6": 0, "1_6": 0, "2_6": 0, "3_6": 0, "4_6": 0, "5_6": 0, "0_7": 0, "1_7": 0, "2_7": 0, "3_7": 0, "4_7": 0, "5_7": 0, "0_8": 0, "1_8": 0, "2_8": 0, "3_8": 0, "4_8": 0, "5_8": 0, "0_0": 1, "1_0": 1, "2_0": 1, "3_0": 2, "4_0": 2, "5_0": 2
        )
      
        #let style-array = ( 
          // tinytable cell style after
          (align: center,),
          (align: left,),
          (align: left, indent: 1em,),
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
          ([Variable], [x], [hi], [lo], [mid]),
          ([n], [], [6], [8], [6]),
          ([%], [], [30.0], [40.0], [30.0]),
          ([n], [], [8], [3], [9]),
          ([%], [], [40.0], [15.0], [45.0]),
          ([n], [], [14], [11], [15]),
          ([%], [], [35.0], [27.5], [37.5]),
          ([p], [.206], [], [], []),
          ([V], [.28], [], [], []),
        )
      
        #context layout(size => {
          // spicy: a cell that spans columns is measured with none of them
          let tinytable-coldata = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) => spicy_col.enumerate().map(((spicy_k, spicy_cell)) => {
            if (spicy_x, spicy_k) in ((0, 1),) { [] } else { spicy_cell }
          }))
          // spicy: each column measured at its place in a table
          let spicy_n = tinytable-coldata.len()
          let spicy_inset = measure(table(columns: 1, stroke: none, table.cell(x: 0, y: 0, []))).width
          let spicy_blank = measure(table(columns: spicy_n, stroke: none, ..range(spicy_n).map(spicy_x => table.cell(x: spicy_x, y: 0, [])))).width
          let spicy_width(spicy_x, spicy_col, spicy_least) = {
            let spicy_t = table(columns: spicy_n, stroke: none, ..spicy_col.enumerate().map(((spicy_k, spicy_cell)) => table.cell(x: spicy_x, y: spicy_k + 1, spicy_cell)))
            measure(if spicy_least { show " ": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_inset
          }
          let tinytable-naturals = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) => spicy_width(spicy_x, spicy_col, false))
          // spicy: a column-group label wider than its columns widens them
          let spicy_spans = ((1, 2, 0, [A]), (3, 4, 0, [B]), (5, 6, 0, [Total]),)
          let spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, spicy_least) = {
            let spicy_span = spicy_to - spicy_from + 1
            let spicy_t = table(columns: spicy_n, stroke: none, table.cell(x: spicy_from, y: spicy_row, colspan: spicy_span, spicy_label))
            measure(if spicy_least { show " ": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_span * spicy_inset
          }
          for (spicy_from, spicy_to, spicy_row, spicy_label) in spicy_spans {
            let spicy_span = spicy_to - spicy_from + 1
            let spicy_need = spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, false)
            let spicy_have = tinytable-naturals.slice(spicy_from, spicy_to + 1).sum()
            if spicy_need > spicy_have {
              for k in range(spicy_from, spicy_to + 1) {
                tinytable-naturals.at(k) += (spicy_need - spicy_have) / spicy_span
              }
            }
          }
          // spicy: a table wider than the space shrinks by the role of its columns
          let spicy_hyphen = false
          let spicy_wide = false
          if tinytable-naturals.sum() > size.width {
            let spicy_nat = tinytable-naturals
            let spicy_floor = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) =>
              calc.min(spicy_width(spicy_x, spicy_col, true), spicy_nat.at(spicy_x)))
            for (spicy_from, spicy_to, spicy_row, spicy_label) in spicy_spans {
              let spicy_span = spicy_to - spicy_from + 1
              let spicy_need = spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, true)
              let spicy_have = spicy_floor.slice(spicy_from, spicy_to + 1).sum()
              if spicy_need > spicy_have {
                for k in range(spicy_from, spicy_to + 1) {
                  spicy_floor.at(k) = calc.min(spicy_nat.at(k), spicy_floor.at(k) + (spicy_need - spicy_have) / spicy_span)
                }
              }
            }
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
              let spicy_height(spicy_k, spicy_w) = measure(table(columns: range(spicy_k).map(_ => 0pt) + (spicy_w,), stroke: none, ..tinytable-coldata.at(spicy_k).enumerate().map(((spicy_i, spicy_cell)) => table.cell(x: spicy_k, y: spicy_i + 1, spicy_cell)))).height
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
          show table.cell: it => if spicy_hyphen and it.y <= 1 { set text(hyphenate: true); it } else { it }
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
       table.hline(y: 1, start: 1, end: 7, stroke: 0.06em),
       table.hline(y: 2, start: 0, end: 9, stroke: 0.06em),
       table.hline(y: 6, start: 0, end: 9, stroke: 0.06em),
       table.hline(y: 0, start: 0, end: 9, stroke: 0.06em),
          // tinytable lines before
      
          // tinytable header start
          table.header(
            repeat: true,
      [ ], table.cell(colspan: 2, align: center)[A], table.cell(colspan: 2, align: center)[B], table.cell(colspan: 2, align: center)[Total], [ ], [ ],
      [Variable], [n], [%], [n], [%], [n], [%], [p], [V],
          ),
          // tinytable header end
      
          // tinytable cell content after
      table.cell(colspan: 7)[x], [.206], [.28],
      [hi], [6], [30.0], [8], [40.0], [14], [35.0], [], [],
      [lo], [8], [40.0], [3], [15.0], [11], [27.5], [], [],
      [mid], [6], [30.0], [9], [45.0], [15], [37.5], [], [],
      
          // tinytable footer after
      
          table.footer(
            repeat: false,
            // tinytable notes after
          table.cell(align: left, colspan: 9, text(size: 0.9em, [#emph[Note.] N \= 40: A (n \= 20), B (n \= 20). Percentages are column percentages. P\-value: Pearson chi\-squared test. V \= Cramér's V.])),
          ),
          
      
        ) // end table
      
        ]
        })
      
        // tinytable align-figure after
      
      ] // end block
      ) // end figure

# the Typst source of the sample size, the base and the Total rule

    Code
      cat(typ)
    Output
      #show figure: set block(breakable: false)
      #figure( // start preamble figure
        caption: text([Categorical table by g]),
        kind: table, // end preamble figure
      
      block[ // start block
        #set par(justify: false)
      
        #let style-dict = (
          // tinytable style-dict after
          "0_1": 0, "1_1": 0, "2_1": 0, "3_1": 0, "4_1": 0, "5_1": 0, "6_1": 0, "0_2": 0, "1_2": 0, "2_2": 0, "3_2": 0, "4_2": 0, "5_2": 0, "6_2": 0, "0_3": 0, "1_3": 0, "2_3": 0, "3_3": 0, "4_3": 0, "5_3": 0, "6_3": 0, "0_4": 0, "1_4": 0, "2_4": 0, "3_4": 0, "4_4": 0, "5_4": 0, "6_4": 0, "0_5": 0, "1_5": 0, "2_5": 0, "3_5": 0, "4_5": 0, "5_5": 0, "6_5": 0, "0_6": 0, "1_6": 0, "2_6": 0, "3_6": 0, "4_6": 0, "5_6": 0, "6_6": 0, "0_0": 1, "1_0": 1, "2_0": 1, "3_0": 2, "4_0": 2, "5_0": 2, "6_0": 2
        )
      
        #let style-array = ( 
          // tinytable cell style after
          (align: center,),
          (align: left,),
          (align: left, indent: 1em,),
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
          ([Variable], [x], [no], [yes], [(Missing)], [Total]),
          ([n], [], [#hide[1];6], [#hide[1];8], [#hide[1];1], [15]),
          ([%], [], [#hide[1];42.9], [#hide[1];57.1], [], [100.0]),
          ([n], [], [#hide[1];5], [#hide[1];8], [#hide[1];2], [15]),
          ([%], [], [#hide[1];38.5], [#hide[1];61.5], [], [100.0]),
          ([n], [], [11], [16], [#hide[1];3], [30]),
          ([%], [], [#hide[1];40.7], [#hide[1];59.3], [], [100.0]),
        )
      
        #context layout(size => {
          // spicy: a cell that spans columns is measured with none of them
          let tinytable-coldata = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) => spicy_col.enumerate().map(((spicy_k, spicy_cell)) => {
            if (spicy_x, spicy_k) in ((0, 1),) { [] } else { spicy_cell }
          }))
          // spicy: each column measured at its place in a table
          let spicy_n = tinytable-coldata.len()
          let spicy_inset = measure(table(columns: 1, stroke: none, table.cell(x: 0, y: 0, []))).width
          let spicy_blank = measure(table(columns: spicy_n, stroke: none, ..range(spicy_n).map(spicy_x => table.cell(x: spicy_x, y: 0, [])))).width
          let spicy_width(spicy_x, spicy_col, spicy_least) = {
            let spicy_t = table(columns: spicy_n, stroke: none, ..spicy_col.enumerate().map(((spicy_k, spicy_cell)) => table.cell(x: spicy_x, y: spicy_k + 1, spicy_cell)))
            measure(if spicy_least { show " ": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_inset
          }
          let tinytable-naturals = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) => spicy_width(spicy_x, spicy_col, false))
          // spicy: a column-group label wider than its columns widens them
          let spicy_spans = ((1, 2, 0, [A]), (3, 4, 0, [B]), (5, 6, 0, [Total]),)
          let spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, spicy_least) = {
            let spicy_span = spicy_to - spicy_from + 1
            let spicy_t = table(columns: spicy_n, stroke: none, table.cell(x: spicy_from, y: spicy_row, colspan: spicy_span, spicy_label))
            measure(if spicy_least { show " ": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_span * spicy_inset
          }
          for (spicy_from, spicy_to, spicy_row, spicy_label) in spicy_spans {
            let spicy_span = spicy_to - spicy_from + 1
            let spicy_need = spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, false)
            let spicy_have = tinytable-naturals.slice(spicy_from, spicy_to + 1).sum()
            if spicy_need > spicy_have {
              for k in range(spicy_from, spicy_to + 1) {
                tinytable-naturals.at(k) += (spicy_need - spicy_have) / spicy_span
              }
            }
          }
          // spicy: a table wider than the space shrinks by the role of its columns
          let spicy_hyphen = false
          let spicy_wide = false
          if tinytable-naturals.sum() > size.width {
            let spicy_nat = tinytable-naturals
            let spicy_floor = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) =>
              calc.min(spicy_width(spicy_x, spicy_col, true), spicy_nat.at(spicy_x)))
            for (spicy_from, spicy_to, spicy_row, spicy_label) in spicy_spans {
              let spicy_span = spicy_to - spicy_from + 1
              let spicy_need = spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, true)
              let spicy_have = spicy_floor.slice(spicy_from, spicy_to + 1).sum()
              if spicy_need > spicy_have {
                for k in range(spicy_from, spicy_to + 1) {
                  spicy_floor.at(k) = calc.min(spicy_nat.at(k), spicy_floor.at(k) + (spicy_need - spicy_have) / spicy_span)
                }
              }
            }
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
              let spicy_height(spicy_k, spicy_w) = measure(table(columns: range(spicy_k).map(_ => 0pt) + (spicy_w,), stroke: none, ..tinytable-coldata.at(spicy_k).enumerate().map(((spicy_i, spicy_cell)) => table.cell(x: spicy_k, y: spicy_i + 1, spicy_cell)))).height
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
          show table.cell: it => if spicy_hyphen and it.y <= 1 { set text(hyphenate: true); it } else { it }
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
       table.hline(y: 6, start: 0, end: 7, stroke: 0.03em),
       table.hline(y: 1, start: 1, end: 7, stroke: 0.06em),
       table.hline(y: 2, start: 0, end: 7, stroke: 0.06em),
       table.hline(y: 7, start: 0, end: 7, stroke: 0.06em),
       table.hline(y: 0, start: 0, end: 7, stroke: 0.06em),
          // tinytable lines before
      
          // tinytable header start
          table.header(
            repeat: true,
      [ ], table.cell(colspan: 2, align: center)[A], table.cell(colspan: 2, align: center)[B], table.cell(colspan: 2, align: center)[Total],
      [Variable], [n], [%], [n], [%], [n], [%],
          ),
          // tinytable header end
      
          // tinytable cell content after
      table.cell(colspan: 7)[x],
      [no], [#hide[1];6], [#hide[1];42.9], [#hide[1];5], [#hide[1];38.5], [11], [#hide[1];40.7],
      [yes], [#hide[1];8], [#hide[1];57.1], [#hide[1];8], [#hide[1];61.5], [16], [#hide[1];59.3],
      [(Missing)], [#hide[1];1], [], [#hide[1];2], [], [#hide[1];3], [],
      [Total], [15], [100.0], [15], [100.0], [30], [100.0],
      
          // tinytable footer after
      
          table.footer(
            repeat: false,
            // tinytable notes after
          table.cell(align: left, colspan: 7, text(size: 0.9em, [#emph[Note.] N \= 30: A (n \= 15), B (n \= 15). Percentages are column percentages.])),
          ),
          
      
        ) // end table
      
        ]
        })
      
        // tinytable align-figure after
      
      ] // end block
      ) // end figure

# the Typst source of a note naming the test of its one p-value

    Code
      cat(.pt_typst(table_continuous(d, y, by = g, show_columns = c("m", "sd", "n"),
      output = "tinytable")))
    Output
      #show figure: set block(breakable: false)
      #figure( // start preamble figure
        caption: text([Descriptive statistics by g]),
        kind: table, // end preamble figure
      
      block[ // start block
        #set par(justify: false)
      
        #let style-dict = (
          // tinytable style-dict after
          "0_2": 0, "1_2": 0, "2_2": 0, "0_3": 0, "1_3": 0, "2_3": 0, "0_4": 0, "1_4": 0, "2_4": 0, "0_5": 0, "1_5": 0, "2_5": 0, "0_0": 1, "1_0": 1, "2_0": 1, "0_1": 1, "1_1": 1, "2_1": 1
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
          ([Variable], [y], []),
          ([Group], [A], [B]),
          ([M], [55.00], [44.58]),
          ([SD], [8.73], [8.47]),
          ([n], [12], [12]),
          ([p], [.007], []),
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
            let spicy_stub = if 2 > 0 and 2 < spicy_n { 2 } else { 0 }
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
       table.hline(y: 1, start: 0, end: 6, stroke: 0.06em),
       table.hline(y: 3, start: 0, end: 6, stroke: 0.06em),
       table.hline(y: 0, start: 0, end: 6, stroke: 0.06em),
          // tinytable lines before
      
          // tinytable header start
          table.header(
            repeat: true,
      [Variable], [Group], [M], [SD], [n], [p],
          ),
          // tinytable header end
      
          // tinytable cell content after
      [y], [A], [55.00], [8.73], [12], [.007],
      [], [B], [44.58], [8.47], [12], [],
      
          // tinytable footer after
      
          table.footer(
            repeat: false,
            // tinytable notes after
          table.cell(align: left, colspan: 6, text(size: 0.9em, [#emph[Note.] N \= 24: A (n \= 12), B (n \= 12). P\-value: Welch t\-test.])),
          ),
          
      
        ) // end table
      
        ]
        })
      
        // tinytable align-figure after
      
      ] // end block
      ) // end figure

# the Typst source of a note listing a missing `by` last

    Code
      cat(.pt_typst(table_continuous(d, y, by = g, show_columns = c("m", "sd", "n"),
      p_value = FALSE, output = "tinytable")))
    Output
      #show figure: set block(breakable: false)
      #figure( // start preamble figure
        caption: text([Descriptive statistics by g]),
        kind: table, // end preamble figure
      
      block[ // start block
        #set par(justify: false)
      
        #let style-dict = (
          // tinytable style-dict after
          "0_2": 0, "1_2": 0, "2_2": 0, "0_3": 0, "1_3": 0, "2_3": 0, "0_4": 0, "1_4": 0, "2_4": 0, "0_0": 1, "1_0": 1, "2_0": 1, "0_1": 1, "1_1": 1, "2_1": 1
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
          ([Variable], [y], []),
          ([Group], [A], [B]),
          ([M], [56.00], [48.22]),
          ([SD], [#hide[1];9.25], [17.30]),
          ([n], [6], [9]),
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
            let spicy_stub = if 2 > 0 and 2 < spicy_n { 2 } else { 0 }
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
       table.hline(y: 1, start: 0, end: 5, stroke: 0.06em),
       table.hline(y: 3, start: 0, end: 5, stroke: 0.06em),
       table.hline(y: 0, start: 0, end: 5, stroke: 0.06em),
          // tinytable lines before
      
          // tinytable header start
          table.header(
            repeat: true,
      [Variable], [Group], [M], [SD], [n],
          ),
          // tinytable header end
      
          // tinytable cell content after
      [y], [A], [56.00], [#hide[1];9.25], [6],
      [], [B], [48.22], [17.30], [9],
      
          // tinytable footer after
      
          table.footer(
            repeat: false,
            // tinytable notes after
          table.cell(align: left, colspan: 5, text(size: 0.9em, [#emph[Note.] N \= 18: A (n \= 9), B (n \= 9). Missing values removed: 3 for y, 2 for g.])),
          ),
          
      
        ) // end table
      
        ]
        })
      
        // tinytable align-figure after
      
      ] // end block
      ) // end figure

# the Typst source of the sample size of a continuous table by group

    Code
      cat(typ)
    Output
      #show figure: set block(breakable: false)
      #figure( // start preamble figure
        caption: text([Descriptive statistics by g]),
        kind: table, // end preamble figure
      
      block[ // start block
        #set par(justify: false)
      
        #let style-dict = (
          // tinytable style-dict after
          "0_2": 0, "1_2": 0, "2_2": 0, "3_2": 0, "0_3": 0, "1_3": 0, "2_3": 0, "3_3": 0, "0_4": 0, "1_4": 0, "2_4": 0, "3_4": 0, "0_0": 1, "1_0": 1, "2_0": 1, "3_0": 1, "0_1": 1, "1_1": 1, "2_1": 1, "3_1": 1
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
          ([Variable], [y], [], []),
          ([Group], [A], [B], [(Missing)]),
          ([M], [55.33], [48.22], [52.50]),
          ([SD], [#hide[1];8.92], [17.30], [#hide[1];4.95]),
          ([n], [9], [9], [2]),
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
            let spicy_stub = if 2 > 0 and 2 < spicy_n { 2 } else { 0 }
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
       table.hline(y: 1, start: 0, end: 5, stroke: 0.06em),
       table.hline(y: 4, start: 0, end: 5, stroke: 0.06em),
       table.hline(y: 0, start: 0, end: 5, stroke: 0.06em),
          // tinytable lines before
      
          // tinytable header start
          table.header(
            repeat: true,
      [Variable], [Group], [M], [SD], [n],
          ),
          // tinytable header end
      
          // tinytable cell content after
      [y], [A], [55.33], [#hide[1];8.92], [9],
      [], [B], [48.22], [17.30], [9],
      [], [(Missing)], [52.50], [#hide[1];4.95], [2],
      
          // tinytable footer after
      
          table.footer(
            repeat: false,
            // tinytable notes after
          table.cell(align: left, colspan: 5, text(size: 0.9em, [#emph[Note.] N \= 20: A (n \= 9), B (n \= 9), (Missing) (n \= 2).])),
          ),
          
      
        ) // end table
      
        ]
        })
      
        // tinytable align-figure after
      
      ] // end block
      ) // end figure

# the Typst source of a note with a sentence added before the stars legend

    Code
      cat(.pt_typst(table_regression(.pt_note_add_fit(), stars = TRUE, note_add = "Data: simulated for this example.",
      output = "tinytable")))
    Output
      #show figure: set block(breakable: false)
      #figure( // start preamble figure
        caption: text([Linear regression: y]),
        kind: table, // end preamble figure
      
      block[ // start block
        #set par(justify: false)
      
        #let style-dict = (
          // tinytable style-dict after
          "0_1": 0, "1_1": 0, "2_1": 0, "3_1": 0, "4_1": 0, "5_1": 0, "6_1": 0, "7_1": 0, "8_1": 0, "9_1": 0, "0_2": 0, "1_2": 0, "2_2": 0, "3_2": 0, "4_2": 0, "5_2": 0, "6_2": 0, "7_2": 0, "8_2": 0, "9_2": 0, "0_3": 0, "1_3": 0, "2_3": 0, "3_3": 0, "4_3": 0, "5_3": 0, "6_3": 0, "7_3": 0, "8_3": 0, "9_3": 0, "0_4": 0, "1_4": 0, "2_4": 0, "3_4": 0, "4_4": 0, "5_4": 0, "6_4": 0, "7_4": 0, "8_4": 0, "9_4": 0, "0_5": 0, "1_5": 0, "2_5": 0, "3_5": 0, "4_5": 0, "5_5": 0, "6_5": 0, "7_5": 0, "8_5": 0, "9_5": 0, "0_0": 1, "1_0": 1, "2_0": 1, "3_0": 1, "4_0": 1, "7_0": 1, "8_0": 1, "9_0": 1, "5_0": 2, "6_0": 2
        )
      
        #let style-array = ( 
          // tinytable cell style after
          (align: center,),
          (align: left,),
          (align: left, indent: 1em,),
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
          ([Variable], [(Intercept)], [x], [g:], [a (ref.)], [b], [n], [R²], [Adj. R²]),
          ([B], [−0.29#hide[\*\*\*];], [#hide[−];0.71\*\*\*], [], [#hide[−];–#hide[.29\*\*\*];], [#hide[−];0.34#hide[\*\*\*];], [50#hide[.29\*\*\*];], [#hide[−];0.29#hide[\*\*\*];], [#hide[−];0.26#hide[\*\*\*];]),
          ([SE], [0.22], [0.17], [], [–#hide[.10];], [0.30], [], [], []),
          ([LL], [−0.72], [#hide[−];0.38], [], [#hide[−];–#hide[.22];], [−0.25], [], [], []),
          ([UL], [0.15], [1.04], [], [–#hide[.04];], [0.94], [], [], []),
          ([p], [#hide[\<];.190], [\<.001], [], [–#hide[.000];], [#hide[\<];.254], [], [], []),
        )
      
        #context layout(size => {
          // spicy: each column measured at its place in a table
          let spicy_n = tinytable-coldata.len()
          let spicy_inset = measure(table(columns: 1, stroke: none, table.cell(x: 0, y: 0, []))).width
          let spicy_blank = measure(table(columns: spicy_n, stroke: none, ..range(spicy_n).map(spicy_x => table.cell(x: spicy_x, y: 0, [])))).width
          let spicy_width(spicy_x, spicy_col, spicy_least) = {
            let spicy_t = table(columns: spicy_n, stroke: none, ..spicy_col.enumerate().map(((spicy_k, spicy_cell)) => table.cell(x: spicy_x, y: spicy_k + 1, spicy_cell)))
            measure(if spicy_least { show " ": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_inset
          }
          let tinytable-naturals = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) => spicy_width(spicy_x, spicy_col, false))
          // spicy: a column-group label wider than its columns widens them
          let spicy_spans = ((3, 4, 0, [95% CI]),)
          let spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, spicy_least) = {
            let spicy_span = spicy_to - spicy_from + 1
            let spicy_t = table(columns: spicy_n, stroke: none, table.cell(x: spicy_from, y: spicy_row, colspan: spicy_span, spicy_label))
            measure(if spicy_least { show " ": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_span * spicy_inset
          }
          for (spicy_from, spicy_to, spicy_row, spicy_label) in spicy_spans {
            let spicy_span = spicy_to - spicy_from + 1
            let spicy_need = spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, false)
            let spicy_have = tinytable-naturals.slice(spicy_from, spicy_to + 1).sum()
            if spicy_need > spicy_have {
              for k in range(spicy_from, spicy_to + 1) {
                tinytable-naturals.at(k) += (spicy_need - spicy_have) / spicy_span
              }
            }
          }
          // spicy: a table wider than the space shrinks by the role of its columns
          let spicy_hyphen = false
          let spicy_wide = false
          if tinytable-naturals.sum() > size.width {
            let spicy_nat = tinytable-naturals
            let spicy_floor = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) =>
              calc.min(spicy_width(spicy_x, spicy_col, true), spicy_nat.at(spicy_x)))
            for (spicy_from, spicy_to, spicy_row, spicy_label) in spicy_spans {
              let spicy_span = spicy_to - spicy_from + 1
              let spicy_need = spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, true)
              let spicy_have = spicy_floor.slice(spicy_from, spicy_to + 1).sum()
              if spicy_need > spicy_have {
                for k in range(spicy_from, spicy_to + 1) {
                  spicy_floor.at(k) = calc.min(spicy_nat.at(k), spicy_floor.at(k) + (spicy_need - spicy_have) / spicy_span)
                }
              }
            }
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
              let spicy_height(spicy_k, spicy_w) = measure(table(columns: range(spicy_k).map(_ => 0pt) + (spicy_w,), stroke: none, ..tinytable-coldata.at(spicy_k).enumerate().map(((spicy_i, spicy_cell)) => table.cell(x: spicy_k, y: spicy_i + 1, spicy_cell)))).height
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
          show table.cell: it => if spicy_hyphen and it.y <= 1 { set text(hyphenate: true); it } else { it }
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
       table.hline(y: 7, start: 0, end: 6, stroke: 0.03em + rgb("#cccccc")),
       table.hline(y: 1, start: 3, end: 5, stroke: 0.06em),
       table.hline(y: 2, start: 0, end: 6, stroke: 0.06em),
       table.hline(y: 10, start: 0, end: 6, stroke: 0.06em),
       table.hline(y: 0, start: 0, end: 6, stroke: 0.06em),
          // tinytable lines before
      
          // tinytable header start
          table.header(
            repeat: true,
      [ ], [ ], [ ], table.cell(colspan: 2, align: center)[95% CI], [ ],
      [Variable], [B], [SE], [LL], [UL], [p],
          ),
          // tinytable header end
      
          // tinytable cell content after
      [(Intercept)], [−0.29#hide[\*\*\*];], [0.22], [−0.72], [0.15], [#hide[\<];.190],
      [x], [#hide[−];0.71\*\*\*], [0.17], [#hide[−];0.38], [1.04], [\<.001],
      [g:], [], [], [], [], [],
      [a (ref.)], [#hide[−];–#hide[.29\*\*\*];], [–#hide[.10];], [#hide[−];–#hide[.22];], [–#hide[.04];], [–#hide[.000];],
      [b], [#hide[−];0.34#hide[\*\*\*];], [0.30], [−0.25], [0.94], [#hide[\<];.254],
      [n], [50#hide[.29\*\*\*];], [], [], [], [],
      [R²], [#hide[−];0.29#hide[\*\*\*];], [], [], [], [],
      [Adj. R²], [#hide[−];0.26#hide[\*\*\*];], [], [], [], [],
      
          // tinytable footer after
      
          table.footer(
            repeat: false,
            // tinytable notes after
          table.cell(align: left, colspan: 6, text(size: 0.9em, [#emph[Note.] Linear regression. Std. errors: classical (OLS). Data: simulated for this example. CI \= confidence interval; LL \= lower limit; UL \= upper limit. \
      \*\*\* p \< .001, \*\* p \< .01, \* p \< .05.])),
          ),
          
      
        ) // end table
      
        ]
        })
      
        // tinytable align-figure after
      
      ] // end block
      ) // end figure

# the Typst source of a note naming a variable by its note label

    Code
      cat(.pt_typst(table_continuous(d, bmi, by = sex, labels = c(bmi = "Body mass index computed from self-reported height and weight",
        sex = "Which sex were you assigned at birth?"), note_labels = c(bmi = "BMI",
        sex = "sex at birth"), show_columns = c("m", "sd", "n"), p_value = FALSE,
      output = "tinytable")))
    Output
      #show figure: set block(breakable: false)
      #figure( // start preamble figure
        caption: text([Descriptive statistics by sex at birth]),
        kind: table, // end preamble figure
      
      block[ // start block
        #set par(justify: false)
      
        #let style-dict = (
          // tinytable style-dict after
          "0_2": 0, "1_2": 0, "2_2": 0, "0_3": 0, "1_3": 0, "2_3": 0, "0_4": 0, "1_4": 0, "2_4": 0, "0_0": 1, "1_0": 1, "2_0": 1, "0_1": 1, "1_1": 1, "2_1": 1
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
          ([Variable], [Body mass index computed from self\-reported height and weight], []),
          ([Group], [Female], [Male]),
          ([M], [26.15], [25.19]),
          ([SD], [4.12], [2.60]),
          ([n], [8], [9]),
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
            let spicy_stub = if 2 > 0 and 2 < spicy_n { 2 } else { 0 }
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
       table.hline(y: 1, start: 0, end: 5, stroke: 0.06em),
       table.hline(y: 3, start: 0, end: 5, stroke: 0.06em),
       table.hline(y: 0, start: 0, end: 5, stroke: 0.06em),
          // tinytable lines before
      
          // tinytable header start
          table.header(
            repeat: true,
      [Variable], [Group], [M], [SD], [n],
          ),
          // tinytable header end
      
          // tinytable cell content after
      [Body mass index computed from self\-reported height and weight], [Female], [26.15], [4.12], [8],
      [], [Male], [25.19], [2.60], [9],
      
          // tinytable footer after
      
          table.footer(
            repeat: false,
            // tinytable notes after
          table.cell(align: left, colspan: 5, text(size: 0.9em, [#emph[Note.] N \= 19: Female (n \= 9), Male (n \= 10). Missing values removed: 2 for BMI, 1 for sex at birth.])),
          ),
          
      
        ) // end table
      
        ]
        })
      
        // tinytable align-figure after
      
      ] // end block
      ) // end figure

# the Typst source of a table with decimal places per variable

    Code
      cat(.pt_typst(table_continuous(d, select = c(x, y), by = g, digits = c(x = 0,
        y = 2), output = "tinytable")))
    Output
      #show figure: set block(breakable: false)
      #figure( // start preamble figure
        caption: text([Descriptive statistics by g]),
        kind: table, // end preamble figure
      
      block[ // start block
        #set par(justify: false)
      
        #let style-dict = (
          // tinytable style-dict after
          "0_2": 0, "1_2": 0, "2_2": 0, "3_2": 0, "4_2": 0, "5_2": 0, "0_3": 0, "1_3": 0, "2_3": 0, "3_3": 0, "4_3": 0, "5_3": 0, "0_4": 0, "1_4": 0, "2_4": 0, "3_4": 0, "4_4": 0, "5_4": 0, "0_5": 0, "1_5": 0, "2_5": 0, "3_5": 0, "4_5": 0, "5_5": 0, "0_6": 0, "1_6": 0, "2_6": 0, "3_6": 0, "4_6": 0, "5_6": 0, "0_7": 0, "1_7": 0, "2_7": 0, "3_7": 0, "4_7": 0, "5_7": 0, "0_8": 0, "1_8": 0, "2_8": 0, "3_8": 0, "4_8": 0, "5_8": 0, "0_9": 0, "1_9": 0, "2_9": 0, "3_9": 0, "4_9": 0, "5_9": 0, "0_0": 1, "1_0": 1, "2_0": 1, "3_0": 1, "4_0": 1, "5_0": 1, "0_1": 1, "1_1": 1, "2_1": 1, "3_1": 1, "4_1": 1, "5_1": 1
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
          ([Variable], [x], [], [y], []),
          ([Group], [A], [B], [A], [B]),
          ([M], [170#hide[.06];], [174#hide[.06];], [#hide[1];23.06], [#hide[1];22.28]),
          ([SD], [5#hide[.43];], [8#hide[.43];], [2.53], [2.48]),
          ([Min], [160#hide[.56];], [162#hide[.56];], [#hide[1];19.56], [#hide[1];18.97]),
          ([Max], [178#hide[.72];], [184#hide[.72];], [#hide[1];26.92], [#hide[1];26.73]),
          ([LL], [166#hide[.21];], [169#hide[.21];], [#hide[1];21.24], [#hide[1];20.51]),
          ([UL], [174#hide[.05];], [180#hide[.05];], [#hide[1];24.87], [#hide[1];24.05]),
          ([n], [10], [10], [10], [10]),
          ([p], [.116], [], [.496], []),
        )
      
        #context layout(size => {
          // spicy: each column measured at its place in a table
          let spicy_n = tinytable-coldata.len()
          let spicy_inset = measure(table(columns: 1, stroke: none, table.cell(x: 0, y: 0, []))).width
          let spicy_blank = measure(table(columns: spicy_n, stroke: none, ..range(spicy_n).map(spicy_x => table.cell(x: spicy_x, y: 0, [])))).width
          let spicy_width(spicy_x, spicy_col, spicy_least) = {
            let spicy_t = table(columns: spicy_n, stroke: none, ..spicy_col.enumerate().map(((spicy_k, spicy_cell)) => table.cell(x: spicy_x, y: spicy_k + 1, spicy_cell)))
            measure(if spicy_least { show " ": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_inset
          }
          let tinytable-naturals = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) => spicy_width(spicy_x, spicy_col, false))
          // spicy: a column-group label wider than its columns widens them
          let spicy_spans = ((6, 7, 0, [95% CI]),)
          let spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, spicy_least) = {
            let spicy_span = spicy_to - spicy_from + 1
            let spicy_t = table(columns: spicy_n, stroke: none, table.cell(x: spicy_from, y: spicy_row, colspan: spicy_span, spicy_label))
            measure(if spicy_least { show " ": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_span * spicy_inset
          }
          for (spicy_from, spicy_to, spicy_row, spicy_label) in spicy_spans {
            let spicy_span = spicy_to - spicy_from + 1
            let spicy_need = spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, false)
            let spicy_have = tinytable-naturals.slice(spicy_from, spicy_to + 1).sum()
            if spicy_need > spicy_have {
              for k in range(spicy_from, spicy_to + 1) {
                tinytable-naturals.at(k) += (spicy_need - spicy_have) / spicy_span
              }
            }
          }
          // spicy: a table wider than the space shrinks by the role of its columns
          let spicy_hyphen = false
          let spicy_wide = false
          if tinytable-naturals.sum() > size.width {
            let spicy_nat = tinytable-naturals
            let spicy_floor = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) =>
              calc.min(spicy_width(spicy_x, spicy_col, true), spicy_nat.at(spicy_x)))
            for (spicy_from, spicy_to, spicy_row, spicy_label) in spicy_spans {
              let spicy_span = spicy_to - spicy_from + 1
              let spicy_need = spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, true)
              let spicy_have = spicy_floor.slice(spicy_from, spicy_to + 1).sum()
              if spicy_need > spicy_have {
                for k in range(spicy_from, spicy_to + 1) {
                  spicy_floor.at(k) = calc.min(spicy_nat.at(k), spicy_floor.at(k) + (spicy_need - spicy_have) / spicy_span)
                }
              }
            }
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
            let spicy_stub = if 2 > 0 and 2 < spicy_n { 2 } else { 0 }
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
              let spicy_height(spicy_k, spicy_w) = measure(table(columns: range(spicy_k).map(_ => 0pt) + (spicy_w,), stroke: none, ..tinytable-coldata.at(spicy_k).enumerate().map(((spicy_i, spicy_cell)) => table.cell(x: spicy_k, y: spicy_i + 1, spicy_cell)))).height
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
          show table.cell: it => if spicy_hyphen and it.y <= 1 { set text(hyphenate: true); it } else { it }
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
       table.hline(y: 4, start: 0, end: 10, stroke: 0.03em),
       table.hline(y: 1, start: 6, end: 8, stroke: 0.06em),
       table.hline(y: 2, start: 0, end: 10, stroke: 0.06em),
       table.hline(y: 6, start: 0, end: 10, stroke: 0.06em),
       table.hline(y: 0, start: 0, end: 10, stroke: 0.06em),
          // tinytable lines before
      
          // tinytable header start
          table.header(
            repeat: true,
      [ ], [ ], [ ], [ ], [ ], [ ], table.cell(colspan: 2, align: center)[95% CI], [ ], [ ],
      [Variable], [Group], [M], [SD], [Min], [Max], [LL], [UL], [n], [p],
          ),
          // tinytable header end
      
          // tinytable cell content after
      [x], [A], [170#hide[.06];], [5#hide[.43];], [160#hide[.56];], [178#hide[.72];], [166#hide[.21];], [174#hide[.05];], [10], [.116],
      [], [B], [174#hide[.06];], [8#hide[.43];], [162#hide[.56];], [184#hide[.72];], [169#hide[.21];], [180#hide[.05];], [10], [],
      [y], [A], [#hide[1];23.06], [2.53], [#hide[1];19.56], [#hide[1];26.92], [#hide[1];21.24], [#hide[1];24.87], [10], [.496],
      [], [B], [#hide[1];22.28], [2.48], [#hide[1];18.97], [#hide[1];26.73], [#hide[1];20.51], [#hide[1];24.05], [10], [],
      
          // tinytable footer after
      
          table.footer(
            repeat: false,
            // tinytable notes after
          table.cell(align: left, colspan: 10, text(size: 0.9em, [#emph[Note.] N \= 20: A (n \= 10), B (n \= 10). P\-values: Welch t\-test. CI \= confidence interval of the mean; LL \= lower limit; UL \= upper limit.])),
          ),
          
      
        ) // end table
      
        ]
        })
      
        // tinytable align-figure after
      
      ] // end block
      ) // end figure

# the Typst source of a table with negative statistics

    Code
      cat(.pt_typst(.pt_negative(output = "tinytable")))
    Output
      #show figure: set block(breakable: false)
      #figure( // start preamble figure
        caption: text([Continuous outcomes by g]),
        kind: table, // end preamble figure
      
      block[ // start block
        #set par(justify: false)
      
        #let style-dict = (
          // tinytable style-dict after
          "0_1": 0, "1_1": 0, "2_1": 0, "0_2": 0, "1_2": 0, "2_2": 0, "0_3": 0, "1_3": 0, "2_3": 0, "0_4": 0, "1_4": 0, "2_4": 0, "0_5": 0, "1_5": 0, "2_5": 0, "0_6": 0, "1_6": 0, "2_6": 0, "0_7": 0, "1_7": 0, "2_7": 0, "0_8": 0, "1_8": 0, "2_8": 0, "0_0": 1, "1_0": 1, "2_0": 1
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
          ([Variable], [y]),
          ([A], [4.83]),
          ([B], [4.75]),
          ([Δ], [−0.08]),
          ([LL], [−0.61]),
          ([UL], [0.46]),
          ([p], [.766]),
          ([R²], [0.00]),
          ([n], [40]),
        )
      
        #context layout(size => {
          // spicy: each column measured at its place in a table
          let spicy_n = tinytable-coldata.len()
          let spicy_inset = measure(table(columns: 1, stroke: none, table.cell(x: 0, y: 0, []))).width
          let spicy_blank = measure(table(columns: spicy_n, stroke: none, ..range(spicy_n).map(spicy_x => table.cell(x: spicy_x, y: 0, [])))).width
          let spicy_width(spicy_x, spicy_col, spicy_least) = {
            let spicy_t = table(columns: spicy_n, stroke: none, ..spicy_col.enumerate().map(((spicy_k, spicy_cell)) => table.cell(x: spicy_x, y: spicy_k + 1, spicy_cell)))
            measure(if spicy_least { show " ": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_inset
          }
          let tinytable-naturals = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) => spicy_width(spicy_x, spicy_col, false))
          // spicy: a column-group label wider than its columns widens them
          let spicy_spans = ((1, 2, 0, [M]), (4, 5, 0, [95% CI]),)
          let spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, spicy_least) = {
            let spicy_span = spicy_to - spicy_from + 1
            let spicy_t = table(columns: spicy_n, stroke: none, table.cell(x: spicy_from, y: spicy_row, colspan: spicy_span, spicy_label))
            measure(if spicy_least { show " ": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_span * spicy_inset
          }
          for (spicy_from, spicy_to, spicy_row, spicy_label) in spicy_spans {
            let spicy_span = spicy_to - spicy_from + 1
            let spicy_need = spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, false)
            let spicy_have = tinytable-naturals.slice(spicy_from, spicy_to + 1).sum()
            if spicy_need > spicy_have {
              for k in range(spicy_from, spicy_to + 1) {
                tinytable-naturals.at(k) += (spicy_need - spicy_have) / spicy_span
              }
            }
          }
          // spicy: a table wider than the space shrinks by the role of its columns
          let spicy_hyphen = false
          let spicy_wide = false
          if tinytable-naturals.sum() > size.width {
            let spicy_nat = tinytable-naturals
            let spicy_floor = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) =>
              calc.min(spicy_width(spicy_x, spicy_col, true), spicy_nat.at(spicy_x)))
            for (spicy_from, spicy_to, spicy_row, spicy_label) in spicy_spans {
              let spicy_span = spicy_to - spicy_from + 1
              let spicy_need = spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, true)
              let spicy_have = spicy_floor.slice(spicy_from, spicy_to + 1).sum()
              if spicy_need > spicy_have {
                for k in range(spicy_from, spicy_to + 1) {
                  spicy_floor.at(k) = calc.min(spicy_nat.at(k), spicy_floor.at(k) + (spicy_need - spicy_have) / spicy_span)
                }
              }
            }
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
              let spicy_height(spicy_k, spicy_w) = measure(table(columns: range(spicy_k).map(_ => 0pt) + (spicy_w,), stroke: none, ..tinytable-coldata.at(spicy_k).enumerate().map(((spicy_i, spicy_cell)) => table.cell(x: spicy_k, y: spicy_i + 1, spicy_cell)))).height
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
          show table.cell: it => if spicy_hyphen and it.y <= 1 { set text(hyphenate: true); it } else { it }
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
       table.hline(y: 1, start: 1, end: 3, stroke: 0.06em), table.hline(y: 1, start: 4, end: 6, stroke: 0.06em),
       table.hline(y: 2, start: 0, end: 9, stroke: 0.06em),
       table.hline(y: 3, start: 0, end: 9, stroke: 0.06em),
       table.hline(y: 0, start: 0, end: 9, stroke: 0.06em),
          // tinytable lines before
      
          // tinytable header start
          table.header(
            repeat: true,
      [ ], table.cell(colspan: 2, align: center)[M], [ ], table.cell(colspan: 2, align: center)[95% CI], [ ], [ ], [ ],
      [Variable], [A], [B], [Δ], [LL], [UL], [p], [R²], [n],
          ),
          // tinytable header end
      
          // tinytable cell content after
      [y], [4.83], [4.75], [−0.08], [−0.61], [0.46], [.766], [0.00], [40],
      
          // tinytable footer after
      
          table.footer(
            repeat: false,
            // tinytable notes after
          table.cell(align: left, colspan: 9, text(size: 0.9em, [#emph[Note.] N \= 40: A (n \= 20), B (n \= 20). P\-value: t\-test from the linear model. Δ \= B − A. CI \= confidence interval; LL \= lower limit; UL \= upper limit.])),
          ),
          
      
        ) // end table
      
        ]
        })
      
        // tinytable align-figure after
      
      ] // end block
      ) // end figure

