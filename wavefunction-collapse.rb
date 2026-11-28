require 'zlib'
require 'json'
require 'io/console'
require 'stackprof'

class RingQueue
  def initialize(origin_x, origin_y)
    @origin_x = origin_x
    @origin_y = origin_y
    @rings = []
    @min_ring = 0
    @set = {}
  end

  def << x
    ring_ix = (@origin_x - x[0]) ** 2 + (@origin_y - x[1]) ** 2
    unless @set[x]
      @rings[ring_ix] ||= []
      @rings[ring_ix] << x
      @min_ring = ring_ix if @min_ring > ring_ix
      @set[x] = true
    end
  end

  def empty?; @set.empty?; end

  def pop
    ring_ix = (@min_ring ... @rings.length).find do
      ring = @rings[_1]
      !ring.nil? && !ring.empty?
    end
    @min_ring = ring_ix
    r = @rings[ring_ix].pop
    @set.delete r
    r
  end
end

Tile = Struct.new(:name, :ascii, :rotated, :mirrored) do
  attr_accessor :id
  def inspect
    "<Tile name = #{name.inspect} ascii = #{ascii.inspect} " +
      "rotated = #{rotated.is_a?(Tile) ? "Tile #{rotated.name}" : rotated.inspect} " +
      "mirrored = #{mirrored.is_a?(Tile) ? "Tile #{mirrored.name}" : mirrored.inspect}"
  end
end

TileGroup = Struct.new(:name, :ascii, :tiles)

Ruleset = Struct.new(
  :symmetry,  # characterized by the rotation order (1 = no symmetry / 2 / 4), and at most one mirror line (-, /, |, \)
  :tile_symm, # list of tile permutations that generate the ruleset tile symmetries, each stored as a list of cycles
  :tileset,   # list of tiles that can appear in the world
  :tile_groups, # list of named groups of tiles
  :periods,   # list of explicit periodicity rules given for the ruleset
  :rules) do

  # list of tiles defined by the tileset
  def all_tiles; 2 ** tileset.size - 1; end

  # list of tiles permitted by the ruleset, or nil if the ruleset permits no tiles
  def possible_tiles stats = nil
    tiles = all_tiles
    loop do
      new_tiles = tiles
      rules.each do |rule|
        diff = rule.apply_homogenous new_tiles
        stat_rule = rule.source[0] == :symm ? rule.source[1] : rule.id
        stats[stat_rule] += (new_tiles & diff).digits(2).count(1) if diff && stats
        new_tiles &= ~diff if diff
        return nil if new_tiles == 0
      end
      return tiles if new_tiles == tiles
      tiles = new_tiles
    end
  end

  # converts an array of tile objects or indices into its packed representation
  def pack_tiles tiles
    tiles.map{|tile| 2 ** (tile.is_a?(Numeric) ? tile : (tile.id ||= tileset.find_index(tile)))}.sum
    # tileset.map.with_index{|t, i| tiles.include?(t) || tiles.include?(i) ? 2 ** i : 0}.sum
  end

  # converts the packed representation of a set of tiles into an array of tile objects
  def unpack_tiles tiles
    tileset.select.with_index{|t, i| tiles[i] == 1}
  end

  # unpacks set of tiles, applies a block to each of them and repacks the set
  def map_tiles tiles, &key; pack_tiles unpack_tiles(tiles).map(&key); end

  def name_tiles tiles, method: nil, noself: false
    tiles = unpack_tiles(tiles) if tiles.is_a? Integer
    case method
    when :pos
      to_name = tiles.dup
      valid_groups = tile_groups.select{(unpack_tiles(_1.tiles) - tiles).empty?}
      valid_groups.reject!{(tiles - unpack_tiles(_1.tiles)).empty?} if noself
      used_groups = []
      unless valid_groups.empty?
        loop do
          group = valid_groups.max_by{(unpack_tiles(_1.tiles) & to_name).length}
          new_named = unpack_tiles(group.tiles) & to_name
          break if new_named.length < 2
          used_groups << group
          to_name -= new_named
        end
      end
      (used_groups + to_name).map(&:name).join("/")
    when :neg then "/" + name_tiles(tileset - tiles, method: :pos, noself:)
    when nil
      pos = name_tiles(tiles, method: :pos, noself:)
      neg = name_tiles(tiles, method: :neg, noself:)
      pos.length > neg.length ? neg : pos
    else raise "invalid method #{method}"
    end
  end

  def parse_tiles str
    return tileset if str == "/"
    strs = str.split("/", -1)
    if strs[0].empty?
      strs = strs[1..]
      invert = true
    else
      invert = false
    end
    tiles = strs.flat_map do |str|
      r = tileset.find{_1.name == str}
      next [r] if r
      r = tile_groups.find{_1.name == str}
      next unpack_tiles(r.tiles) if r
      raise "invalid tile or tile group name #{str}"
    end
    invert ? tileset - tiles : tiles
  end

  def to_json
    rule_id_map = Hash[rules.map.with_index{|r, i| [r.id, i]}]
    JSON.generate({
      s: symmetry,
      ts: tile_symm,
      t: tileset.map do |t|
        {
          n: t.name,
          a: t.ascii,
          r: t.rotated,
          m: t.mirrored
        }
      end,
      tg: tile_groups.map do |tg|
        {
          n: tg.name,
          a: tg.ascii,
          t: tg.tiles
        }
      end,
      p: periods,
      r: rules.map do |r|
        {
          s: [r.source[0]] + r.source[1..].map{|s| rule_id_map[s]},
          t: r.compressed_tiles
        }
      end
    })
  end

  def add_period(x, y)
    unpack_tiles(possible_tiles).each do |tile|
      rule_tiles = Array.new(y.abs + 1){Array.new(x.abs + 1){all_tiles}}
      if (x < 0) == (y < 0)
        rule_tiles[0][0] = pack_tiles([tile])
        rule_tiles[-1][-1] = pack_tiles(tileset - [tile])
      else
        rule_tiles[0][-1] = pack_tiles([tile])
        rule_tiles[-1][0] = pack_tiles(tileset - [tile])
      end
      rule = Rule.new(self, (rules.map(&:id).max || -1) + 1, [:axiom], rule_tiles)
      self.rules += rule.all_syms
    end

    periods << [x, y]

    if periods.count == 2
      (a, b), (c, d) = periods
      sum_len = (a + c) ** 2 + (b + d) ** 2
      dif_len = (a - c) ** 2 + (b - d) ** 2
      if sum_len < dif_len
        periods << [a + c, b + d]
      elsif dif_len < sum_len
        periods << [a - c, b - d]
      end
    end
  end

  def reduce_sym new_sym
    new_ruleset = Ruleset.new(new_sym, tile_symm, tileset.map(&:dup), tile_groups.map(&:dup), [], [])
    old_rotation, old_mirror = symmetry.chars
    new_rotation, new_mirror = new_sym.chars
    # TODO: carry over period rules

    # step one: align primary mirror. Must be a mirror symmetry in the old ruleset.
    if new_mirror.nil?
      new_ruleset.tileset.each{_1.mirrored = nil}
    elsif old_mirror.nil?
      raise "tried to add mirror symmetry"
    else
      mirror_rotation = (%w{| / - \\}.index(new_mirror) - %w{| / - \\}.index(old_mirror)) % 4
      raise "tried to rotate mirror symmetry" if mirror_rotation * old_rotation.to_i % 4 != 0
      (mirror_rotation * old_rotation.to_i / 4).times do
        new_ruleset.tileset.each{_1.mirrored = tileset[_1.mirrored].rotated}
      end
    end

    # step two: reduce rotational symmetry
    if new_rotation > old_rotation
      raise "tried to add rotational symmetry"
    elsif new_rotation == old_rotation
      nil
    elsif new_rotation == "1"
      new_ruleset.tileset.each{_1.rotated = nil}
    else
      new_ruleset.tileset.each{_1.rotated = tileset[_1.rotated].rotated}
    end

    # step three: copy old rules, keeping track of new IDs. For each symmetry of an old rule,
    # if it isn't a symmetry of an existing new rule, add a new new rule.
    id_map = {}
    rules.each do |old_rule|
      next if old_rule.source[0] == :symm
      id_map[old_rule.id] = []
      new_syms = []
      old_rule.all_syms.each do |old_sym|
        unless new_syms.include? old_sym.tiles
          Rule.new(
            new_ruleset,
            (new_ruleset.rules.map(&:id).max || -1) + 1,
            old_rule.source,
            old_sym.tiles
          ).all_syms.each do
            new_ruleset.rules << _1
            new_syms << _1.tiles
            id_map[old_rule.id] << _1.id
          end
        end
      end
    end

    # step four: remap IDs in conflict rules
    new_ruleset.rules.each do |new_rule|
      next if new_rule.source != :conflict
      new_rule.source = [:conflict] + new_rule.source[1..].flat_map(*id_map)
    end
    new_ruleset
  end
end

def Ruleset.from_json str
  json = JSON.parse str, symbolize_names: true
  tiles = json[:t].map{|t| Tile.new(t[:n], t[:a], t[:r], t[:m])}
  groups = (json[:tg] || []).map{|tg| TileGroup.new(tg[:n], tg[:a], tg[:t])}
  ruleset = Ruleset.new(
    json[:s],
    json[:ts] || [],
    tiles,
    groups,
    json[:p] || [],
    nil
  )
  ruleset.rules = json[:r].map.with_index do |r, i|
    rule = Rule.new(
      ruleset,
      i,
      [r[:s][0].to_sym] + r[:s][1..],
      r[:t]
    )
    rule.decompress_tiles
    rule
  end
  ruleset
end

Rule = Struct.new(
  :ruleset,
  :id,        # unchanging integer identifier within the ruleset
  :source,    # either [:axiom]          - specified by user,
              #        [:symm, id]       - different orientation of another rule,
              #        [#conflict, id..] - impossible configuration proven by some other rules. Must refer to conflict or axiom rules
  :tiles) do # 2d grid of tile sets matching each cell. Any option need to match for the rule to match.

  def sparse
    @sparse ||= tiles.flat_map.with_index do |row, dy|
      row.map.with_index{|tile, dx| [dx, dy, tile]}
    end.select{|_, _, tile| tile != ruleset.all_tiles}
      .map{|x, y, tile| [x, y, ruleset.all_tiles & ~tile]}
      .sort_by{|_, _, tile| -tile.digits(2).count(1)}
  end

  # returns [x, y, c] if the pattern matches at [dx, dy], meaning no c can occur at x, y, or nil if the rule doesn't apply there.
  # A rule is considered matching if its pattern occurs fully within the board, except for up to one cell.
  # If all cells match, an arbitrary one of them is returned.
  def apply_at(board, x, y)
    r = nil
    sparse.each do |dx, dy, tile|
      if board[y + dy][x + dx] & tile != 0
        if r.nil? && board[y + dy][x + dx] & ~tile != 0
          r = [x + dx, y + dy, board[y + dy][x + dx] & ~tile]
        else
          return nil
        end
      end
    end

    r || [x, y, board[y][x]]
  end

  # if the pattern matches on a board composed entirely of one set of tiles, it returns the set of tiles ruled out
  # by this pattern from tme board. Returns 0 otherwise.
  def apply_homogenous(board)
    r = nil
    sparse.each do |_, _, tile|
      if board & tile != 0
        if r.nil? && board & ~tile != 0
          r = board & ~tile
        else
          return nil
        end
      end
    end

    r || board
  end

  # returns every poosition where this rule may need to be reevaluated after a change at the given coordinates.
  def instances_by_diff(board, diff_x, diff_y)
    max_x = board[0].length - tiles[0].length
    max_y = board.length - tiles.length
    sparse.map do |dx, dy, tile|
      rx = diff_x - dx; ry = diff_y - dy
      [rx, ry] if rx >= 0 && ry >= 0 && rx <= max_x && ry <= max_y
    end.compact
  end

  # applies the rule at every poosition that may have been affected by a change at the given coordinates.
  # returns a list of [x, y, c, rx, ry, r] where each [x, y, c] means that no c can occur at [x, y],
  # [rx, ry] are the corresponding coordinates for apply_at and r is the rule.
  def apply_at_diff(board, diff_x, diff_y)
    instances_by_diff(board, diff_x, diff_y).map do |rx, ry|
      diff = apply_at board, rx, ry
      [*diff, rx, ry, self] if diff
    end.compact
  end

  def all_syms
    bitmaps = [tiles]
    case ruleset.symmetry[0]
    when "4"
      3.times do
        bitmaps << bitmaps.last.transpose.map{|row| row.reverse.map{|tile| ruleset.map_tiles(tile, &:rotated)}}
      end
    when "2"
      bitmaps << bitmaps.last.reverse.map{|row| row.reverse.map{|tile| ruleset.map_tiles(tile, &:rotated)}}
    end
    case ruleset.symmetry[1]
    when "-"  then bitmaps += bitmaps.map{|bmp| bmp.reverse.map{|row| row.map{|tile| ruleset.map_tiles(tile, &:mirrored)}}}
    when "\\" then bitmaps += bitmaps.map{|bmp| bmp.transpose.map{|row| row.map{|tile| ruleset.map_tiles(tile, &:mirrored)}}}
    when "|"  then bitmaps += bitmaps.map{|bmp| bmp.transpose.reverse.transpose.map{|row| row.map{|tile| ruleset.map_tiles(tile, &:mirrored)}}}
    when "/"  then bitmaps += bitmaps.map{|bmp| bmp.reverse.transpose.reverse.map{|row| row.map{|tile| ruleset.map_tiles(tile, &:mirrored)}}}
    end

    bitmaps.uniq!
    bitmaps.each do |bitmap|
      ruleset.tile_symm.each do |permutation|
        perm_as_hash = Hash.new{|h, k| h[k] = k}
        permutation.each do |cycle|
          cycle.each_cons(2){|x, y| perm_as_hash[ruleset.tileset[x]] = ruleset.tileset[y]}
          perm_as_hash[ruleset.tileset[cycle.last]] = ruleset.tileset[cycle.first]
        end
        new_bitmap = bitmap.map{|row| row.map{|tile| ruleset.map_tiles(tile, &perm_as_hash)}}
        bitmaps << new_bitmap unless bitmaps.include? new_bitmap
      end
    end

    [self] + bitmaps[1..].map.with_index(1){|bmp, i| Rule.new(ruleset, id + i, [:symm, id], bmp)}
  end

  CONSONANTS = %w{b d f g h k l m n p r s t v w y z  dh ng sh th zh  dzh tsh}
  VOWELS = %w{a e i o u ii uu  ae ai au ei oi ou  ar er ir or ur}
  def hash_phrase(morae = 2, words = 2)
    modulus = (CONSONANTS.length * VOWELS.length * 2) ** (morae * words)
    hash = 0
    tiles.flatten.each{hash = ((hash << ruleset.tileset.length) + _1) % modulus}
    hash.digits(CONSONANTS.length * VOWELS.length * 2).map do |hash_bit|
      consonant = CONSONANTS[hash_bit % CONSONANTS.length]
      vowel = VOWELS[hash_bit / CONSONANTS.length % VOWELS.length]
      if hash_bit / (CONSONANTS.length * VOWELS.length) > 0
        consonant + vowel
      else
        vowel + consonant
      end
    end.each_slice(morae).map{_1.compact.join "'"}.join(" ")
       .gsub(/(?<=(.))'(?=(.))/){"'" if (VOWELS + %w{dh ng th zh dz ts}).include?($1 + $2)}
  end

  B64E = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789[]"
  B64D = Hash[B64E.chars.each_with_index.to_a]
  def compressed_tiles
    tiles.map do |row|
      row.map do |tile|
        bits = tile.to_s(2).rjust(ruleset.tileset.length, "0").reverse
          .gsub(/.{1,6}/){|slice| B64E[slice.ljust(6, "0").to_i(2)]}
      end.join
    end.join "/"
  end

  def decompress_tiles
    if tiles.is_a? Array
      self.tiles = tiles.map{|row| row.map{|cell| ruleset.pack_tiles cell}}
    else
      self.tiles = tiles.split("/").map do |row|
        row.chars.each_slice((ruleset.tileset.count - 1) / 6 + 1).map do |tile|
          tile.map{|char| B64D[char].to_s(2).rjust(6, "0")}.join.reverse.to_i(2)
        end
      end
    end
  end

  def to_s
    h = "rule #{id} - " + case source[0]
                          when :axiom    then "axiom"
                          when :symm     then "different aspect of #{source[1]}"
                          when :conflict then "conflict of #{source[1..]}"
                          end
    d = tiles.map do |row|
      row.map{ruleset.name_tiles(_1)}.join " "
    end.chunk{_1}.map{|k, a| a.length == 1 ? k : "#{k}**#{a.length}"}.join "\n"

    [h, d].join "\n"
  end

  def summary
    w, h = [tiles.length, tiles[0].length].sort
    "Rule ##{id} \"#{hash_phrase}\" (#{sparse.length}/#{w}*#{h}}"
  end
end

# Applies all rules to the given point on the board and any consequent changes
# until no change happens and modifies the stats. If a conflict is detected, returns the new
# rule.
# ruleset - never modified by this function
# board, rule_stats - On happy path, all rules are applied. If a conflict is detected, left unchanged.
# origin_x, origin_y - if set, assumes all rules disjoint with that position have already been applied.
#                      required unless conflict_check_only is set.
# conflict_check_only - if set, rule generation is skipped. Returns true or false indicating whether a conflict was found.
# stop_at - x, y, tiles triple. If set and the given position reached thru given set of possibilities, assumes a conflict.
# renderer - called after each successful rule application on the happy path, and after each successful
#            generalisation while generating a r ule.
def apply_ruleset(ruleset, board, rule_stats, origin_x, origin_y, conflict_check_only = false, stop_at = nil, &renderer)
  return if board.empty? || board[0].empty?
  renderer.call board, rule_stats.values.select{_1.is_a? Numeric}.sum, board.length * board[0].length * (ruleset.tileset.length - 1)
  renderer.call board, rule_stats.values.select{_1.is_a? Numeric}.sum, board.length * board[0].length * (ruleset.tileset.length - 1), [origin_x, origin_x, origin_y, origin_y], hl: true if origin_x
  conflict = false
  undo_log = []
  diff_queue = RingQueue.new(stop_at&.[](0) || origin_x || board[0].length / 2, stop_at&.[](1) || origin_y || board.length / 2)
  possible_tiles = ruleset.possible_tiles
  n_possible_tiles = possible_tiles.digits(2).count(1)
  if origin_x.is_a?(Numeric)
    diff_queue << [origin_x, origin_y]
  else
    (0 ... board.length).each do |y|
      (0 ... board[y].length).each do |x|
        if board[y][x] != possible_tiles
          diff_queue << [x, y]
        end
      end
    end
  end

  while !diff_queue.empty? && !conflict
    prev_diff = diff_queue.pop
    ruleset.rules.each do |rule|
      rule.apply_at_diff(board, *prev_diff).each do |new_diff|
        diff_x, diff_y, diff_c, rule_x, rule_y, _ = new_diff
        board[diff_y][diff_x] &= ~diff_c
        stat_rule = rule.source[0] == :symm ? rule.source[1] : rule.id
        rule_stats[stat_rule] += diff_c.digits(2).count(1)
        if stop_at && stop_at[0] == diff_x && stop_at[1] == diff_y && board[diff_y][diff_x] & ~stop_at[2] == 0
          conflict = :skipped
        else
          conflict = board[diff_y][diff_x] == 0
        end
        undo_log << new_diff
        diff_queue << [diff_x, diff_y]
        renderer.call board, rule_stats.values.select{_1.is_a? Numeric}.sum, board.length * board[0].length * (ruleset.tileset.length - 1), [diff_x, diff_x, diff_y, diff_y]
        break if conflict
      end
      break if conflict
    end
  end

  return conflict if conflict_check_only

  return unless conflict

  # rule generation:
  # first, we quickly discard all tiles that didn't even participate in conflict detection;
  # second, we find the last tile participating in conflict detection that by alone
  #   causes a conflict against the board (origin)
  # third, we disccard all tiles that are not required to detect conflict,
  #   starting from least constrained tiles, working in toward the origin point
  # fourth, for each remaining tile, we remove it from the new rule, apply all other rules fully,
  #   and then find the smallest set of constraints that still generates a conflict

  # phase one: trace the undo log

  new_rule_tiles = Hash.new{0}
  inferred_tiles = Hash.new(0)
  undo_log.reverse.each.with_index do |entry, entry_ix|
    diff_x, diff_y, diff_c, rule_x, rule_y, rule = entry
    board[diff_y][diff_x] |= diff_c
    next if !new_rule_tiles.empty? && !new_rule_tiles.include?([diff_x, diff_y])
    entry << :x
    stat_rule = rule.source[0] == :symm ? rule.source[1] : rule.id
    inferred_tiles[[diff_x, diff_y]] |= diff_c if entry_ix > 0
    rule.sparse.each do |x, y, c|
      if entry_ix == 0 || diff_x != rule_x + x || diff_y != rule_y + y
        (0..ruleset.tileset.count).each{new_rule_tiles[[rule_x + x, rule_y + y]] |= c}
      end
    end
  end

  new_rule_min_x, new_rule_max_x = (new_rule_tiles.keys.map{|x, _| x} + [origin_x]).minmax
  new_rule_min_y, new_rule_max_y = (new_rule_tiles.keys.map{|_, y| y} + [origin_y]).minmax
  rule_bitmap = [*new_rule_min_y .. new_rule_max_y].map{[*new_rule_min_x .. new_rule_max_x].map{ruleset.all_tiles}}
  new_rule_tiles.keys.each{|x, y| rule_bitmap[y - new_rule_min_y][x - new_rule_min_x] &= board[y][x]}

  # phase two: find the last conflict

  rule_bitmap.each{|row| row.map!{_1 == possible_tiles ? ruleset.all_tiles : _1}}
  renderer.call rule_bitmap, 0, rule_bitmap.length * rule_bitmap[0].length

  inferred_tiles[[origin_x, origin_y]] = ruleset.all_tiles & ~board[origin_y][origin_x]
  rule_bitmap[origin_y - new_rule_min_y][origin_x - new_rule_min_x] = ruleset.all_tiles
  applied_bitmap = rule_bitmap.map &:dup
  board[origin_y][origin_x] = ruleset.all_tiles
  inferred_tiles = inferred_tiles.to_a
  inferred_tiles[... -1] = inferred_tiles[... -1].select do |(origin_x, origin_y), origin_c|
    rule_bitmap[origin_y - new_rule_min_y][origin_x - new_rule_min_x].digits(2).count(1) <= 2
  end

  progress_bar = []
  (origin_x, origin_y), origin_c = inferred_tiles.reject do |(new_origin_x, new_origin_y), new_origin_c|
    d2 = (new_origin_x - origin_x) ** 2 + (new_origin_y - origin_y) ** 2
    ruleset.periods.any? do |px, py|
      (new_origin_x - origin_x - px) ** 2 + (new_origin_y - origin_y - py) ** 2 < d2 ||
      (new_origin_x - origin_x + px) ** 2 + (new_origin_y - origin_y + py) ** 2 < d2
    end
  end.find do |(origin_x, origin_y), origin_c|
    renderer.call rule_bitmap, progress_bar.sort, inferred_tiles.length
    renderer.call rule_bitmap, progress_bar.sort, inferred_tiles.length,
      [origin_x - new_rule_min_x, origin_x - new_rule_min_x,
       origin_y - new_rule_min_y, origin_y - new_rule_min_y], hl: true
    new_bitmap = applied_bitmap.map &:dup
    new_bitmap[origin_y - new_rule_min_y][origin_x - new_rule_min_x] &= ~origin_c
    t = Time.now
    r = apply_ruleset(ruleset, new_bitmap, Hash.new(0), origin_x - new_rule_min_x, origin_y - new_rule_min_y, true) {}
    progress_bar << Time.now - t
    r
  end
  if origin_x.nil?
    (origin_x, origin_y), origin_c = inferred_tiles.last
  end
  origin_x -= new_rule_min_x
  origin_y -= new_rule_min_y
  rule_bitmap[origin_y][origin_x] &= ~origin_c
  raise "bug" if rule_bitmap[origin_y][origin_x] == 0

  # phase three: discard full tiles

  new_bitmap = rule_bitmap.map{|row| row.map{|tile| tile & (tile - 1) == 0 ? tile : ruleset.all_tiles}}
  if apply_ruleset(ruleset, new_bitmap, Hash.new(0), nil, nil, true) {}
    rule_bitmap.each{|row| row.map!{|tile| tile & (tile - 1) == 0 ? tile : ruleset.all_tiles}}
    renderer.call rule_bitmap, 0, 1
  end

  coord_iter = [*0 ... rule_bitmap.length].product([*0 ... rule_bitmap[0].length])
    .select{|y, x| rule_bitmap[y][x].digits(2).count(1) < n_possible_tiles && [x, y] != [origin_x, origin_y]}
    .sort_by{|y, x| [
      rule_bitmap[y][x].digits(2).count(1),
      (origin_x - x) ** 2 + (origin_y - y) ** 2,
      y, x
    ]}.reverse
  progress_bar = []
  progress_bar_length = [coord_iter.length, 1].max

  renderer.call rule_bitmap, progress_bar.sort.map(&:last), progress_bar_length,
    [origin_x, origin_x, origin_y, origin_y], hl: true
  coord_iter.each.with_index do |(y, x), ix|
    y, x = coord_iter[ix]
    cell_bits = rule_bitmap[y][x].digits(2).count(1)
    renderer.call rule_bitmap, progress_bar.sort.map(&:last), progress_bar_length, [x, x, y, y], hl: true
    new_bitmap = rule_bitmap.map{|row| row.dup}
    new_bitmap[y][x] = ruleset.all_tiles
    t = Time.now
    r = apply_ruleset(ruleset, new_bitmap, Hash.new(0),
                       nil, nil, true, [x, y, rule_bitmap[y][x]]) {}
    if r
      rule_bitmap[y][x] = ruleset.all_tiles
      progress_bar << [1, Time.now - t]
    else
      progress_bar << [0, Time.now - t]
    end
    renderer.call rule_bitmap, progress_bar.sort.map(&:last), progress_bar_length,
                  [x, x, y, y], hl: x == origin_x && y == origin_y
  end

  # phase four: discard individual constraints

  coord_iter = [*0 ... rule_bitmap.length].product([*0 ... rule_bitmap[0].length])
    .select{|y, x| rule_bitmap[y][x].digits(2).count(1) < ruleset.tileset.length - 1}
    .sort_by{|y, x| [
      origin_x == x && origin_y == y ? 1 : 0,
      rule_bitmap[y][x].digits(2).count(1),
      (origin_x - x) ** 2 + (origin_y - y) ** 2,
      y, x
    ]}.reverse
  progress_bar = []
  progress_bar_length = coord_iter.length * (n_possible_tiles)

  coord_iter.each.with_index do |(y, x), ix|
    renderer.call rule_bitmap, progress_bar.sort.map(&:last), progress_bar_length, [x, x, y, y], hl: true
    bitmap_without = rule_bitmap.map(&:dup)
    bitmap_without[y][x] = ruleset.all_tiles
    t = Time.now
    if apply_ruleset(ruleset, bitmap_without, Hash.new(0),
                       nil, nil, true) {}
      raise "There's a conflict if #{[x, y]} is removed. We should have noticed earlier."
    end
    progress_bar << [0, Time.now - t]
    rule_bitmap[y][x] |= ruleset.all_tiles & ~bitmap_without[y][x]
    # tile_iter = (0 ... rulese.tileset.count).select{|tile| rule_bitmap[y][x] & 2 ** tile == 0}
    progress_bar_length -= (possible_tiles & rule_bitmap[y][x]).digits(2).count(1) - 1
    if coord_iter.length > 1
      (0 ... ruleset.tileset.count).each do |tile|
        next if possible_tiles & 2 ** tile == 0
        renderer.call rule_bitmap, progress_bar.sort.map(&:last), progress_bar_length, [x, x, y, y], hl: true
        if rule_bitmap[y][x] & 2 ** tile == 0
          new_bitmap = bitmap_without.map(&:dup)
          new_bitmap[y][x] = rule_bitmap[y][x] | 2 ** tile
          t = Time.now
          if apply_ruleset(ruleset, new_bitmap, Hash.new(0),
              nil, nil, true, [x, y, rule_bitmap[y][x]]
                          ) {}
            rule_bitmap[y][x] |= 2 ** tile
            progress_bar << [2, Time.now - t]
          else
            progress_bar << [1, Time.now - t]
          end
        end
      end
    end
    renderer.call rule_bitmap, progress_bar.sort.map(&:last), progress_bar_length, [x, x, y, y], hl: false
  end

  #we do one last run to collect conflict stats because the previous run may have taken a shortcut
  conflict_stats = Hash.new(0)
  apply_ruleset(ruleset, rule_bitmap.map(&:dup), conflict_stats, nil, nil, true) {}

  rule_bitmap.shift while rule_bitmap.first.all? {|tile| tile == ruleset.all_tiles}
  rule_bitmap.pop while rule_bitmap.last.all? {|tile| tile == ruleset.all_tiles}
  rule_bitmap.each &:shift while rule_bitmap.all?{|row| row.first == ruleset.all_tiles}
  rule_bitmap.each &:pop   while rule_bitmap.all?{|row| row.last  == ruleset.all_tiles}
  Rule.new(ruleset,
           ruleset.rules.map{_1.id}.max + 1,
           [:conflict] + conflict_stats.keys.select{conflict_stats[_1] > 0},
           rule_bitmap)
end

class String
  def display_length; gsub(/\e.*?m/,"").length; end
  def highlight; gsub(/^|\e\[0m/, "\\&\e[7m") + "\e[0m"; end
end

def normalize_tiles(tileset)
  h = tileset.map{|x| x.ascii.length}.max
  w = tileset.flat_map{|x| x.ascii.map{_1.display_length}}.max
  w = 1 if w == 0
  tileset.each do |tile|
    tile.ascii.each{_1 << ' ' until _1.display_length == w; _1 << "\e[0m" unless _1.end_with? "\e[0m"}
    tile.ascii << ' ' * w until tile.ascii.length == h
  end
end
def prompt_ascii(name, optional)
  puts "#{"(optional) " if optional}#{name} appearance (use #bbbbbb/ffffff; or #bbb/fff to set background and foreground color,"
  puts "#bbbbbb; or #bbb; to set only the background, or #; to reset both; use empty line to end input/:"
  ascii = []
  until (line = gets.chomp).empty?
    line.gsub!(/\#(?:(\h{6})(?:\/(\h{6}))?)?\;/) do
      if $1.nil?
        "\e[0m"
      elsif $2.nil?
        "\e[48;2;%d;%d;%dm" % $1.scan(/../).map{_1.to_i(16)}
      else
        "\e[48;2;%d;%d;%dm\e[38;2;%d;%d;%dm" % ($1 + $2).scan(/../).map{_1.to_i(16)}
      end
    end
    line.gsub!(/\#(?:(\h{3})(?:\/(\h{3}))?)?\;/) do
      if $1.nil?
        "\e[0m"
      elsif $2.nil?
        "\e[48;2;%d;%d;%dm" % $1.scan(/./).map{17 * _1.to_i(16)}
      else
        "\e[48;2;%d;%d;%dm\e[38;2;%d;%d;%dm" % ($1 + $2).scan(/./).map{17 * _1.to_i(16)}
      end
    end
    ascii << line
  end
  ascii unless ascii.empty? && optional
end

def prompt_tiles(ruleset, name)
  def prompt_tile(name, rotated, mirrored)
    puts
    ascii = prompt_ascii("tile #{name}", false)
    case rotated
    when :"4"
      print "tile rotated clockwise: "
      rotated = gets.chomp
    when :"2"
      print "tile rotated 180 degrees: "
      rotated = gets.chomp
    when :"1"
      rotated = name
    end
    case mirrored
    when :-
      print "tile flipped vertically: "
      mirrored = gets.chomp
    when :|
      print "tile flipped horizontally: "
      mirrored = gets.chomp
    when :/
      print "tile flipped along falling diagonal: "
      mirrored = gets.chomp
    when :"\\"
      print "tile flipped along rising diagonal: "
      mirrored = gets.chomp
    end
    Tile.new name, ascii, rotated, mirrored
  end

  tile_by_name = {}
  tile_by_mirror = {}

  symm_r = ruleset.symmetry[0].to_sym
  symm_m = ruleset.symmetry[1]&.to_sym

  i0 = prompt_tile(name, symm_r, symm_m)
  tile_by_name[i0.name] = i0
  tile_by_mirror[i0.mirrored] = i0.name
  if i0.rotated.is_a? String
    i0.rotated = tile_by_name[i0.rotated] ||
      prompt_tile(i0.rotated, symm_r == :"2" ? i0 : symm_r, tile_by_mirror[i0.rotated] || symm_m)
  end
  i1 = i0.rotated
  tile_by_name[i1.name] = i1
  tile_by_mirror[i1.mirrored] = i1.name
  if i1.rotated.is_a? String
    i1.rotated = tile_by_name[i1.rotated] ||
      prompt_tile(i1.rotated, symm_r, tile_by_mirror[i1.rotated] || symm_m)
    raise "rotating different tiles shouldn't give the same tile" if i1.rotated == i1
  end
  i2 = i1.rotated
  tile_by_name[i2.name] = i2
  tile_by_mirror[i2.mirrored] = i2.name
  if i2.rotated.is_a? String
    raise "rotating three times shouldn't result in a previous state" if tile_by_name[i2.rotated]
    i2.rotated = prompt_tile(i2.rotated, i0, tile_by_mirror[i2.rotated] || symm_m)
  end
  i3 = i2.rotated
  tile_by_name[i3.name] = i3
  tile_by_mirror[i3.mirrored] = i3.name

  if symm_m.nil?
    return [i0, i1, i2, i3].uniq
  end

  if [i0, i1, i2, i3].map{tile_by_name.include? _1.mirrored}.uniq.count != 1
    raise "all mirrored tiles should map to new tiles, or none should"
  end

  i0.mirrored = tile_by_name[i0.mirrored] || prompt_tile(i0.mirrored, nil, i0) if i0.mirrored.is_a? String
  tile_by_name[i0.mirrored.name] = i0.mirrored
  i1.mirrored = tile_by_name[i1.mirrored] || prompt_tile(i1.mirrored, i0.mirrored, i1) if i1.mirrored.is_a? String
  tile_by_name[i1.mirrored.name] = i1.mirrored
  i2.mirrored = tile_by_name[i2.mirrored] || prompt_tile(i2.mirrored, i1.mirrored, i2) if i2.mirrored.is_a? String
  tile_by_name[i2.mirrored.name] = i2.mirrored
  i3.mirrored = tile_by_name[i3.mirrored] || prompt_tile(i3.mirrored, i2.mirrored, i3) if i3.mirrored.is_a? String
  tile_by_name[i3.mirrored.name] = i3.mirrored
  i0.mirrored.rotated = i3.mirrored

  [i0, i1, i2, i3, i0.mirrored, i1.mirrored, i2.mirrored, i3.mirrored].uniq
end

# formats a table using vertical wrapping. If given an array of arrays, aligns cells with each other vertically.
def vwrap tbl
  return "" if tbl.empty?
  col_widths = (1 .. tbl.length).lazy.map do |n_cols|
    tbl.each_slice((tbl.length - 1) / n_cols + 1).map do |slice|
      n_subcols = slice.map{|row| row.is_a?(Array) ? row.length : 1}.max
      (0 ... n_subcols).map do |ix_subcol|
        slice.map do |row|
          (row.is_a?(Array) ? row[ix_subcol] : ix_subcol == 0 ? row : nil).to_s.length
        end.max
      end
    end
  end.take_while do |col_widths|
    col_widths.flatten.sum + col_widths.flatten.count + 2 * col_widths.count - 1<= IO.console.winsize[1]
  end.to_a.last

  n_rows = (tbl.length - 1) / col_widths.count + 1
  tbl.each_slice(n_rows).to_a.each{_1 << "" until _1.length == n_rows}.transpose.map do |row|
    row.zip(col_widths).map do |subrow, subcol_widths|
      subcol_widths.zip(subrow.is_a?(Array) ? subrow : [subrow]).map{|w, c| c.to_s.ljust w}.join " "
    end.join " | "
  end.join "\n"
end

def progress_bar progress, text = "", width
  on_cells = ((width - 2) * progress.clamp(0 .. 1))
  if on_cells > text.length
    text = text.ljust(width - 2)
    text[on_cells.floor] = (0x2590 - on_cells % 1 * 8).floor.chr(Encoding::UTF_8) if on_cells % 1 != 0
    (text + "]").insert(on_cells.floor, "\e[0m")
                .insert(0, "[\e[107;30m")
  else
    bg = (on_cells % 1 * 256).floor
    fg = bg > 127 ? 30 : 97
    (text.ljust(width - 2) + "]")
      .insert(on_cells.floor + 1, "\e[0m")
      .insert(on_cells.floor, "\e[48;2;#{bg};#{bg};#{bg};#{fg}m")
      .insert(0, "[\e[107;30m")
  end
end

def bucketed_progress_bar progress, text = "", width
  plte = {blank: [0, 0, 0],
          removed: [255, 255, 0],
          kept: [255, 0, 0],
          skipped: [0, 255, 0],
          head: [255, 255, 255]}

  def bucket_rgb bucket, plte
    return [0, 0, 0] if bucket.nil? || bucket.empty?
    r = 0
    g = 0
    b = 0
    bucket.each {|n| r += plte[n][0] ** 2; g += plte[n][1] ** 2; b += plte[n][2] ** 2}
    [((r / bucket.length) ** 0.5).floor,
     ((g / bucket.length) ** 0.5).floor,
     ((b / bucket.length) ** 0.5).floor]
  end

  bucket_volume = Rational(progress.length, 2 * (width - 2)).ceil
  buckets = progress.each_slice(bucket_volume).to_a
  bucket_width = 2 * (width - 2) / buckets.length
  buckets = buckets.flat_map{[_1] * bucket_width}

  if progress[0].is_a?(Symbol) && bucket_volume > 1
    buckets.each_cons(2) do |left, right|
      data = left + right
      data.sort_by!{|elem| [right.include?(elem) ? 1 : 0, data.index(elem)]}
      left.replace data[...bucket_volume]
      right.replace data[bucket_volume...]
    end
  elsif progress[0].is_a? Numeric
    xs = progress.grep(Numeric)
    avg = xs.sum / xs.count
    std_dev = (xs.map{(_1 - avg) ** 2.0}.sum / (xs.count - 1)) ** 0.5
    min, max = xs.minmax
    min = avg - 1.4 * std_dev if min < avg - 1.4 * std_dev
    max = avg + 1.4 * std_dev if max > avg + 1.4 * std_dev
    max += 1 if min == max
    plte = lambda do |n|
      return [0, 0, 0] if n == :blank
      n = (min - n).fdiv(min - max).clamp(0..1)
      [255 * n ** 0.5, 255 * (1 - n) ** 0.5, 0]
    end
  end

  text = buckets.each_slice(2).zip(text.chars).map do |(left, right), char|
    if char
      rgb = bucket_rgb(left + (right), plte)
      fg = rgb[1] > 127 ? "30" : "97"
      bg = "48;2;#{rgb.join ";"}"
    else
      char = "\u258c"
      fg = "38;2;#{bucket_rgb(left, plte).join(";")}"
      bg = "48;2;#{bucket_rgb(right, plte).join(";")}"
    end
    "\e[#{fg};#{bg}m#{char}"
  end.join
  "[#{text}\e[0m]"
end

Cline = Struct.new(:x, :y)
Pline = Struct.new(:x, :y)
Wline = Struct.new(:x, :y)
Reverse = Struct.new(:inner)

def generate ruleset, method, w, h, seeded, quiet = 2, tiles, tiles_priority
  tile_groups = ruleset.tile_groups.sort_by{_1.tiles.digits(2).count(1)}
  possible_tiles = ruleset.possible_tiles
  render = proc do |board, n, d, diff = nil, hl: false|
    print "\e[H\e[?25l"
    full_draw = diff.nil?
    diff ||= [0, board[0].length - 1, 0, board.length - 1]
    tw = ruleset.tileset[0].ascii[0].display_length
    th = ruleset.tileset[0].ascii.length
    (diff[2] .. diff[3]).each do |y|
      (0 ... th).each do |ty|
        print "\e[#{th * y + ty + 1};#{diff[0] * tw + 1}H"
        print (diff[0] .. diff[1]).map{|x|
          tiles = board[y][x] & possible_tiles
          n_tiles = tiles.digits(2).count(1)
          if n_tiles == 1
            ruleset.unpack_tiles(tiles)[0].ascii[ty]
          else
            group = tile_groups.find{|tg| !tg.ascii.nil? && tiles & ~tg.tiles == 0} if tiles != 0
            if group
              group.ascii[ty]
            else
              rgb = if n_tiles == possible_tiles.digits(2).count(1)
                      64
                    else
                      (255 - 160 * (n_tiles.fdiv(possible_tiles.digits(2).count(1)))).to_i
                    end
              str = [tiles.digits(2).count(1), 10 ** tw - 1].min.to_s.rjust(tw)
              "\e[38;2;#{rgb};#{rgb};#{rgb}m#{str}\e[0m"
            end
          end
        }.map{hl ? _1.highlight : _1}.join
        print "\e[K" if full_draw
      end
    end
    print "\e[#{board.length * th + 1};1H"
    print case n
    when Integer
      progress_bar(n.fdiv(d), "%d / %d" % [n, d], IO.console.winsize[1] - 1)
    when Float
      progress_bar(n / d, "%.2f / %d" % [n, d], IO.console.winsize[1] - 1)
    when Array
      bucketed_progress_bar(n + [:blank] * (d - n.length), "", IO.console.winsize[1] - 1)
    end
    print "\e[J\e[?25h"
  end

  randomization = nil
  ruled_out_buffer = []
  reverse_method = method.is_a? Reverse
  method = method.inner if reverse_method
  loop do
    if randomization.nil? || seeded == :unseeded
      randomization = [*0 ... w].product([*0 ... h]).map do |x, y|
        [x, y, [*0 ... ruleset.tileset.length].map{2 ** _1}.sort_by{|t| [t & tiles == 0 ? 1 : 0, rand]}]
      end
      if method == :drizzle
        randomization = randomization.flat_map{|x, y, ts| ts.map{|t| [x, y, ruleset.all_tiles - t]}}
                                     .sort_by{|x, y, t| [t & tiles == 0 ? 0 : 1, rand]}
      else
        randomization = randomization.shuffle.flat_map{|x, y, ts| ts.map{|t| [x, y, t]}}
      end
      if tiles_priority
        randomization += [*0 ... w].product([*0 ... h]).map{|x, y| [x, y, tiles]}.shuffle
      end
    end

    stats = Hash[ruleset.rules.select{_1.source[0] != :symm}.map{[_1.id, 0]}]
    last_old_rule = stats.keys.max
    stats[:g] = 0
    if possible_tiles.nil?
      puts "no solution"
      return
    end
    board = Array.new(h){Array.new(w){possible_tiles}}
    rsr_undo_log = []

    order_method = reverse_method ? :max_by : :min_by
    loop do
      x, y, t = randomization.select{|x, y, t| board[y][x] & ~t != 0 && board[y][x] & t != 0}.send order_method do |x, y, t|
        [
          tiles_priority && t == tiles ? 0 : 1,
          case method
          when :drizzle, :rain then 0
          when :pour then (x - w / 2) ** 2 + (y - h / 2) ** 2
          when :wpour then ((x - w / 2) ** 2 + (y - h / 2) ** 2) * board[y][x].digits(2).count(1)
          when Cline, Pline, Wline
            line_score = ((x - w / 2) * method.y - (y - h / 2) * method.x).abs
            line_score = line_score / (method.x ** 2 + method.y ** 2) ** 0.5
            line_score = line_score.round if method.is_a?(Cline)
            line_score = (line_score + 1) * board[y][x].digits(2).count(1) if method.is_a?(Wline)
            [line_score, (x - w / 2) ** 2 + (y - h / 2) ** 2]
          when :lex then [-y, x]
          when :wfcr then board[y][x].digits(2).count(1)
          when :wfcp then [board[y][x].digits(2).count(1), (x - w / 2) ** 2 + (y - h / 2) ** 2]
          when :wfcl then [board[y][x].digits(2).count(1), -y, x]
          end
        ]
      end
      break if x.nil? || ruleset.possible_tiles.nil?

      if rsr_undo_log[0] && rsr_undo_log[0][0] == [x, y, t]
        rule = rsr_undo_log.min_by{[_1[1].sparse.length, _1[1].tiles.length * _1[1].tiles[0].length]}[1]
        ruleset.rules += rule.all_syms
        stats[rule.id] = :back
        if quiet < 2
          puts "conflict detected; selecting from #{rsr_undo_log.length} singular rules"
          rsr_undo_log.each{|k, r| puts (r == rule ? ">" : " ") + " #{r.summary} @ #{k}"}
        end
        break
      end

      new_stats = stats.dup
      new_stats[:g] += (board[y][x] & ~t).digits(2).count(1)
      new_board = board.map(&:dup)
      new_board[y][x] &= t
      new_rule = apply_ruleset ruleset, new_board, new_stats, x, y, &render
      if new_rule
        new_rules = new_rule.all_syms
        ruleset.rules += new_rules

        ruleset.rules.sort_by!.with_index do |rule, ix|
          [(rule.source[0] == :symm ? -stats[rule.source[1]] : -stats[rule.id] rescue -stats.values.select{_1.is_a? Numeric}.max - 1), rule.source[0], ix]
        end
        stats[new_rule.id] = 0
        if quiet < 1
          puts "\nnew #{new_rule.summary}; now at #{ruleset.rules.count} rules"
          puts "#{rsr_undo_log.length} rule#{"s" unless rsr_undo_log.length == 1} recently removed as singular" unless rsr_undo_log.empty?
          puts new_rule
          puts "rule stats:"
          puts vwrap stats.to_a
          puts "#{stats.values.select{_1.is_a? Numeric}.sum} total"
          puts "press enter to continue"
          gets
        end

        new_board = board.map(&:dup)
        new_stats = stats.dup
        if stats[:g] == 0
          ruled_out_buffer += ruleset.unpack_tiles(possible_tiles - (ruleset.possible_tiles || 0))
          conflict = ruleset.possible_tiles.nil?
          unless conflict
            possible_tiles = ruleset.possible_tiles
            new_board.each{_1.map!{possible_tiles}}
          end
        else
          conflict = apply_ruleset(ruleset, new_board, new_stats, nil, nil, true, &render)
        end
        stats[new_rule.id] = :gone
        if new_stats[new_rule.id] == 1 && seeded == :rsr && !rsr_undo_log.any?{|_, r| r == new_rule}
          ruleset.rules.reject!{_1.id == new_rule.id || _1.source == [:symm, new_rule.id]}
          randomization.delete [x, y, t]
          randomization << [x, y, t]
          rsr_undo_log << [[x, y, t], new_rule]
        elsif conflict
          stats = new_stats
          board[y][x] = 0
          render[board, stats.values.reduce(&:+), board.length * board[0].length * (ruleset.tileset.length)]
          rsr_undo_log = []
          if seeded.nil?
            puts "conflict; aborting"
            return
          elsif ruleset.possible_tiles.nil?
            puts "conflict; no candidates left"
          else
            puts "conflict; retrying"
            if seeded == :split_sym
              ruleset.rules.each do |rule|
                if rule.source[0] == :symm
                  parent_rule = ruleset.rules.find{_1.id == rule.source[1]}
                  if parent_rule.source[0] == :conflict && parent_rule.id <= last_old_rule && stats[parent_rule.id] == 1
                    rule.source = parent_rule.source
                    stats[rule.id] = :new
                  end
                end
              end
            end
            break
          end
        else
          board = new_board
          stats = new_stats
          rsr_undo_log = []
        end
      else
        board = new_board
        stats = new_stats
        rsr_undo_log = []
      end
    end
    ruleset.rules.sort_by!.with_index do |rule, ix|
      [(rule.source[0] == :symm ? -stats[rule.source[1]] : -stats[rule.id] rescue -stats.values.select{_1.is_a? Numeric}.max - 1), rule.source[0], ix]
    end

    ruleset.possible_tiles(stats)
    unless stats.values.include?(:back) || stats[:g] == 0
      rules_deleted = ruleset.rules.select do
        _1.id <= last_old_rule && (_1.source[0] == :conflict && stats[_1.id] == 0)
      end.each do |to_delete, _|
        ruleset.rules.select{_1.source[0] == :conflict && _1.source.include?(to_delete.id)}.each do |child_rule|
          child_rule.source = child_rule.source - [to_delete.id] | to_delete.source[1..]
        end
      puts "#{to_delete.summary} purged"
      ruleset.rules.reject!{_1.id == to_delete.id || _1.source == [:symm, to_delete.id]}
      end
    end

    if quiet < 2
      puts "rule stats:"
      puts vwrap stats.to_a
      puts "#{stats.values.select{_1.is_a? Numeric}.sum} total"
      puts
      puts ("+ %s | - %s | %s" % [
        ruleset.rules.select{_1.id > last_old_rule && _1.source[0] != :symm},
        rules_deleted || [],
        ruleset.rules.select{_1.source[0] == :conflict}
      ].map{|rules|
        rules.map{_1.sparse.length}.tally.to_a.sort.map{|k, v| v == 1 ? k : "#{v}x#{k}"}.join(" ")
      }).sub("-  | ", "")
    end

    old_tiles = ruleset.unpack_tiles(possible_tiles)
    new_tiles = ruleset.unpack_tiles(ruleset.possible_tiles || 0)
    ruled_out_buffer |= old_tiles - new_tiles
    if quiet < 2
      puts "\e[91mruled out tiles: #{ruleset.name_tiles(ruled_out_buffer, method: :pos)}\e[0m" unless ruled_out_buffer.empty?
      puts "candidate tiles: #{ruleset.name_tiles(new_tiles, method: :pos)}" unless new_tiles.empty?
      ruled_out_buffer = []

      ruleset.rules.sort_by!.with_index do |rule, ix|
        [(rule.source[0] == :symm ? -stats[rule.source[1]] : -stats[rule.id] rescue - stats.values.select{_1.is_a? Numeric}.max - 1), rule.source[0], ix]
      end
    end
    possible_tiles = ruleset.possible_tiles
    if board.all?{|row| row.all?{_1 & (_1 - 1) == 0}}
      puts "success"
      return
    end
    gets if quiet < 2 && possible_tiles
  end
end

if $0 == __FILE__
  ruleset = nil
  loop do
    print "WFC> "
    case gets.chomp
    when /^new ruleset ([124][\\\/\-\|]?)$/
      ruleset = Ruleset.new $1, [], [], [], [], []
      puts "ok"
    when /^add tile (\S+)$/
      if !ruleset
        puts "ruleset must be defined before tiles"
        next
      end
      if !ruleset.rules.empty?
        puts "tiles must be defined before rules"
        next
      end
      tiles = prompt_tiles ruleset, $1
      error = tiles.map(&:name) & (ruleset.tileset | ruleset.tile_groups).map(&:name)
      if error.empty?
        ruleset.tileset += tiles
        tiles.each do |tile|
          tile.rotated = ruleset.tileset.find_index tile.rotated
          tile.mirrored = ruleset.tileset.find_index tile.mirrored
        end
        puts "ok"
      else
        puts "#{error.inspect} already defined, discarding #{tiles.count} tiles"
      end
    when /^add tile group (\S+) (\S+)$/
      if !ruleset
        puts "ruleset must be defined before tiles"
        next
      end
      tiles = ruleset.parse_tiles($2)
      ascii = prompt_ascii("tile group", true)
      if (ruleset.tileset | ruleset.tile_groups).any?{_1.name == $1}
        puts "tile or group with this name has already been defined"
        next
      end
      ruleset.tile_groups << p(TileGroup.new($1, ascii, ruleset.pack_tiles(tiles)))
    when /^add tile symmetry (.+)$/
      begin
        new_symm = $1.split(" ").map do |cycle_str|
          cycle = cycle_str.split("/").map do |tile_str|
            tile = ruleset.tileset.find_index{_1.name == tile_str}
            raise "#{tile_str} not found in current ruleset" unless tile
            tile
          end
          if cycle.length == 1
            raise "length-1 cycles don't need to be included in symmetry description. Did you forget a /?"
          end
          cycle
        end
        flat_symm = new_symm.flatten
        if flat_symm.length != flat_symm.uniq.length
          raise "each tile should appear at most once in any tile permutation"
        end
        ruleset.tile_symm << new_symm
        puts "ok"
      rescue
        p $!
        p $@
      end
    when /^reduce symmetry ([124][-\\|\/]?)$/
      ruleset = ruleset.reduce_sym $1
      puts "ok"
    when /^add rule(?: (.+))?$/
      begin
        raise "no tiles defined" if ruleset.nil? || ruleset.tileset.empty?
        if $1.nil?
          strs = []
          loop{str = gets.chomp; break if str.empty?; strs << str}
        else
          strs = [$1]
        end
        strs = strs
          .flat_map{|str| str.split(%r"(?<!/)//(?!/)")}
          .flat_map{|str| str.strip =~ /^(.+)\*\*(\d+)$/ ? [$1] * $2.to_i : [str]}
        raise "rule must include at least one tile" if strs.empty?
        rule_tiles = strs.map do |row_str|
          row_str.gsub!(/(\S+)\*(\d+)/){([$1] * $2.to_i).join " "}
          row_str.split(" ").map do |tile_str|
            ruleset.pack_tiles(ruleset.parse_tiles(tile_str))
          end
        end
        raise "pattern must be a rectangle" unless rule_tiles.all?{_1.length == rule_tiles[0].length}
        rule = Rule.new(ruleset, (ruleset.rules.map(&:id).max || -1) + 1, [:axiom], rule_tiles)
        new_rules = rule.all_syms
        ruleset.rules += new_rules
        puts "ok; #{rule.summary} added"
      rescue
        puts $!.message
        p $@
      end
    when /^add period (-?\w)(\w)$/
      if $1.to_i(36) == 0 && $2.to_i(36) == 0
        puts "period cannot be zero"
        break
      end
      ruleset.add_period($1.to_i(36), $2.to_i(36))
      puts "ok"
    when /^add period (-?\d+) (-?\d+)$/
      if $1.to_i == 0 && $2.to_i == 0
        puts "period cannot be zero"
        break
      end
      ruleset.add_period($1.to_i, $2.to_i)
      puts "ok"
    when /^add period (\w)(\w)(\w)(\w)$/
      if $1.to_i(36) == 0 && $2.to_i(36) == 0 || $3.to_i(36) == 0 && $4.to_i(36) == 0
        puts "period cannot be zero"
        break
      end
      ruleset.add_period($1.to_i(36), $2.to_i(36))
      ruleset.add_period($3.to_i(36), -$4.to_i(36))
      puts "ok"
    when /^add period (\d+) (\d+) (\d+) (\d+)$/
      if $1.to_i == 0 && $2.to_i == 0 || $3.to_i == 0 && $4.to_i == 0
        puts "period cannot be zero"
        break
      end
      ruleset.add_period($1.to_i, $2.to_i)
      ruleset.add_period($3.to_i, -$4.to_i)
      puts "ok"
    when /^delete tile group (\w+)$/
      group = ruleset.tile_groups.find{_1.name == $1}
      ruleset.tile_groups.delete group
      puts group.nil? ? "no such group found" : "ok"
    when /^delete (cascade )?rule (\d+)$/
      delete_stack = [$2.to_i]
      until delete_stack.empty?
        referrer = ruleset.rules.find do |rule|
          rule.source[0] == :conflict && rule.source[1..].include?(delete_stack.last)
        end
        if referrer
          puts "rule #{delete_stack.last} is referred to by rule #{referrer.id}"
          if $1.nil?
            puts "deleting nothing"
            break
          else
            delete_stack << referrer.id
          end
        else
          puts "deleting rule #{delete_stack.last}"
          ruleset.rules.reject! do |rule|
            rule.id == delete_stack.last || rule.source == [:symm, delete_stack.last]
          end
          delete_stack.pop
        end
      end
      puts "ok; #{ruleset.rules.count} rules remain"
    when /^show tiles$/
      if ruleset.nil? || ruleset.tileset.empty?
        puts "no tiles defined"
        next
      end
      ruleset.tileset.each do |tile|
        if tile.ascii.length == 1
          puts "#{tile.ascii[0]} #{tile.name}"
        else
          puts tile.ascii.join("\n"), name
        end
      end
    when /^show tile groups$/
      if ruleset.nil? || ruleset.tile_groups.empty?
        puts "no tile groups defined"
        next
      end
      ruleset.tile_groups.each do |group|
        puts "#{group.name} #{ruleset.name_tiles(group.tiles, method: :pos, noself: true)}"
      end
    when /^show (all )?rules$/
      ruleset.rules.each do |rule|
        if $1 || rule.source[0] != :symm
          puts rule
        end
      end
    when /
      ^(?<q>q?q?)(?<g>gen( rsr)?|genus|gense|gensess|generate( seeded| unseeded| rsr)?)\ 
      (?<mr>r?)(?<m>drizzle|rain|w?pour|wfc[rpl]|lex|(?<mn>[cpw]line)(\((?<mx>-?\d+)\ (?<my>-?\d+)\))?)
      (\ (?<h>\d+)x(?<w>\d+))?
      (\ (?<t>[^! ]+))?(?<tp>!)?$
    /x
      if ruleset.nil? || ruleset.tileset.empty?
        puts "at least one tile required"
        next
      end
      mx = $~[:mx]
      my = $~[:my]
      mx, my = ruleset.periods.min_by{|mx, my| mx ** 2 + my ** 2} if mx.nil? && !ruleset.periods.empty?
      method = case $~[:mn]
               when "cline" then Cline.new(mx.to_i, my.to_i)
               when "pline" then Pline.new(mx.to_i, my.to_i)
               when "wline" then Wline.new(mx.to_i, my.to_i)
               else $~[:m].to_sym
               end
      method = Reverse[method] if $~[:mr] == "r"
      seeded = case $~[:g]
               when "gen", "generate" then nil
               when "gense", "generate seeded" then :seeded
               when "gensess" then :split_sym
               when "genus", "generate unseeded" then :unseeded
               when "gen rsr", "generate rsr" then :rsr
               else raise "error parsing command. This is a bug."
               end
      normalize_tiles ruleset.tileset
      h = $~[:h]&.to_i || (IO.console.winsize[0] - 1) / ruleset.tileset[0].ascii.length
      w = $~[:w]&.to_i || IO.console.winsize[1] / ruleset.tileset[0].ascii[0].display_length
      begin
        tiles = $~[:t] && ruleset.parse_tiles($~[:t])
        StackProf.start(mode: :cpu)
        generate(
          ruleset, method, w, h, seeded, $~[:q].length,
          ruleset.pack_tiles(tiles || ruleset.tileset), $~[:tp] == "!"
        )
      rescue Interrupt, StandardError
        p $!
        p $@
      end
      StackProf.stop
    when /^save as (.*)$/
      json = ruleset.to_json
      Zlib::GzipWriter.open($1, level = 9){_1.write json}
      puts "ok; wrote #{File.size $1} bytes (#{json.length} uncompressed)"
    when /^load from (.*)$/
      begin
        Zlib::GzipReader.open($1){ruleset = Ruleset.from_json _1.read}
        puts "ok; #{ruleset.tileset.count} tiles and #{ruleset.rules.count} rules loaded"
      rescue SystemCallError
        puts "cannot load file: #{$!.message.sub(/@ \w+ /, "")}"
      rescue Zlib::GzipFile::Error, JSON::ParserError
        puts "cannot load file: not a valid WFC file"
      end
    when /^quit$/
      StackProf.results("stackprof-output.dump")
      puts "profiling data saved to stackprof-output.dump"
      exit
    when "" then nil
    when /^help$/
      puts <<END
available commands:
new ruleset [124][/-\\|]? - reset all rules and tiles and set the rotation symmetry order and mirror plane for all rules.
add tile (name) - create a tile with a given name. If rules have symmetry, asks for the transformed versions of the tile.
add tile symmetry (permutation) - define a set of tile substitutions that leave the rules unchanged. Separate tiles within a cycle with /. Separate cycles in a set by spaces.
reduce symmetry - changes the ruleset symmetry to a specificed one. Must be a subset of the current symmetry.
add rule - define a pattern that may not appear in the generated pattern. Follow by a list of tile names. Separate multiple tiles an the same position with /. Type / followed by a list to include all tiles except the ones listed. Type only / to include all tiles at that position. Use (tiles)*(number) to duplicate that tile in the pattern. Use (row)**(number) to duplicate an entire row. Use // to separate multiple rows of rule pattern in one row of input.
add rule (rule) - as above, but only one line of input.
add period (number) (number) - add rule that requires the board repeats with a given offset. Negate one number to indicate offset along the rising diagonal.
add period (number) (number) (number) (number) - add two period rules at once; the first two numbers follow the falling diagonal, the second two follow the rising diagonal

Ruleset must be defined before tiles, tiles must be defined before tile symmetries that use them, symmetries must be defined before rules.

delete (cascade)? rule (id) - delete a rule. Must not be referenced by other rules. If cascade is set, delete refererrers instead.
delete tile group (name)
show tiles - list all tiles in the order they were defined
show tile groups - list all tile groups in the order they were define
show (all)? rules - list all rules in the ruleset. Omits symmetric images of other rules unless specified.

(q|qq)?(gen|genus|gense|gensess|generate) (rsr|seeded|unseeded)? r?(drizzle|rain|wpour|wfc[rpl]|cline|pline) (wxh)? (tile)?!? - generates a pattern using the ruleset or finds and adds a rule non-trivially implied by existing rules. Uses the screen size if unspecified. If q (quiet mode) is set, no stats are shown after each new rule. If superquiet is set, do not show stats when resetting the board either. If gense/seeded is set, it attemts to generate the board again with the same RNG if unsuccessful. If gensess (split-symmetry) is set, each symmetic aspect of a rule is treated separately for more aggressive rule pruning. If rsr is set, if a new rule only applies once, it is removed and the randomizzation is adjusted. If genus/unseeded is set, it retries with a different RNG. If neither is set, aborts after one attempt. If tile is specified, it tries to place that tile in the selected position.
  drizzle - at each step, select a random position and remove one possible tile from it
  rain - at each step, select a random position and select one tile for that position
  pour - at each step, select an unresolved position closest to the middle and select one tile for that position
  pline - at each step, select an unresolved position closest to the specified line and select one tile for that position. Same order as the add period command. Append (w, h) after pline to set direction, otherwise the shortest period is used
  cline - like pline, but start from the center out before reaching the edges
  lex - resolve tiles from left to right, then bottom to top
  wfc(r|p|l) - wavefunction collapse classic. At each step, randomly choose a tile with the fewest possibilities and resolve it. The variant decides the order in which tiles with equal number of possibilities are chosen.
  wline - blend of pline and wfc strategies
  wpour - blend of pour and wfc strategies

save as (filename) - save the ruleset to a file
load from (filename) - restore a ruleset from the file
quit - ends the application without saving
END
    else
      puts "Unknown command. Type help for the list of commands."
    end
  end
end
