
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Paths;
import java.text.MessageFormat;
import java.util.stream.Collectors;
import java.util.*;


class Tile {
	int x, y;
	public final int id;

	static private int count = 0;

	public int getX() {
		return x;
	}

	public int getY() {
		return y;
	}

	public Tile(int x, int y) {
		this.x = x;
		this.y = y;
		this.id = count;
		count += 1;
	}

	public Tile(String pos) {
		var v = Arrays.stream(pos.split(","))
			.map(x -> Integer.parseInt(x))
			.collect(Collectors.toList());
		assert v.size() == 2 : "Tile: Fail to parse '" + pos + "'";
		this.x = v.get(0);
		this.y = v.get(1);
		this.id = count;
		count += 1;
	}

	public String toString() {
		return MessageFormat.format("Tile({0}, {1})", x, y);
	}
}

class Shape {
	List<Tile> tiles;
	private HashMap<Long, Boolean> cache;

	public Shape(List<Tile> tiles) {
		this.tiles = tiles;
		this.cache = new HashMap<Long, Boolean>();
	}

	public Tile get(int i) {
		return tiles.get(i);
	}

	public int size() {
		return tiles.size();
	}

	public void print() {
		var min_x = tiles.stream().mapToInt(t -> t.x).min().getAsInt();
		var max_x = tiles.stream().mapToInt(t -> t.x).max().getAsInt();
		Jour09.print("x : {0}, {1}", min_x, max_x);

		var min_y = tiles.stream().map(t -> t.y).min(Comparator.naturalOrder()).get();
		var max_y = tiles.stream().map(t -> t.y).max(Comparator.naturalOrder()).get();
		Jour09.print("y : {0}, {1}", min_y, max_y);

		var table = new ArrayList<StringBuilder>();
		for (int y = 0; y <= max_y + 1; y++) {
			var s = new StringBuilder();
			for (int x = 0; x <= max_x + 1; x++) {
				s.append(".");
			}
			table.add(s);
		}

		// red
		for (var t: tiles) {
			table.get(t.y).setCharAt(t.x, '#');
		}

		// green
		for (int i = 0; i < tiles.size(); i++) {
			var a = tiles.get(i);
			var b = i+1 == tiles.size() ? tiles.get(0) : tiles.get(i+1);
			if (a.x == b.x) {
				var start = Math.min(a.y, b.y);
				var end = Math.max(a.y, b.y);
				for (int y = start+1; y < end; y++)
					table.get(y).setCharAt(a.x, 'X');
			}
			else {
				var start = Math.min(a.x, b.x);
				var end = Math.max(a.x, b.x);
				for (int x = start+1; x < end; x++)
					table.get(a.y).setCharAt(x, 'X');
			}
		}

		// inside
		for (int y = 0; y < table.size(); y++) {
			var s = table.get(y);
			for (int x = 0; x < s.length(); x++) {
				if (s.charAt(x) != '.')
					continue;
				if (inside(x, y))
					s.setCharAt(x, 'O');
			}
		}

		for (var s: table) {
			Jour09.print("{0}", s);
		}
	}


	public boolean inside(int x, int y) {
		// simple key
		long k = (long)x * 1000000 + (long)y;
		if (!cache.containsKey(k)) {
			cache.put(k, inside_impl(x, y));
		}
		return cache.get(k);
	}

	private boolean inside_impl(int x, int y) {
		boolean inside = false;

		for (int i = 0, j = tiles.size() - 1; i < tiles.size(); j = i++) {
			var t1 = tiles.get(i);
			var t2 = tiles.get(j);

			// Special case, on the line
			if (t1.y == t2.y && y == t1.y && (x >= Math.min(t1.x, t2.x))
				&& (x <= Math.max(t1.x, t2.x))) {
				return true;
			}

			if ((y > Math.min(t1.y, t2.y))
				&& (y <= Math.max(t1.y, t2.y))
				&& (x <= Math.max(t1.x, t2.x))) {

				// on vertical line
				if (t1.x == t2.x && x == t1.x)
					return true;

				// Calculate the x-coordinate of the
				// intersection of the edge with a horizontal
				// line through the point
				double xIntersect = (y - t1.y)
					* (t2.x - t1.x)
					/ (t2.y - t1.y)
					+ t1.x;
				// If the edge is vertical or the point's
				// x-coordinate is less than or equal to the
				// intersection x-coordinate, increment count
				if (t1.x == t2.x || x <= xIntersect) {
					inside = !inside;
				}
			}
		}

		return inside;
	}

	public int intersect(int x, int y) {
		int cross_count = 0;

		for (int i = 0, j = tiles.size() - 1; i < tiles.size(); j = i++) {
			var t1 = tiles.get(i);
			var t2 = tiles.get(j);

			if ((y > Math.min(t1.y, t2.y))
				&& (y <= Math.max(t1.y, t2.y))
				&& (x <= Math.max(t1.x, t2.x))) {
				// Calculate the x-coordinate of the
				// intersection of the edge with a horizontal
				// line through the point
				double xIntersect = (y - t1.y)
					* (t2.x - t1.x)
					/ (t2.y - t1.y)
					+ t1.x;
				// If the edge is vertical or the point's
				// x-coordinate is less than or equal to the
				// intersection x-coordinate, increment count
				if (x <= xIntersect) {
					cross_count++;
				}
			}
		}

		return cross_count;
	}
}


class Dist implements Comparable<Dist> {
	long d;
	int id1, id2;

	public Dist(long d, int id1, int id2) {
		this.d = d;
		this.id1 = id1;
		this.id2 = id2;
	}

	public int compareTo(Dist o) {
		return Double.compare(d, o.d);
	}

	public String toString() {
		return MessageFormat.format("Dist({0}, {1}, {2})", d, id1, id2);
	}
}

class Jour09 {

	static void print(String pattern, Object... args) {
		System.out.println(MessageFormat.format(pattern, args));
	}

	static long square(Tile a, Tile b) {
		return (long)(Math.abs(a.x - b.x) + 1) * (long)(Math.abs(a.y - b.y) + 1);
	}

	public static void main(String[] args) throws Exception {
		if (args.length < 1) {
			System.out.println("Usage: java " + Jour09.class.getName() + " <input>");
			System.exit(1);
		}

		var tiles = Files.lines(Paths.get(args[0]))
			.map(s -> new Tile(s))
			.collect(Collectors.toList());
		var shape = new Shape(tiles);
		// print("tiles {0}", tiles);
		// shape.print();

		var dist = new ArrayList<Dist>();
		for (int i=0; i<shape.size(); i++) {
			for (int j=i+1; j<shape.size(); j++) {
				dist.add(new Dist(square(shape.get(i), shape.get(j)), i, j));
			}
		}
		Collections.sort(dist, Comparator.reverseOrder());		

		System.out.println("Part 1: " + dist.get(0).d);

		for (var d: dist) {
			var t1 = shape.get(d.id1);
			var t2 = shape.get(d.id2);
			var min_y = Math.min(t1.y, t2.y);
			var max_y = Math.max(t1.y, t2.y);
			var min_x = Math.min(t1.x, t2.x);
			var max_x = Math.max(t1.x, t2.x);

			// Corners
			var valid = shape.inside(t1.x, t2.y) && shape.inside(t2.x, t1.y);

			// Borders
			for (int y = min_y+1; valid && y < max_y; y++) {
				valid = shape.inside(t1.x, y);
				valid = shape.inside(t2.x, y);
			}
			for (int x = min_x+1; valid && x < max_x; x++) {
				valid = shape.inside(x, t1.y);
				valid = shape.inside(x, t2.y);
			}

			// Inside
			for (int y = min_y+1; valid && y < max_y; y++) {
				var v1 = shape.intersect(min_x+1, y);
				var v2 = shape.intersect(max_x-1, y);
				valid = v1 % 2 == 1 && v1 == v2;
			}

			if (valid) {
				System.out.println("Part 2: " + d.d);
				break;
			}
		}
	}
}
