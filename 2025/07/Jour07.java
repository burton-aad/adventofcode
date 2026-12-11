
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Paths;
import java.text.MessageFormat;
import java.lang.StringBuilder;
import java.util.stream.Collectors;
import java.util.List;
import java.util.ArrayList;

class Jour07 {

	static void print(String pattern, Object... args) {
		System.out.println(MessageFormat.format(pattern, args));
	}

	static <T> void print_tree(List<T> lines) {
		for (var l: lines)
			print("{0}", l);
	}

	public static void main(String[] args) throws Exception {
		if (args.length < 1) {
			System.out.println("Usage: java " + Jour07.class.getName() + " <input>");
			System.exit(1);
		}

		var lines = Files.lines(Paths.get(args[0]))
			.map(x -> new StringBuilder(x))
			.collect(Collectors.toList());
		// print_tree(lines);

		int S = lines.get(0).indexOf("S");
		var beams = new ArrayList<Tach>();
		beams.add(new Tach(S));
		int split = 0;
		long timelines = 0;
		// print("beams {0}", beams);

		while (!beams.isEmpty()) {
			var next = beams.remove(0);
			if (next.depth >= lines.size()) {
				// End of beam
				timelines += next.tl;
				continue;
			}
			var nchar = lines.get(next.depth).charAt(next.col);
			if (nchar == '.') {
				lines.get(next.depth).setCharAt(next.col, '|');
				next.depth += 1;
				beams.add(next);
			} else if (nchar == '^') {
				split += 1;
				lines.get(next.depth).setCharAt(next.col+1, '|');
				lines.get(next.depth).setCharAt(next.col-1, '|');
				beams.add(new Tach(next.col - 1, next.depth + 1, next.tl));
				next.col += 1;
				next.depth += 1;
				beams.add(next);
			} else if (nchar == '|') {
				for (var b: beams) {
					if (b.col == next.col && b.depth == next.depth+1)
						b.tl += next.tl;
				}
				continue;
			} else if (nchar == 'S') {
				next.depth += 1;
				beams.add(next);
			} else {
				throw new RuntimeException("Unknown char : '" + nchar + "'");
			}
			// print("------------------------------------------------------------");
			// print("beams {0}", beams);
			// print_tree(lines);
		}

		System.out.println("Part 1: " + split);
		System.out.println("Part 2: " + timelines);
	}
}

class Tach {
	public int col;
	public int depth;
	public long tl;

	public Tach(int col) {
		this.col = col;
		this.depth = 0;
		this.tl = 1;
	}

	public Tach(int col, int depth) {
		this.col = col;
		this.depth = depth;
		this.tl = 1;
	}

	public Tach(int col, int depth, long tl) {
		this.col = col;
		this.depth = depth;
		this.tl = tl;
	}

	public String toString() {
		return MessageFormat.format("Tach({0}, {1}, {2})", col, depth, tl);
	}
}
