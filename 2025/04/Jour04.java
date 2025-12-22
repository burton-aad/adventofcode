
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Paths;
import java.text.MessageFormat;
import java.util.List;
import java.util.ArrayList;

class Pos {
	public final int x;
	public final int y;

	public Pos(int x, int y) {
		this.x = x;
		this.y = y;
	}
}

class Jour04 {

	static void print(String pattern, Object... args) {
		System.out.println(MessageFormat.format(pattern, args));
	}

	static int[][] vois8 = {
		{-1, -1},
		{-1,  0},
		{-1,  1},
		{ 0, -1},
		{ 0,  1},
		{ 1, -1},
		{ 1,  0},
		{ 1,  1},
	};

	public static <E extends CharSequence> List<Pos> list_movable(List<E> table) {
		var ret = new ArrayList<Pos>();
		for (var y = 0; y < table.size(); y++) {
			for (var x = 0; x < table.get(y).length(); x++) {
				if (table.get(y).charAt(x) != '@')
					continue;
				int count = 0;
				for (var v: vois8) {
					var ny = y + v[0];
					var nx = x + v[1];
					if (ny >= 0 && ny < table.size() && nx >= 0 && nx < table.get(ny).length()
						&& table.get(ny).charAt(nx) == '@')
						count += 1;
				}
				if (count < 4)
					ret.addLast(new Pos(x, y));
			}
		}
		return ret;
	}

	public static <E extends CharSequence> void print_table(List<E> table) {
		for (E line: table)
			System.out.println(line);
	}

	public static void main(String[] args) throws IOException {
		if (args.length < 1) {
			System.out.println("Usage: java " + Jour04.class.getName() + " <input>");
			System.exit(1);
		}

		var table = Files.lines(Paths.get(args[0])).map(l -> new StringBuilder(l)).toList();

		int count_movable = 0;
		var movable = list_movable(table);
		System.out.println("Part 1: " + movable.size());

		while (movable.size() != 0) {
			count_movable += movable.size();
			// print("{0}", movable.size());
			// print_table(table);
			// print("--------------------");
			for (var pos: movable)
				table.get(pos.y).setCharAt(pos.x, '.');
			movable = list_movable(table);
		}

		System.out.println("Part 2: " + count_movable);
	}
}
