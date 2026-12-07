
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Paths;
import java.text.MessageFormat;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.HashMap;
import java.util.stream.IntStream;
import java.util.stream.Collectors;
import java.util.function.BinaryOperator;


class Jour06 {

	static void print(String pattern, Object... args) {
		System.out.println(MessageFormat.format(pattern, args));
	}

	static long sum(final ArrayList<ArrayList<String>> table, final String[] ops) {
		final Map<String, BinaryOperator<Long>> binops = new HashMap<>();
		binops.put("*", (a, b) -> a * b);
		binops.put("+", (a, b) -> a + b);

		long sum = 0;
		for (int i = 0; i < ops.length; i++) {
			final var it = i;
			sum += table.stream()
				.map(t -> Long.parseLong(t.get(it).strip()))
				.reduce(binops.get(ops[i])).get();
		}
		return sum;
	}

	static String changeChar(String s, char ch, int index) {
		return s.substring(0, index)
                + ch
                + s.substring(index + 1);
	}

	public static void main(String[] args) throws IOException {
		if (args.length < 1) {
			System.out.println("Usage: java " + Jour06.class.getName() + " <input>");
			System.exit(1);
		}

		var lines = Files.lines(Paths.get(args[0])).collect(Collectors.toList());
		var ops = lines.get(lines.size() - 1).strip().split(" +");
		lines.remove(lines.size() - 1);

		List<Integer> split = new ArrayList<>();
		for (var line: lines) {
			if (split.isEmpty()) {
				for (int i = 0; i < line.length(); i++)
					if (line.charAt(i) == ' ')
						split.add(i);
			} else {
				split = split.stream()
					.filter(i -> line.charAt(i) == ' ')
					.collect(Collectors.toList());
			}
		}
		// print("test {0}", split);
		// print("ops {0}", Arrays.asList(ops));

		var table = new ArrayList<ArrayList<String>>();
		for (var line: lines) {
			var v = new ArrayList<String>();
			int s = 0;
			for (var i: split) {
				v.add(line.substring(s, i));
				s = i+1;
			}
			v.add(line.substring(s));
			table.add(v);
		}
		// print("test {0}", table);
		System.out.println("Part 1: " + sum(table, ops));

		// transpose by values
		for (int s = 0; s < table.get(0).size(); s++) {
			var vals = new String[table.size()];
			if (ops[s].equals("*")) {
				Arrays.fill(vals, "1");
			} else {
				Arrays.fill(vals, "0");
			}
			for (int j = 0; j < table.get(0).get(s).length(); j++) {
				var st = new StringBuffer();
				for (int i = 0; i < table.size(); i++) {
					st.append(table.get(i).get(s).charAt(j));
				}
				vals[j] = st.toString();
			}
			for (int i = 0; i < table.size(); i++) {
				table.get(i).set(s, vals[i]);
			}
		}
		// print("test 2 {0}", table);
		System.out.println("Part 2: " + sum(table, ops));
	}
}
