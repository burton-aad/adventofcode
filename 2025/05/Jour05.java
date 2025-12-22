
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Paths;
import java.text.MessageFormat;
import java.util.ArrayList;


class Jour05 {

	static void print(String pattern, Object... args) {
		System.out.println(MessageFormat.format(pattern, args));
	}

	public static void main(String[] args) throws IOException {
		if (args.length < 1) {
			System.out.println("Usage: java " + Jour05.class.getName() + " <input>");
			System.exit(1);
		}

		var lines = Files.newBufferedReader(Paths.get(args[0]));
		var ranges = new ArrayList<Range>();
		for (String line = lines.readLine(); line.length() > 0; line = lines.readLine()) {
			ranges.add(new Range(line));
		}
		ranges.sort((r1, r2) -> r1.comp_start(r2));
		// print("{0}", ranges);
		// print("{0}", ranges.size());

		for (int i = 0; i < ranges.size() - 1;) {
			var r1 = ranges.get(i);
			var r2 = ranges.get(i+1);
			if (r2.start > r1.end+1) {
				i += 1;
				continue;
			}

			ranges.set(i, new Range(r1.start, Long.max(r1.end, r2.end)));
			ranges.remove(i+1);
		}
		// print("{0}", ranges);
		// print("{0}", ranges.size());

		int fresh = 0;
		for (String line = lines.readLine(); line != null; line = lines.readLine()) {
			long val = Long.parseLong(line);
			if (ranges.stream().anyMatch(r -> r.In(val))) {
				fresh += 1;
			}
		}

		System.out.println("Part 1: " + fresh);
		System.out.println("Part 2: " + ranges.stream().map(r -> r.size()).reduce((res, acc) -> res + acc).get());
	}
}

class Range{
	public long start;
	public long end;

	public Range(long start, long end) {
		this.start = start;
		this.end = end;
	}

	public Range(String desc) {
		var s = desc.split("-");
		this.start = Long.parseLong(s[0]);
		this.end = Long.parseLong(s[1]);
	}

	public int comp_start(Range o) {
		if (this.start < o.start) return -1;
		if (this.start > o.start) return 1;
		return 0;
	}

	public long size() {
		return this.end - this.start + 1;
	}

	public boolean In(long val) {
		return val >= this.start && val <= this.end;
	}

	public String toString() {
		return "Range(" + String.valueOf(this.start) + ", " + String.valueOf(this.end) + ")";
	}
}
