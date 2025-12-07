import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Paths;
import java.text.MessageFormat;
import java.util.ArrayList;
import java.util.regex.Pattern;


class Jour02 {

	static void print(String pattern, Object... args) {
		System.out.println(MessageFormat.format(pattern, args));
	}

	public static void main(String[] args) throws IOException {
		if (args.length < 1) {
			System.out.println("Usage: java " + Jour02.class.getName() + " <input>");
			System.exit(1);
		}

		var ranges = new ArrayList<Range>();
		for (var rd: Files.readAllLines(Paths.get(args[0])).get(0).split(",")) {
			var t = rd.split("-");
			ranges.add(new Range(t[0], t[1]));
		}
		// print("data {0}", ranges);

		Pattern pattern = Pattern.compile("^(\\d+)\\1$");
		Pattern pattern2 = Pattern.compile("^(\\d+)\\1+$");
		long res = 0;
		long res2 = 0;
		for (var range: ranges)
			for (long i = range.start(); i <= range.end(); i++) {
				var si = String.valueOf(i);
				if (pattern.matcher(si).find()) {
					// print("Match 1 {0}", i);
					res += i;
					res2 += i;
				}
				else if (pattern2.matcher(si).find()) {
					// print("Match 2 {0}", i);
					res2 += i;
				}
			}

		System.out.println("Part 1: " + res);
		System.out.println("Part 2: " + res2);
	}
}


class Range {
	private long _start, _end;

	public Range(long start, long end) {
		_start = start;
		_end = end;
	}

	public Range(String start, String end) {
		_start = Long.parseLong(start);
		_end = Long.parseLong(end);
	}

	public long start() {
		return _start;
	}

	public long end() {
		return _end;
	}

	public String toString() {
		return "Range(" + _start + ", " + _end + ")";
	}
};
