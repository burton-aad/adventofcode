
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Paths;
import java.text.MessageFormat;


class Jour01 {

	static void print(String pattern, Object... args) {
		System.out.println(MessageFormat.format(pattern, args));
	}

	static final int dialSize = 100;
	static int dial = 50;
	static int countZero = 0;
	static int countZeroPass = 0;

	public static void main(String[] args) throws IOException {
		if (args.length < 1) {
			System.out.println("Usage: java " + Jour01.class.getName() + " <input>");
			System.exit(1);
		}

		Files.lines(Paths.get(args[0]))
			.forEach(line -> {
					var d = line.charAt(0);
					var v = Integer.parseInt(line.substring(1));
					int sep;
					if (d == 'R') {
						sep = dialSize - dial;
						dial = (dial + v) % dialSize;
					} else {
						sep = dial;
						if (sep == 0)
							sep = dialSize;
						dial = (dial - v) % dialSize;
					}

					if (sep <= v) {
						countZeroPass += 1;
						countZeroPass += (v - sep) / dialSize;
					}

					if (dial < 0)
						dial += dialSize;
					if (dial == 0)
						countZero += 1;

					// print("line {1} {2}, dial {0}, c1 {3}, c2 {4}", dial, d, v, countZero, countZeroPass);
				});

		System.out.println("Part 1: " + countZero);
		System.out.println("Part 2: " + countZeroPass);
	}
}
