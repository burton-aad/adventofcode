
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Paths;
import java.text.MessageFormat;
import java.util.ArrayList;


class Jour03 {

	static void print(String pattern, Object... args) {
		System.out.println(MessageFormat.format(pattern, args));
	}

	public static void main(String[] args) throws IOException {
		if (args.length < 1) {
			System.out.println("Usage: java " + Jour03.class.getName() + " <input>");
			System.exit(1);
		}

		var banks = new ArrayList<Bank>();

		Files.lines(Paths.get(args[0]))
			.forEach(line -> {
					banks.add(new Bank(line));
					// print("{0}", banks.getLast());
				});

		int res1 = 0;
		long res2 = 0;
		for (var b : banks) {
			res1 += b.largest_prod(2);
			res2 += b.largest_prod(12);
		}

		System.out.println("Part 1: " + res1);
		System.out.println("Part 2: " + res2);
	}
}

class Bank {
	int[] _joltage;

	int max_index(int start, int end) {
		int m = start;
		for (int i = start + 1; i < end; i++)
			m = _joltage[i] > _joltage[m] ? i : m;
		return m;
	}

	public Bank(String desc) {
		_joltage = desc.chars().map(i -> i - '0').toArray();
	}

	public long largest_prod(int bat) {
		long ret = 0;
		int cur_ind = -1;
		for (int i = bat; i > 0; i--) {
			cur_ind = max_index(cur_ind + 1, _joltage.length - (i - 1));
			ret = ret * 10 + _joltage[cur_ind];
		}
		return ret;
	}

	public String toString() {
		String s = "Bank(";
		for (var i: _joltage)
			s += String.valueOf(i);
		return s + ")";
	}
}
