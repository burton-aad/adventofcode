
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Paths;
import java.text.MessageFormat;
import java.util.stream.Collectors;
import java.util.*;
import java.lang.*;


class Box {
	public int x, y, z;
	public final int id;
	public int circuit;

	static private int count = 0;

	public static int getCount() {
		return count;
	}

	public Box(int x, int y, int z) {
		this.x = x;
		this.y = y;
		this.z = z;
		this.id = count;
		count += 1;
		this.circuit = -1;
	}

	public Box(String s) {
		var v = Arrays.stream(s.split(","))
			.map(x -> Integer.parseInt(x))
			.collect(Collectors.toList());
		assert v.size() == 3 : "Box: Fail to parse '" + s + "'";
		this.x = v.get(0);
		this.y = v.get(1);
		this.z = v.get(2);
		this.id = count;
		count += 1;
		this.circuit = -1;
	}

	public double distance(Box o) {
		return Math.sqrt(Math.pow(this.x - o.x, 2) + Math.pow(this.y - o.y, 2) + Math.pow(this.z - o.z, 2));
	}

	public String toString() {
		return MessageFormat.format("Box({0}, {1}, {2}, c {3})", x, y, z, circuit);
	}
}

class Circuit {
	ArrayList<Box> boxes;
	int id;

	public Circuit(Box b, int id) {
		boxes = new ArrayList<Box>();
		b.circuit = id;
		boxes.add(b);
		this.id = id;
	}

	public int size() {
		return boxes.size();
	}

	public String toString() {
		if (boxes.isEmpty())
			return "Circuit()";
		return MessageFormat.format("Circuit({0})", boxes.stream().map(x -> x.id).collect(Collectors.toList()));
	}

	public void moveFrom(Circuit o) {
		for (var b : o.boxes) {
			b.circuit = id;
			boxes.add(b);
		}
		o.boxes.clear();
	}
}


class Dist implements Comparable<Dist> {
	double d;
	int id1, id2;

	public Dist(double d, int id1, int id2) {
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

class Jour08 {

	static <T> ArrayList<ArrayList<T>> mat2d(int n, int m, T val) {
		var v = new ArrayList<ArrayList<T>>(n);
		for (int i = 0; i < n; i++) {
			v.add(new ArrayList<T>(m));
			for (int j = 0; j < m; j++) {
				v.get(i).add(val);
			}
		}
		return v;
	}

	static void print(String pattern, Object... args) {
		System.out.println(MessageFormat.format(pattern, args));
	}

	public static void main(String[] args) throws Exception {
		if (args.length < 1) {
			System.out.println("Usage: java " + Jour08.class.getName() + " <input>");
			System.exit(1);
		}

		var boxes = Files.lines(Paths.get(args[0]))
			.map(x -> new Box(x))
			.collect(Collectors.toList());
		// print("boxes {0}", boxes);

		var dist = new ArrayList<Dist>();
		for (int i=0; i<boxes.size(); i++) {
			for (int j=i+1; j<boxes.size(); j++) {
				dist.add(new Dist(boxes.get(i).distance(boxes.get(j)), i, j));
			}
		}
		Collections.sort(dist);		
		// print("test dist {0}", dist);

		var circuits = new HashMap<Integer, Circuit>();
		for (int i = 0; i < boxes.size(); i++) {
			circuits.put(i, new Circuit(boxes.get(i), i));
		}
		// print("test circuits {0}", circuits);

		Dist next = new Dist(0, 0, 0);
		for (int count = 0; circuits.size() > 1; count++) {
			if (count == 1000) {
				var p1 = circuits.values().stream()
					.map(x -> x.size())
					.sorted(Comparator.reverseOrder())
					.limit(3)
					.reduce((t, v) -> t * v).get();
				System.out.println("Part 1: " + p1);
			}

			next = dist.remove(0);
			// print("------------------------------------------------------------");
			// print("next {0} {1}", boxes.get(next.id1), boxes.get(next.id2));
			var cid1 = boxes.get(next.id1).circuit;
			var cid2 = boxes.get(next.id2).circuit;
			if (cid1 == cid2) {
				continue;
			}
			if (cid1 > cid2) {
				var temp = cid1;
				cid1 = cid2;
				cid2 = temp;
			}
			var c1 = circuits.get(cid1);
			var c2 = circuits.remove(cid2);
			c1.moveFrom(c2);
			// print("test circuits ({1}) {0}", circuits, circuits.size());
		}

		System.out.println("Part 2: " + boxes.get(next.id1).x * boxes.get(next.id2).x);
	}
}
