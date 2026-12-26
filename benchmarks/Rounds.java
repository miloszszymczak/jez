import java.util.ArrayList;
import java.util.function.Supplier;

class Rounds {
  /** Prints each round's result, and then how long each one took, so that printing doesn't count. */
  static void run(int rounds, Supplier<Object> round) {
    var results = new ArrayList<Object>();
    var times = new StringBuilder("times");
    for (int i = 0; i < rounds; i++) {
      long start = System.nanoTime();
      results.add(round.get());
      times.append(' ').append(System.nanoTime() - start);
    }
    results.forEach(System.out::println);
    System.out.println(times);
  }
}
