import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Queue;
import java.util.Set;
import java.util.function.LongUnaryOperator;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

public class Day05 {

    private static final Pattern BUTTON_PATTERN = Pattern.compile("\\[([^\\[\\]]+)]");
    private static final long MAX_VALUE = 9999L;

    public static void main(String[] args) throws Exception {
        String fileName = args.length > 0 ? args[0] : "input.txt";
        String content = Files.readString(Path.of(fileName));

        List<LongUnaryOperator> buttons = parseButtons(content, false);
        List<LongUnaryOperator> fourDigitButtons = parseButtons(content, true);

        System.out.println("Part 1: " + solvePart1(buttons));
        System.out.println("Part 2: " + solvePart2(fourDigitButtons));
    }

    static long solvePart1(List<LongUnaryOperator> buttons) {
        Set<Long> visited = new HashSet<>();
        Set<Long> frontier = new HashSet<>();

        visited.add(0L);
        frontier.add(0L);

        int maxPresses = 3;
        for (int step = 0; step < maxPresses; step++) {
            Set<Long> nextFrontier = new HashSet<>();
            for (long cur : frontier) {
                for (LongUnaryOperator btn : buttons) {
                    long next = btn.applyAsLong(cur);
                    if (visited.add(next)) {
                        nextFrontier.add(next);
                    }
                }
            }
            frontier = nextFrontier;
        }

        return sumSet(visited);
    }

    static long solvePart2(List<LongUnaryOperator> buttons) {
        Set<Long> visited = new HashSet<>();
        Queue<Long> queue = new ArrayDeque<>();

        visited.add(0L);
        queue.add(0L);

        while (!queue.isEmpty()) {
            long cur = queue.poll();
            for (LongUnaryOperator btn : buttons) {
                long next = btn.applyAsLong(cur);
                if (visited.add(next)) {
                    queue.add(next);
                }
            }
        }

        return sumSet(visited);
    }

    private static long sumSet(Set<Long> values) {
        long sum = 0;
        for (long v : values) {
            sum += v;
        }
        return sum;
    }

    static List<LongUnaryOperator> parseButtons(String input, boolean limitFourDigits) {
        List<LongUnaryOperator> ops = new ArrayList<>();
        Matcher m = BUTTON_PATTERN.matcher(input);
        while (m.find()) {
            ops.add(compileButton(m.group(1).trim(), limitFourDigits));
        }
        return ops;
    }

    static LongUnaryOperator compileButton(String spec, boolean limitFourDigits) {
        LongUnaryOperator rawOp;
        if ("oct".equals(spec)) {
            rawOp = val -> Long.parseLong(Long.toOctalString(val));
        } else if ("bksp".equals(spec)) {
            rawOp = val -> val / 10L;
        } else if (spec.startsWith("*")) {
            long factor = Long.parseLong(spec.substring(1));
            rawOp = val -> val * factor;
        } else if (spec.startsWith("/")) {
            long divisor = Long.parseLong(spec.substring(1));
            rawOp = val -> val / divisor;
        } else if (spec.contains("->")) {
            String[] parts = spec.split("->", 2);
            String from = parts[0];
            String to = parts[1];
            rawOp = val -> Long.parseLong(Long.toString(val).replace(from, to));
        } else {
            String appendStr = spec;
            rawOp = val -> Long.parseLong(val == 0 ? appendStr : val + appendStr);
        }

        if (!limitFourDigits) {
            return rawOp;
        }
        return val -> {
            long next = rawOp.applyAsLong(val);
            return (next < 0 || next > MAX_VALUE) ? val : next;
        };
    }
}
