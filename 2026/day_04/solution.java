import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;

public class Day04 {

    public static void main(String[] args) throws Exception {
        String fileName = args.length > 0 ? args[0] : "input.txt";
        List<String> lines = Files.readAllLines(Path.of(fileName)).stream()
                .map(String::trim)
                .filter(line -> !line.isEmpty())
                .toList();

        System.out.println("Part 1: " + solvePart1(lines));
        System.out.println("Part 2: " + solvePart2(lines));
    }

    static long solvePart1(List<String> lines) {
        long total = 0;
        for (String barcode : lines) {
            total += minInstructions(barcode);
        }
        return total;
    }

    static long solvePart2(List<String> lines) {
        String giantBarcode = String.join("", lines);
        return minInstructions(giantBarcode);
    }

    static int minInstructions(String s) {
        int n = s.length();
        for (int len = 1; len <= n; len++) {
            if (canRepeatWithLength(s, len)) {
                return len;
            }
        }
        return n;
    }

    private static boolean canRepeatWithLength(String s, int len) {
        int n = s.length();
        for (int mod = 0; mod < len; mod++) {
            char expected = 0;
            for (int i = mod; i < n; i += len) {
                char c = s.charAt(i);
                if (c == '?') {
                    continue;
                }
                if (expected == 0) {
                    expected = c;
                } else if (expected != c) {
                    return false;
                }
            }
        }
        return true;
    }
}

