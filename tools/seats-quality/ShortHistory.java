// Optional independent check. See history.R for the input histories.
import jdplus.toolkit.base.api.processing.DefaultProcessingLog;
import jdplus.toolkit.base.api.timeseries.TsData;
import jdplus.toolkit.base.api.timeseries.TsPeriod;
import jdplus.tramoseats.base.api.tramoseats.TramoSeatsSpec;
import jdplus.tramoseats.base.core.tramoseats.TramoSeatsKernel;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.stream.Collectors;

class ShortHistory {
    static double[] adjust(TsData y, TramoSeatsSpec spec) {
        var log = new DefaultProcessingLog();
        var fit = TramoSeatsKernel.of(spec, null).process(y, log);
        if (fit == null || !fit.isValid()) {
            String expected = spec.getTramo().getTransform().isPreliminaryCheck()
                ? "not enough data" : "Not enough observations";
            if (log.all().stream().noneMatch(entry -> entry.toString().contains(expected)))
                throw new AssertionError(log.all());
            return new double[0];
        }
        return fit.getData("sa", TsData.class).getValues().toArray();
    }

    public static void main(String[] args) throws Exception {
        var stock = TramoSeatsSpec.RSA0;
        var tramo = stock.getTramo();
        var transform = tramo.getTransform();
        if (!transform.isPreliminaryCheck()) throw new AssertionError("Unexpected default");
        var unchecked = stock.toBuilder().tramo(tramo.toBuilder().transform(
            transform.toBuilder().preliminaryCheck(false).build()).build()).build();
        for (String line : Files.readAllLines(Path.of(args[0]))) {
            String[] row = line.split("\t");
            int year = Integer.parseInt(row[1]), from = Integer.parseInt(row[2]);
            var start = row[3].equals("12") ? TsPeriod.monthly(year, from) : TsPeriod.quarterly(year, from);
            var y = TsData.ofInternal(start, Arrays.stream(row[4].split(" ")).mapToDouble(Double::parseDouble).toArray());
            var sa = adjust(y, stock);
            if (!Arrays.equals(sa, adjust(y, unchecked))) throw new AssertionError(row[0]);
            System.out.println(row[0] + "\t" + (sa.length == 0 ? "unavailable" :
                Arrays.stream(sa).mapToObj(Double::toString).collect(Collectors.joining(" "))));
        }
    }
}
