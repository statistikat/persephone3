// Regenerate grades.tsv with the JDemetra+ 3.9.0 API and core jars on the classpath.
import jdplus.toolkit.base.api.processing.ProcDiagnostic;
import jdplus.toolkit.base.api.timeseries.TsData;
import jdplus.toolkit.base.api.timeseries.TsPeriod;
import jdplus.tramoseats.base.api.tramoseats.TramoSeatsSpec;
import jdplus.tramoseats.base.core.tramoseats.TramoSeatsFactory;
import jdplus.tramoseats.base.core.tramoseats.TramoSeatsKernel;
import jdplus.x13.base.api.x13.X13Spec;
import jdplus.x13.base.core.x13.X13Factory;
import jdplus.x13.base.core.x13.X13Kernel;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Locale;

class Reference {
    static final List<String> WK = List.of("seas variance", "irregular variance",
                                         "seas/irr cross-correlation");

    static void report(String id, List<ProcDiagnostic> diagnostics, boolean seats) {
        var row = new ArrayList<String>();
        row.add(id);
        row.add(ProcDiagnostic.summary(diagnostics).toString());
        var values = new ArrayList<String>();
        for (String name : WK) {
            if (seats) {
                var test = diagnostics.stream().filter(d -> name.equals(d.getDiagnostic()))
                                      .findFirst().orElseThrow();
                row.add(test.getQuality().toString());
                values.add(String.format(Locale.ROOT, "%.15g", test.getValue()));
            } else {
                row.add("NA");
                values.add("NA");
            }
        }
        row.addAll(values);
        System.out.println(String.join("\t", row));
    }

    public static void main(String[] args) throws Exception {
        System.out.println("case\ttotal\tseasonal\tirregular\tcross\tp_seasonal\tp_irregular\tp_cross");
        for (String line : Files.readAllLines(Path.of("series.tsv"))) {
            var fields = line.split("\t");
            var start = TsPeriod.monthly(Integer.parseInt(fields[1]), Integer.parseInt(fields[2]));
            var data = TsData.ofInternal(start, Arrays.stream(fields[3].split(" "))
                                         .mapToDouble(Double::parseDouble).toArray());
            var presets = List.of("rsa0", "rsa1", "rsa2", "rsa3", "rsa4", "rsa5", "rsafull");
            int index = 0;
            for (var spec : List.of(TramoSeatsSpec.RSA0, TramoSeatsSpec.RSA1, TramoSeatsSpec.RSA2,
                                    TramoSeatsSpec.RSA3, TramoSeatsSpec.RSA4, TramoSeatsSpec.RSA5,
                                    TramoSeatsSpec.RSAfull)) {
                var diagnostics = new ArrayList<ProcDiagnostic>();
                var result = TramoSeatsKernel.of(spec, null).process(data, null);
                TramoSeatsFactory.getInstance().fillDiagnostics(diagnostics, result);
                var name = presets.get(index++);
                report(fields[0] + "/perTramo/" + name, diagnostics, true);
            }
            var names = List.of("rsa0", "rsa1", "rsa2c", "rsa3", "rsa4", "rsa5c");
            index = 0;
            for (var spec : List.of(X13Spec.RSA0, X13Spec.RSA1, X13Spec.RSA2,
                                    X13Spec.RSA3, X13Spec.RSA4, X13Spec.RSA5)) {
                var diagnostics = new ArrayList<ProcDiagnostic>();
                var result = X13Kernel.of(spec, null).process(data, null);
                X13Factory.getInstance().fillDiagnostics(diagnostics, result);
                report(fields[0] + "/perX13/" + names.get(index++), diagnostics, false);
            }
        }
    }
}
