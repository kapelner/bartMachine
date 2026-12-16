package bartMachine;

import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.io.InvalidClassException;
import java.io.ObjectInputStream;
import java.io.ObjectStreamClass;
import java.io.ObjectStreamField;
import java.io.Serializable;
import java.nio.charset.StandardCharsets;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.Map;
import java.util.Set;

/**
 * Reads a bartMachine model that was saved (serialize = TRUE) by a bartMachine release older than 1.4.4,
 * whose classes had compiler-computed serialVersionUIDs that differ from today's fixed ones.
 *
 * Standard Java deserialization refuses such a stream outright (InvalidClassException: UID mismatch) even
 * when the saved fields are still readable. This class rewrites, in a copy of the stream, the serialVersionUID
 * that follows the name of each bartMachine class descriptor to the value of the local class, then reads the
 * copy with an ordinary ObjectInputStream. Java's usual field-by-field rules then apply: a field present only
 * in the stream is read and dropped, a field present only in the local class keeps its default (0 / false / null:
 * constructors and field initializers do NOT run), and a field whose type changed, or a class missing locally,
 * still fails loudly.
 *
 * Because a field that keeps its default can leave the model silently broken, every class descriptor met in the
 * stream is compared with the local class and the differences are recorded; {@link #deserialize(byte[], String[])}
 * refuses to return the object if any field exists only locally and is not named in the caller's allow-list.
 */
public final class LenientDeserializer {

	/** only descriptors of our own classes are rewritten: third-party (fastutil, JDK) classes declare fixed UIDs */
	private static final String[] PATCHABLE_PREFIXES = {"bartMachine.", "OpenSourceExtensions."};

	private static final byte TC_CLASSDESC = 0x72;

	private LenientDeserializer() {}

	/** what the last call found: the classes whose UID was rewritten and every field difference */
	private static volatile String lastReport = "";

	public static String getLastReport() {
		return lastReport;
	}

	/**
	 * Deserializes leniently. Throws InvalidClassException if any field exists only in the local class and is not in
	 * allowedNewFields (entries "SimpleClassName.field"), so a model that would run with an uninitialized field is
	 * refused rather than returned.
	 */
	public static Object deserialize(byte[] bytes, String[] allowedNewFields) throws IOException, ClassNotFoundException {
		Set<String> allowed = new LinkedHashSet<String>();
		if (allowedNewFields != null) {
			for (String s : allowedNewFields) {
				allowed.add(s);
			}
		}
		StringBuilder report = new StringBuilder();
		Map<String, Long> savedUIDs = new LinkedHashMap<String, Long>();
		byte[] patched = patchUIDs(bytes, report, savedUIDs);
		lastReport = report.toString();
		refuseKnownBadReleases(savedUIDs);
		DiffingInputStream in = new DiffingInputStream(patched);
		Object o;
		try {
			o = in.readObject();
		} finally {
			in.close();
		}
		report.append(in.diffs);
		Set<String> unexpected = new LinkedHashSet<String>(in.localOnlyFields);
		unexpected.removeAll(allowed);
		lastReport = report.toString();
		if (!unexpected.isEmpty()) {
			throw new InvalidClassException("saved model lacks field(s) the current bartMachine needs: " + unexpected);
		}
		return o;
	}

	/**
	 * Fields added to the saved classes since bartMachine 1.3.4 whose default value (as left by deserialization) is
	 * correct for a model that was already built: they only steer building (the random draws and their generator, the
	 * seed, the number of chains: 0 = one per core, the pre-1.4.4 behaviour) or choose an optional fast path (the GPU
	 * predictor: false = the CPU path). Interval functions fall back to the generator when the tables are null.
	 * Any other field that a future release adds must be reviewed and added here before old models load with it.
	 */
	public static final String[] FIELDS_SAFE_TO_DEFAULT = {
		"bartMachineRegressionMultThread.num_chains",
		"bartMachineRegressionMultThread.use_gpu",
		"bartMachineRegressionMultThread.use_xoshiro",
		"bartMachineRegressionMultThread.seed",
		"bartMachineRegressionMultThread.dispersed_starts", //false: chains start from stumps, as in every older release
		"bartMachineRegressionMultThread.thin", //0 is read as 1 (getThin): no thinning, as in every older release
		"bartMachineRegressionMultThread.num_cuts", //0: split values are the node's distinct values, as in every older release
		"bartMachine_a_base.use_xoshiro",
		"bartMachine_a_base.seed",
	};

	/** Reads a model saved by a bartMachine release before 1.4.4 (see the class comment), refusing unreviewed new fields. */
	public static Object deserializeLegacyModel(byte[] bytes) throws IOException, ClassNotFoundException {
		return deserialize(bytes, FIELDS_SAFE_TO_DEFAULT);
	}

	/** A SHA-256 fingerprint of saved bytes, so the R side can reuse a model it already converted this session. */
	public static String fingerprint(byte[] bytes) throws java.security.NoSuchAlgorithmException {
		byte[] d = java.security.MessageDigest.getInstance("SHA-256").digest(bytes);
		StringBuilder sb = new StringBuilder(64);
		for (byte x : d) {
			sb.append(String.format("%02x", x));
		}
		return sb.toString();
	}

	/**
	 * Refuses models that read fine but were fit wrongly by the release that saved them. The releases are recognized by
	 * the (compiler-computed) serialVersionUIDs their classes had: bartMachine 1.4 and 1.4.1 are the only releases whose
	 * bartMachine_a_base had UID 7190855322611933093 while bartMachineClassification had UID 620183078398240381. Their
	 * classification models were sampled with a wrong probit variance table (fixed in 1.4.1.1), so their trees are
	 * meaningless (all probabilities near 0.5 here, while those releases themselves reported 0).
	 */
	static void refuseKnownBadReleases(Map<String, Long> savedUIDs) throws InvalidClassException {
		Long base = savedUIDs.get("bartMachine.bartMachine_a_base");
		Long classification = savedUIDs.get("bartMachine.bartMachineClassification");
		if (base != null && base == 7190855322611933093L && classification != null && classification == 620183078398240381L) {
			throw new InvalidClassException("this classification model was built by bartMachine 1.4 or 1.4.1, whose classification " + 
				"models were fit incorrectly (fixed in 1.4.1.1); it cannot be used, please rebuild it");
		}
	}

	/** Reports the differences without enforcing the allow-list (diagnostics only). */
	public static String describe(byte[] bytes) {
		StringBuilder report = new StringBuilder();
		try {
			byte[] patched = patchUIDs(bytes, report);
			DiffingInputStream in = new DiffingInputStream(patched);
			try {
				in.readObject();
				report.append(in.diffs);
				report.append("READ OK\n");
			} catch (Throwable t) {
				report.append(in.diffs);
				report.append("READ FAILED: ").append(t).append('\n');
			} finally {
				in.close();
			}
		} catch (Throwable t) {
			report.append("FAILED: ").append(t).append('\n');
		}
		return report.toString();
	}

	/**
	 * Copies the stream and overwrites the 8-byte serialVersionUID after every TC_CLASSDESC whose class name is one
	 * of ours and resolves locally. A match needs TC_CLASSDESC, a 2-byte length, that exact class name, the UID and
	 * a valid flags byte, so a false match inside model data is practically impossible.
	 */
	static byte[] patchUIDs(byte[] in, StringBuilder report) {
		return patchUIDs(in, report, new LinkedHashMap<String, Long>());
	}

	static byte[] patchUIDs(byte[] in, StringBuilder report, Map<String, Long> savedUIDs) {
		byte[] out = in.clone();
		ClassLoader loader = LenientDeserializer.class.getClassLoader();
		Map<String, Long> localUIDs = new LinkedHashMap<String, Long>();
		for (int i = 0; i + 3 < out.length; i++) {
			if (out[i] != TC_CLASSDESC) {
				continue;
			}
			int len = ((out[i + 1] & 0xff) << 8) | (out[i + 2] & 0xff);
			if (len < 5 || len > 200 || i + 3 + len + 9 > out.length) {
				continue;
			}
			int start = i + 3;
			if (!startsWithPrefix(out, start, len)) {
				continue;
			}
			String name = new String(out, start, len, StandardCharsets.UTF_8);
			if (!name.matches("[A-Za-z_][A-Za-z0-9_$.]*")) {
				continue;
			}
			int uidPos = start + len;
			byte flags = out[uidPos + 8];
			if ((flags & 0x02) == 0 && (flags & 0x04) == 0) { //neither SC_SERIALIZABLE nor SC_EXTERNALIZABLE
				continue;
			}
			Long local = localUIDs.get(name);
			if (local == null && !localUIDs.containsKey(name)) {
				try {
					Class<?> c = Class.forName(name, false, loader);
					ObjectStreamClass osc = Serializable.class.isAssignableFrom(c) ? ObjectStreamClass.lookup(c) : null;
					local = osc == null ? null : osc.getSerialVersionUID();
				} catch (Throwable t) {
					local = null;
				}
				localUIDs.put(name, local);
			}
			if (local == null) {
				continue;
			}
			long saved = 0;
			for (int k = 0; k < 8; k++) {
				saved = (saved << 8) | (out[uidPos + k] & 0xff);
			}
			savedUIDs.putIfAbsent(name, saved);
			if (saved != local) {
				long v = local;
				for (int k = 7; k >= 0; k--) {
					out[uidPos + k] = (byte) (v & 0xff);
					v >>>= 8;
				}
				report.append("UID ").append(name).append(": ").append(saved).append(" -> ").append(local).append('\n');
			}
			i = uidPos + 8;
		}
		return out;
	}

	private static boolean startsWithPrefix(byte[] b, int start, int len) {
		for (String p : PATCHABLE_PREFIXES) {
			if (len <= p.length()) {
				continue;
			}
			boolean ok = true;
			for (int k = 0; k < p.length(); k++) {
				if (b[start + k] != (byte) p.charAt(k)) {
					ok = false;
					break;
				}
			}
			if (ok) {
				return true;
			}
		}
		return false;
	}

	/** resolves classes through bartMachine's class loader and records how each stream class differs from the local one */
	private static final class DiffingInputStream extends ObjectInputStream {

		final StringBuilder diffs = new StringBuilder();
		final Set<String> localOnlyFields = new LinkedHashSet<String>();
		private final Set<String> seen = new LinkedHashSet<String>();
		private final ClassLoader loader = LenientDeserializer.class.getClassLoader();

		DiffingInputStream(byte[] b) throws IOException {
			super(new ByteArrayInputStream(b));
		}

		@Override
		protected Class<?> resolveClass(ObjectStreamClass desc) throws IOException, ClassNotFoundException {
			try {
				return Class.forName(desc.getName(), false, loader);
			} catch (ClassNotFoundException e) {
				return super.resolveClass(desc);
			}
		}

		@Override
		protected ObjectStreamClass readClassDescriptor() throws IOException, ClassNotFoundException {
			ObjectStreamClass stream = super.readClassDescriptor();
			String name = stream.getName();
			if (seen.add(name) && startsWithPrefix(name.getBytes(StandardCharsets.UTF_8), 0, name.length())) {
				compare(stream);
			}
			return stream;
		}

		private void compare(ObjectStreamClass stream) {
			String name = stream.getName();
			Class<?> c;
			try {
				c = Class.forName(name, false, loader);
			} catch (Throwable t) {
				diffs.append("CLASS ").append(name).append(" is not in this bartMachine\n");
				return;
			}
			ObjectStreamClass local = ObjectStreamClass.lookup(c);
			if (local == null) {
				diffs.append("CLASS ").append(name).append(" is no longer Serializable\n");
				return;
			}
			Map<String, String> s = fields(stream), l = fields(local);
			String simple = name.substring(name.lastIndexOf('.') + 1);
			for (Map.Entry<String, String> e : s.entrySet()) {
				String lt = l.get(e.getKey());
				if (lt == null) {
					diffs.append("DROPPED ").append(simple).append('.').append(e.getKey()).append(" ").append(e.getValue()).append('\n');
				} else if (!lt.equals(e.getValue())) {
					diffs.append("TYPE CHANGED ").append(simple).append('.').append(e.getKey()).append(" ").append(e.getValue()).append(" -> ").append(lt).append('\n');
				}
			}
			for (Map.Entry<String, String> e : l.entrySet()) {
				if (!s.containsKey(e.getKey())) {
					diffs.append("DEFAULTED ").append(simple).append('.').append(e.getKey()).append(" ").append(e.getValue()).append('\n');
					localOnlyFields.add(simple + "." + e.getKey());
				}
			}
		}

		private static Map<String, String> fields(ObjectStreamClass d) {
			Map<String, String> m = new LinkedHashMap<String, String>();
			for (ObjectStreamField f : d.getFields()) {
				m.put(f.getName(), f.isPrimitive() ? String.valueOf(f.getTypeCode()) : f.getTypeString());
			}
			return m;
		}
	}
}
