import java.math.BigInteger;
import java.nio.ByteBuffer;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.KeyFactory;
import java.security.MessageDigest;
import java.security.Signature;
import java.security.spec.PKCS8EncodedKeySpec;
import java.util.HexFormat;

/**
 * Binds the devnet quote to a StartBoost challenge: writes the challenge, enclave key, and MR config ID into the TD report and
 * re-signs the TD report with the synthetic attestation key. Layout and challenge follow the registry's startBoost.
 *
 * Usage: java SignQuote.java TEMPLATE ATTESTATION_KEY OUT REGISTRY OPERATOR VALIDATOR PERIOD CHALLENGE_HEIGHT VRF ENCLAVE_KEY_HEX MR_CONFIG_JSON
 */
public class SignQuote {
    private static final String ALPHABET = "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz";
    private static final int MR_CONFIG_ID = 232, REPORT_DATA = 568, SIGNED_LENGTH = 632, SIGNATURE = 636;

    static byte[] base58(String s) {
        BigInteger value = BigInteger.ZERO;
        for (char c : s.toCharArray()) {
            int digit = ALPHABET.indexOf(c);
            if (digit < 0) throw new IllegalArgumentException("Invalid Base58: " + s);
            value = value.multiply(BigInteger.valueOf(58)).add(BigInteger.valueOf(digit));
        }
        byte[] bytes = value.toByteArray();
        int sign = bytes.length > 1 && bytes[0] == 0 ? 1 : 0;
        int zeros = 0;
        while (zeros < s.length() && s.charAt(zeros) == '1') zeros++;
        byte[] out = new byte[zeros + bytes.length - sign];
        System.arraycopy(bytes, sign, out, zeros, bytes.length - sign);
        return out;
    }

    public static void main(String[] a) throws Exception {
        if (a.length != 11) throw new IllegalArgumentException("Expected 11 arguments, see the class comment");
        byte[] quote = Files.readAllBytes(Path.of(a[0]));
        MessageDigest sha256 = MessageDigest.getInstance("SHA-256");
        sha256.update("waves-hearth-startboost-v1".getBytes(StandardCharsets.UTF_8));
        for (int i = 3; i <= 5; i++) sha256.update(base58(a[i]));
        sha256.update(ByteBuffer.allocate(16).putLong(Long.parseLong(a[6])).putLong(Long.parseLong(a[7])).array());
        sha256.update(base58(a[8]));
        byte[] enclaveKey = HexFormat.of().parseHex(a[9]);
        if (enclaveKey.length != 32) throw new IllegalArgumentException("Expected a 32-byte enclave key");
        System.arraycopy(sha256.digest(), 0, quote, REPORT_DATA, 32);
        System.arraycopy(enclaveKey, 0, quote, REPORT_DATA + 32, 32);

        sha256.update("dstack-mr-config-v3:".getBytes(StandardCharsets.UTF_8));
        sha256.update((byte) 0);
        byte[] configId = new byte[48];
        configId[0] = 3;
        System.arraycopy(sha256.digest(Files.readAllBytes(Path.of(a[10]))), 0, configId, 1, 32);
        System.arraycopy(configId, 0, quote, MR_CONFIG_ID, configId.length);

        Signature signer = Signature.getInstance("SHA256withECDSAinP1363Format");
        signer.initSign(KeyFactory.getInstance("EC").generatePrivate(new PKCS8EncodedKeySpec(Files.readAllBytes(Path.of(a[1])))));
        signer.update(quote, 0, SIGNED_LENGTH);
        System.arraycopy(signer.sign(), 0, quote, SIGNATURE, 64);
        Files.write(Path.of(a[2]), quote);
    }
}
