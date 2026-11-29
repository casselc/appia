package s_exp.appia;

import clojure.lang.ExceptionInfo;
import clojure.lang.Keyword;
import clojure.lang.RT;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.regex.Matcher;

/**
 * One segment of a route path, in the openapi path format.
 *
 * <ul>
 *   <li>{@code posts}: a literal</li>
 *   <li>{@code {id}}: a whole-segment param</li>
 *   <li>{@code {name}.{ext}}, {@code v{major}}: a pattern of literals and
 *       params within the segment</li>
 *   <li>{@code *}: a wildcard taking the rest of the path</li>
 * </ul>
 */
final class Segment {

    enum Kind { LITERAL, PARAM, PATTERN, WILDCARD }

    /** Param key of the remainder captured by a wildcard. */
    static final Keyword WILDCARD_KEY = Keyword.intern("*");

    private static final java.util.regex.Pattern PARAM_PATTERN = java.util.regex.Pattern.compile("\\{([^}]+)\\}");
    private static final Segment WILDCARD = new Segment(Kind.WILDCARD, null, null, null);

    final Kind kind;
    final String literal;
    final Keyword param;
    final Object[] parts;

    private Segment(Kind kind, String literal, Keyword param, Object[] parts) {
        this.kind = kind;
        this.literal = literal;
        this.param = param;
        this.parts = parts;
    }

    /**
     * The segments of {@code path}, split as URIs are when matching: {@code /}
     * has none, and every other {@code /} starts one, even if it is empty, so
     * {@code /a/} is {@code a} then an empty segment.
     *
     * @throws ExceptionInfo when {@code path} does not start with {@code /}
     */
    static List<Segment> parse(String path) {
        if (!path.startsWith("/")) {
            throw new ExceptionInfo("Route path must start with /: " + path,
                    RT.map(Keyword.intern("path"), path));
        }
        List<Segment> segments = new ArrayList<>();
        if (path.length() > 1) {
            for (String s : path.substring(1).split("/", -1)) {
                segments.add(parseSegment(s));
            }
        }
        validate(path, segments);
        return segments;
    }

    /**
     * Rejects route forms whose apparent meaning cannot be represented by the
     * matcher without discarding information.
     */
    private static void validate(String path, List<Segment> segments) {
        Set<Keyword> params = new HashSet<>();
        for (int i = 0; i < segments.size(); i++) {
            Segment segment = segments.get(i);
            if (segment.kind == Kind.WILDCARD) {
                if (i != segments.size() - 1) {
                    throw new ExceptionInfo("Route wildcard must be the final segment: " + path,
                            RT.map(Keyword.intern("path"), path));
                }
                continue;
            }
            if (segment.kind == Kind.PARAM) {
                addParam(path, params, segment.param);
                continue;
            }
            if (segment.kind == Kind.PATTERN) {
                for (Object part : segment.parts) {
                    if (part instanceof Keyword) {
                        addParam(path, params, (Keyword) part);
                    }
                }
            }
        }
    }

    private static void addParam(String path, Set<Keyword> params, Keyword param) {
        if (param == WILDCARD_KEY) {
            throw new ExceptionInfo("Route param name * is reserved for wildcards: " + path,
                    RT.map(Keyword.intern("path"), path, Keyword.intern("param"), param));
        }
        if (!params.add(param)) {
            throw new ExceptionInfo("Duplicate route param " + param + ": " + path,
                    RT.map(Keyword.intern("path"), path, Keyword.intern("param"), param));
        }
    }

    /**
     * Canonical matcher structure, excluding param names. Routes with equal
     * structures match exactly the same URI set and cannot safely coexist.
     */
    static String structure(List<Segment> segments) {
        StringBuilder sb = new StringBuilder();
        for (Segment segment : segments) {
            sb.append('/');
            switch (segment.kind) {
                case LITERAL:
                    appendLiteral(sb, segment.literal);
                    break;
                case PARAM:
                    sb.append('P');
                    break;
                case PATTERN:
                    sb.append('S');
                    for (Object part : segment.parts) {
                        if (part instanceof String) {
                            appendLiteral(sb, (String) part);
                        } else {
                            sb.append('P');
                        }
                    }
                    break;
                case WILDCARD:
                    sb.append('W');
                    break;
                default:
                    throw new IllegalStateException("unknown segment kind: " + segment.kind);
            }
        }
        return sb.toString();
    }

    private static void appendLiteral(StringBuilder sb, String literal) {
        sb.append('L').append(literal.length()).append(':').append(literal);
    }

    private static Segment parseSegment(String s) {
        if (s.equals("*")) {
            return WILDCARD;
        }
        Matcher m = PARAM_PATTERN.matcher(s);
        if (m.matches()) {
            return new Segment(Kind.PARAM, null, Keyword.intern(m.group(1)), null);
        }
        m.reset();
        // alternating literals and param keys, e.g. "{name}.{ext}" -> [:name "." :ext]
        List<Object> parts = new ArrayList<>();
        int pos = 0;
        while (m.find()) {
            if (m.start() > pos) {
                parts.add(s.substring(pos, m.start()));
            } else if (!parts.isEmpty()) {
                // without a literal between them there is no way to split the values
                throw new ExceptionInfo("Ambiguous route segment, adjacent params: " + s,
                        RT.map(Keyword.intern("segment"), s));
            }
            parts.add(Keyword.intern(m.group(1)));
            pos = m.end();
        }
        if (parts.isEmpty()) {
            return new Segment(Kind.LITERAL, s, null, null);
        }
        if (pos < s.length()) {
            parts.add(s.substring(pos));
        }
        return new Segment(Kind.PATTERN, null, null, parts.toArray());
    }
}
