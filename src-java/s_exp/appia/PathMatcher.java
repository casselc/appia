package s_exp.appia;

import clojure.lang.ExceptionInfo;
import clojure.lang.IMapEntry;
import clojure.lang.Keyword;
import clojure.lang.MapEntry;
import clojure.lang.PersistentArrayMap;
import clojure.lang.RT;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;

/**
 * Routes of one request method, matched against a URI.
 *
 * <p>Fully static routes are looked up by exact URI first: a literal child
 * wins at every segment of the trie, so an exact hit is what the trie walk
 * would return. When every route is static there is no trie at all.
 */
final class PathMatcher {

    private final HashMap<String, IMapEntry> exact;
    private final Node root;

    private PathMatcher(HashMap<String, IMapEntry> exact, Node root) {
        this.exact = exact;
        this.root = root;
    }

    /**
     * The {@code [handler path-params]} entry of the route matching
     * {@code uri}, or {@code null}. A URI that does not start with {@code /}
     * matches nothing.
     */
    IMapEntry match(String uri) {
        IMapEntry entry = exact.get(uri);
        if (entry != null || root == null || !uri.startsWith("/")) {
            return entry;
        }
        return uri.length() == 1 ? root.matchEnd(uri, null) : root.match(uri, 1, null);
    }

    /** Collects the routes of one method, in insertion order. */
    static final class Builder {

        private final HashMap<String, IMapEntry> exact = new HashMap<>();
        private final HashMap<String, String> structures = new HashMap<>();
        private final NodeBuilder root = new NodeBuilder();

        /** Adds the route of {@code path}; a {@code null} value is no route. */
        void add(String path, Object value) {
            List<Segment> segments = Segment.parse(path);
            String structure = Segment.structure(segments);
            String previous = structures.putIfAbsent(structure, path);
            if (previous != null && !previous.equals(path)) {
                throw new ExceptionInfo(
                        "Routes have the same match structure: " + previous + " and " + path,
                        RT.map(
                                Keyword.intern("path"), path,
                                Keyword.intern("conflicts-with"), previous));
            }
            root.insert(segments, 0, value, path);
            if (value != null && isStatic(segments)) {
                exact.put(staticUri(segments), MapEntry.create(value, PersistentArrayMap.EMPTY));
            }
        }

        PathMatcher build() {
            return new PathMatcher(exact, root.isStatic() ? null : root.freeze(new ArrayList<>()));
        }

        private static boolean isStatic(List<Segment> segments) {
            for (Segment s : segments) {
                if (s.kind != Segment.Kind.LITERAL) {
                    return false;
                }
            }
            return true;
        }

        // The URI a static route matches: "/" then its literals joined with '/'.
        private static String staticUri(List<Segment> segments) {
            StringBuilder sb = new StringBuilder("/");
            for (int i = 0; i < segments.size(); i++) {
                if (i > 0) {
                    sb.append('/');
                }
                sb.append(segments.get(i).literal);
            }
            return sb.toString();
        }
    }
}
