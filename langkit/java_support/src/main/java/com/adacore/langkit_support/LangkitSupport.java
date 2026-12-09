package com.adacore.langkit_support;

import java.io.IOException;
import java.lang.reflect.Method;
import java.lang.UnsupportedOperationException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.function.Function;
import java.util.Iterator;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.stream.Stream;

import com.oracle.truffle.api.CompilerDirectives;
import com.oracle.truffle.api.interop.TruffleObject;


public class LangkitSupport {

    // ==========
    // Exceptions
    // ==========

    /** Base class for exceptions. */
    public abstract static class LangkitException extends RuntimeException {
        private static final long serialVersionUID = 1L;

        protected LangkitException(String message) {
            super(message);
        }
    }

    /** Exception to raise when interface default methods are not overrode. */
    public static final
    class NotImplementedException extends RuntimeException {
        private static final long serialVersionUID = 1L;
        public NotImplementedException () {};

        @Override
        public String getMessage(){
            return "Missing default method override";
        }
    }

    /** Exception to represent errors during project manipulation. */
    public static class ProjectManagerException extends LangkitException {
        private static final long serialVersionUID = 1L;
        public ProjectManagerException(final String message) {
            super(message);
        }
    }

    // ==========
    // Reflection utils
    // ==========

    public static final class Reflection {

        /**
         * This class represents the reflection description of an analysis
         * library. This is the main entry point of the reflection API.
         *
         * @param enumMap All enumeration types defined by the analysis
         *                library.
         * @param structMap All structure types defined by the analysis
         *                  library.
         * @param nodeMap All node types defined by the analysis library.
         */
        public record Library(
            Map<String, Enum> enumMap,
            Map<String, Struct> structMap,
            Map<String, Node> nodeMap
        ) {}

        /**
         * This class represents the description of an enumeration type.
         *
         * @param clazz Java class of the enumeration.
         * @param doc Documentation of this enumeration type, if one has been
         *            defined.
         * @param values Values available in this enumeration.
         */
        public record Enum(
            Class<? extends EnumInterface> clazz,
            Optional<String> doc,
            List<EnumValue> values
        ) {}

        /**
         * This class represents a value in an enumeration type.
         *
         * @param name Value name, as defined in the Lkt spec.
         * @param javaValue Java value corresponding to it.
         */
        public record EnumValue(
            String name,
            EnumInterface javaValue
        ) {}

        /**
         * This class represents the description of a structure type.
         *
         * @param isPublic Whether this struct type is exposed in the library
         *                 public API.
         * @param clazz Java class corresponding to the structure.
         * @param doc Documentation of this struct type, if there is one.
         * @param fields Fields present in the structure.
         */
        public record Struct(
            boolean isPublic,
            Class<? extends StructInterface> clazz,
            Optional<String> doc,
            List<StructField> fields
        ) {}

        /**
         * This class represents a field in a structure type.
         *
         * @param name Name of the field as defined in the Lkt spec.
         * @param doc Documentation of this field, if there is one.
         * @param type Java class representing the type of the field.
         * @param defaultValue Default value of this field, if there is one.
         * @param accessor Functional value used to read this field from a
         *                 struct instance.
         */
        public record StructField(
            String name,
            Optional<String> doc,
            Class<?> type,
            Optional<Object> defaultValue,
            Function<StructInterface, Object> accessor
        ) {
            /** Return this field's value from the given struct. */
            public Object read(StructInterface struct) {
                return accessor.apply(struct);
            }
        }

        /**
        * This class represents the description of a node.
        *
        * @param kind Kind of the node. This kind is null if the node is
        *             abstract.
        * @param isTokenNode Whether the node is a token node.
        * @param isListNode Whether the node is a list node.
        * @param clazz Java class of the node.
        * @param className Simple name of the Java class of the node.
        * @param doc Documentation of this node type, if there is one.
        * @param fields Fields of the node, sorted by parsing order.
        * @param fieldDescriptions Map containing description for all fields
        *                          of the node.
        */
        public record Node(
            NodeKindInterface kind,
            boolean isTokenNode,
            boolean isListNode,
            Class<? extends NodeInterface> clazz,
            String className,
            Optional<String> doc,
            String[] fields,
            Map<String, Field> fieldDescriptions
        ) {}

        /**
        * This class represents the description of a node field.
        *
        * @param doc Documentation of the field, if there is one.
        * @param javaMethod Reference to the Java method for the field.
        * @param params Parameters of the method.
        * @param memberRef Member reference corresponding to this field.
        * @param isNullable Whether the field result may be null.
        */
        public record Field(
            Optional<String> doc,
            Method javaMethod,
            List<Param> params,
            MemberReferenceInterface memberRef,
            boolean isNullable
        ) {}

        /**
        * This class represents a parameter description.
        *
        * @param type Type of the parameter
        * @param name Name of the parameter
        * @param defaultValue Optional default value of the parameter.
        */
        public record Param(
            Class<?> type,
            String name,
            Optional<Object> defaultValue
        ) {}

    }

    // ==========
    // Project managing
    // ==========

    /**
     * Abstract class representing a project manager that fetches project files
     * and creates analysis contexts.
     */
    public abstract static class ProjectManager {
        /**
         * Returns all files in project.
         *
         * <p>
         * Requests in language servers such as ``textDocument/references``
         * require to have a list of all units used in the project. Thus, it is
         * recommended to list all sources on creation of the ProjectManager.
         * By doing so, we are able to provide all the units in which to look
         * for references instead of expecting the user to open all files
         * manually, or by looking up the list of units only when the user
         * requests it, which may delay the request.
         */
        public abstract String[] getFiles();

        /** Returns a new AnalysisContext. */
        public abstract AnalysisContextInterface createContext();

        /** Returns diagnostics raised during project loading. */
        public abstract List<String> getDiagnostics();
    }

    /**
     * Dummy project manager used to fetch files if no project manager was
     * provided by the Langkit library.
     *
     * <p>
     * The capacities provided by this class are limited: it is expected to
     * implement a language specific {@link ProjectManager} in order to cover
     * all desired cases.
     */
    public static class DummyProjectManager extends ProjectManager {

        private String[] files;
        private AnalysisContextInterface context;
        private List<String> diagnostics;

        /**
         * Searches all sources in the opened project.
         */
        private void searchFiles(List<String> extensions) {
            try (Stream<Path> paths =
                    Files.walk( Paths.get(System.getProperty("user.dir")))) {
                // We traverse recursively the current directory. To avoid this
                // taking too long, if there are too many files, just ignore
                // everthing and wait for the client to open files to read
                // them.
                int count = 0;
                ArrayList<String> files = new ArrayList<>();
                var pathIterator = paths.iterator();
                while (pathIterator.hasNext() && count < 200) {
                    Path p = pathIterator.next();
                    count++;
                    String file = p.toString();
                    if (extensions.stream().anyMatch(file::endsWith) &&
                            Files.isRegularFile(p)) {
                        files.add(file);
                    }
                }
                this.files = files.toArray(new String[0]);
            } catch (IOException e) {
                throw new ProjectManagerException(e.getMessage());
            }
        }

        public DummyProjectManager(
                AnalysisContextInterface context,
                List<String> extensions) {
            // TODO: Emit a warning when the DummyProjectManager is used
            this.context = context;
            searchFiles(extensions);
        }

        @Override
        public String[] getFiles() {
            return files;
        }

        @Override
        public AnalysisContextInterface createContext() {
            return context;
        }

        @Override
        public List<String> getDiagnostics() {
            return diagnostics;
        }
    }

    // ==========
    // Common interfacing API
    // ==========

    /**
     * This is the base interface of all classes representing Langkit analysis
     * libraries.
     */
    public interface AnalysisLibrary {
        public static Reflection.Library getDescription() {
            throw new NotImplementedException();
        }
    }

    /** Classes that implement this interface wrap the langkit characters
     *  which are 32 bit wide. */
    public interface CharInterface {}

    /**
     * Reference to a symbol. Symbols are owned by analysis contexts, so they
     * must not outlive them. This type exists only in the C API, and roughly
     * wraps the corresponding Ada type (an array fat pointer).
     */
    public interface SymbolInterface {}

    public static class SourceLocationRange {

        /** The start of the range. */
        public final SourceLocation start;

        /** The end of the range. */
        public final SourceLocation end;

        public SourceLocationRange(
                final SourceLocation start,
                final SourceLocation end) {
            this.start = start;
            this.end = end;
        }

        public final SourceLocation getStart() {
            return start;
        }

        public final SourceLocation getEnd() {
            return end;
        }
    }

    public static class SourceLocation implements Comparable<SourceLocation> {

        /** The line of the source location. */
        public final int line;

        /** The column of the source location. */
        public final short column;

        public SourceLocation(final int line, final short column) {
            this.line = line;
            this.column = column;
        }

        @Override
        public int compareTo(SourceLocation other) {
            if (this.line == other.line)
                return this.column - other.column;
            return this.line - other.line;
        }
    }

    public abstract static class Text implements AutoCloseable {

        @Override
        public abstract void close();

        /** The size of the text. */
        public abstract long getLength();

        /** If the text is allocated. */
        public abstract boolean getIsAllocated();

        /** If the text object is the owner of its buffer. */
        public abstract boolean getIsOwner();

        /** The content of the text in a Java string. */
        public abstract String getContent();
    }

    /**
     * Diagnostic for an analysis unit: cannot open the source file, parsing
     * error, ...
     */
    public abstract static class Diagnostic {

        /** The location of the error. */
        public abstract SourceLocationRange getSourceLocationRange();

        /** The message of the error. */
        public abstract Text getMessage();
    }

    /** Default method for rendering solver diagnostics. */
    public static String renderSolverDiag(SolverDiagnosticInterface diag) {
        String message = diag.gMessageTemplate();
        for (var arg : diag.gArgs()) {
            String str;
            if (arg instanceof LangkitSupport.TypeInterface decl)
                str = decl.gFullName();
            else if (arg instanceof LangkitSupport.DeclarationInterface decl)
                str = decl.gFullNames()[0];
            else
                str = arg.getText();
            message = message.replaceFirst("\\{\\}", str);
        }
        return message;
    }

    /** Base for all enumerations defined in a Langkit spec. */
    public interface EnumInterface {}

    /** Base interface for all iterators defined in a Langkit spec. */
    public interface LangkitIterator<T> extends Iterator<T>, AutoCloseable {
        @Override void close();
    }

    /** Base interface for all structs defined in a Langkit spec. */
    public interface StructInterface {
        /** Return the description of this struct's type. */
        Reflection.Struct getDescription();
    }

    public interface NodeKindInterface extends EnumInterface {
        Reflection.Node getDescription();
    }

    public interface TokenKindInterface extends EnumInterface {
        /**
         * Get the C value from the enum instance.
         *
         * @return The int C value of the enum instance.
         */
        public abstract int toC();
    }

    /**
     * Reference to a token in an analysis unit.
     */
    public interface TokenInterface extends TruffleObject {
        /** The source location range of the token. */
        public abstract SourceLocationRange getSourceLocationRange();

        /** The analysis unit of the token */
        public abstract AnalysisUnit getUnit();

        /** The text of the token. */
        public abstract String getText();

        /** The kind of the token. */
        public abstract TokenKindInterface getKind();

        /** Return whether the token is a trivia. */
        public abstract boolean isTrivia();

        /** Return whether the token is a none token. */
        public abstract boolean isNone();

        /** The next token. */
        public abstract TokenInterface next();

        /** The previous token. */
        public abstract TokenInterface previous();

        /** Check if the token is equivalent to the other one. */
        @CompilerDirectives.TruffleBoundary
        public default boolean isEquivalent(TokenInterface other) {
             throw new NotImplementedException();
        }
    }

    /**
     * Result of applying a rewriting session.
     *
     * On success, ``Success`` is true.
     *
     * On failure, ``Success`` is false, ``Unit`` is set to the unit on which
     * rewriting failed, and ``Diagnostics`` is set to related rewriting
     * errors.
     */
    public abstract static class RewritingApplyResult implements AutoCloseable {
        /** Whether the rewriting application was successful. */
        public final boolean success;

        public RewritingApplyResult(final boolean success) {
            this.success = success;
        }

        @Override
        public abstract void close();

        /** Return all diagnostics. */
        public abstract Diagnostic[] getDiagnostics();
    }

    /** Handle for an analysis context rewriting session. */
    public interface RewritingContextInterface extends
        AutoCloseable, TruffleObject {
        /** Return whether the rewriting context is closed. */
        public abstract boolean isClosed();

        /**
         * Apply all modifications to Handle's analysis context. If that
         * worked, close Handle and return (Success => True). Otherwise,
         * reparsing did not work, so keep Handle and its Context unchanged and
         * return details about the error that happened.
         *
         * Note that on success, this invalidates all related unit/node
         * handles.
         */
        public abstract RewritingApplyResult apply();

        /**
         * Discard all modifications registered in Handle and close Handle.
         * This invalidates all related unit/node handles.
         */
        public abstract void close();

        /** Get all rewriting units in this context. */
        public abstract RewritingUnitInterface[] rewritingUnits();

        /**
         * Create a new regular node of the given Kind and assign it the given
         * Children.
         *
         * Except for lists, which can have any number of children, the size of
         * Children must match the number of children associated to the given
         * Kind. Besides, all given children must not be tied.
         */
        @CompilerDirectives.TruffleBoundary
        public default RewritingNodeInterface createNode(
            final NodeKindInterface kind,
            final RewritingNodeInterface... children)
        {
            throw new NotImplementedException();
        }

        /** Create a new token node with the given Kind and Text. */
        @CompilerDirectives.TruffleBoundary
        public default RewritingNodeInterface createTokenNode(
            final NodeKindInterface kind,
            final String text
        ) {
            throw new NotImplementedException();
        }

        /**
         * Create a tree of new nodes from the given Template string, replacing
         * placeholders with nodes in Arguments and parsed according to the
         * given grammar Rule.
         */
        @CompilerDirectives.TruffleBoundary
        public default RewritingNodeInterface createFromTemplate(
            final String templage,
            final String rule,
            final RewritingNodeInterface... arguments
        ) {
            throw new NotImplementedException();
        }
    }

    /**
     * Counterpart of an analysis unit with rewriting actions applied to it.
     */
    public interface RewritingUnitInterface extends TruffleObject {
        AnalysisUnit getAnalysisUnit();
        String unparse();
        String unparseWithPartialFormatting();
    }

    /** Interface to override how source files are fetched and decoded. */
    public interface FileReaderInterface extends AutoCloseable {
        @Override void close();
    }

    /**
     * Interface to fetch analysis units from a name and a unit kind.
     *
     * The unit provider mechanism provides an abstraction which assumes that
     * to any couple (unit name, unit kind) we can associate at most one source
     * file. This means that several couples can be associated to the same
     * source file, but on the other hand, only one one source file can be
     * associated to a couple.
     *
     * This is used to make the semantic analysis able to switch from one
     * analysis units to another.
     *
     * See the documentation of each unit provider for the exact semantics of
     * the unit name/kind information.
     */
    public interface UnitProviderInterface extends AutoCloseable {
        @Override void close();
    }

    /** Interface to handle events sent by the analysis context. */
    public interface EventHandlerInterface extends AutoCloseable {
        @Override void close();
    }

    /**
     * Represents a context for all source analysis. This is the first type
     * needed to start analyzing sources. It will contain the result of all
     * analysis, and is the main holder for all the data.
     */
    public interface AnalysisContextInterface extends
        AutoCloseable, TruffleObject {

        /**
         * Get an analysis unit from the given file in the current context.
         *
         * @param fileName The file to get the analysis unit from.
         * @return The new analysis unit.
         */
        public abstract AnalysisUnit getUnitFromFile(String fileName);

        /**
         * Get an analysis unit from the given file in the current context with
         * additional parameters.
         *
         * @param fileName The file to get the analysis unit from.
         * @param charset  The charset of the given file.
         * @return The new analysis unit.
         */
        public abstract AnalysisUnit getUnitFromFile(
                final String fileName,
                final String charset);

        /**
         * Get an analysis unit from the given file in the current context with
         * additional parameters.
         *
         * @param fileName The file to get the analysis unit from.
         * @param charset  The charset of the given file.
         * @param reparse  If the file should be reparsed.
         * @return The new analysis unit.
         */
        public abstract AnalysisUnit getUnitFromFile(
                final String fileName,
                final String charset,
                final boolean reparse);

        /**
         * Get a new analysis unit with the given file name and content in the
         * current context
         *
         * @param buffer The content of the file.
         * @param name   The file name associated to the analysis unit.
         * @return The new analysis unit.
         */
        public abstract AnalysisUnit getUnitFromBuffer(
                final String buffer,
                final String name);

        /**
         * Get a new analysis unit from the context unit provider by its name
         * and its kind. Use additional parameter to configure the way the
         * unit is parsed.
         *
         * @param name Name of the unit to get.
         * @param kind Kind of the unit to get as a string.
         * @param charset Charset to parse the analysis unit.
         * @param reparse Whether to reparse the analysis unit.
         * @return The new analysis unit if it is found, null otherwise.
         */
        @CompilerDirectives.TruffleBoundary
        public default AnalysisUnit getUnitFromProvider(
            String name,
            String kind,
            String charset,
            boolean reparse
        ) {
            throw new NotImplementedException();
        }

        /**
         * Get a new analysis unit from the context unit provider by its name
         * and its kind.
         *
         * @param name Name of the unit to get.
         * @param kind Kind of the unit to get as a string.
         * @return The new analysis unit if it is found, null otherwise.
         */
        @CompilerDirectives.TruffleBoundary
        public default AnalysisUnit getUnitFromProvider(
            String name,
            String kind
        ) {
            return getUnitFromProvider(name, kind, null, false);
        }

        /** Create a symbol from a String. */
        public default SymbolInterface createSymbol(String text) {
            throw new NotImplementedException();
        }

        /**
         * Return this library's NONE rewriting node.
         */
        public default RewritingNodeInterface getNoneRewritingNode() {
            throw new NotImplementedException();
        }

        /**
         * Start a rewriting session for Context.
         *
         * This handle will keep track of all changes to do on Context's
         * analysis units. Once the set of changes is complete, call the Apply
         * procedure to actually update Context. This makes it possible to
         * inspect the "old" Context state while creating the list of changes.
         *
         * There can be only one rewriting session per analysis context, so
         * this will raise an Existing_Rewriting_Handle_Error exception if
         * Context already has a living rewriting session.
         */
        @CompilerDirectives.TruffleBoundary
        public default RewritingContextInterface startRewriting() {
            throw new NotImplementedException();
        }

        /**
         * Get the current rewriting session for the context. This may return
         * null if no rewriting session has been started for now.
         */
        @CompilerDirectives.TruffleBoundary
        public default RewritingContextInterface getRewritingContext() {
            throw new NotImplementedException();
        }

        /**
         * Create an analysis context with its parameters.
         *
         * @param charset The charset for the analysis context, it can be null.
         * @param fileReader The file reader for the analysis context,
         *                   it can be null.
         * @param unitProvider The unit provider for the analysis context,
         *                    it can be null.
         * @param eventHandler The event handler for the analysis context,
         *                    it can be null.
         * @param withTrivia If the analysis context should include trivias.
         * @param tabStop The effect of the tabulations on the column number.
         * @return The newly create analysis unit.
         */
        @CompilerDirectives.TruffleBoundary
        public default AnalysisContextInterface create(
            final String charset,
            final FileReaderInterface fileReader,
            final UnitProviderInterface unitProvider,
            final EventHandlerInterface eventHandler,
            final boolean withTrivia,
            final int tabStop
        ) {
            throw new NotImplementedException();
        }

        /** Create a new analysis context with the default parameters. */
        @CompilerDirectives.TruffleBoundary
        public static AnalysisContextInterface create() {
            throw new NotImplementedException();
        }

        /** @see java.lang.AutoCloseable#close() */
        public abstract void close();

        /**
         * Assign in ``Context`` configuration pragmas files to analysis units
         * as described in ``Global_Pragmas`` (configuration pragmas file that
         * applies to all analysis units, or null) and ``Local_Pragmas``
         * (mapping that associates an analysis unit to the local configuration
         * pragmas file that applies to it).
         *
         * This raises a ``Precondition_Failure`` exception if any analysis
         * unit in ``Mapping`` does not belong to ``Context`` or if an analysis
         * unit appears twice as a key in ``Mapping``.
         */
        @CompilerDirectives.TruffleBoundary
        public default void setConfigPragmasMapping(
            AnalysisUnit globalPragmas,
            Map<AnalysisUnit, AnalysisUnit> localPragmas
        ) {
            throw new NotImplementedException();
        }
    }

    /** This type represents the analysis of a single file. */
    public abstract static class AnalysisUnit implements TruffleObject {

        /** The root node of the analysis unit. */
        public abstract NodeInterface getRoot();

        /** The analysis unit file name with its full path. */
        public abstract String getFileName();

        /** The analysis unit file name. */
        public abstract String getFileName(boolean fullPath);

        /** The number of token in the analysis unit. */
        public abstract int getTokenCount();

        /** The number of trivia in the analysis unit. */
        public abstract int getTriviaCount();

        /** The first token of the analysis unit. */
        public abstract TokenInterface getFirstToken();

        /** The last token of the analysis unit. */
        public abstract TokenInterface getLastToken();

        /** The text of the analysis unit in a string. */
        public abstract String getText();

        /** The analysis context that owns the unit. */
        public abstract AnalysisContextInterface getContext();

        /** The list of associated parsing diagnostics. */
        public abstract Diagnostic[] getDiagnostics();

        /**
         * Get the rewriting unit associated to this analysis unit if there is
         * one.
         */
        public RewritingUnitInterface getRewritingUnit() {
            throw new UnsupportedOperationException(
                "The library implementation doesn't support rewriting"
            );
        }
    }

    /** This type represents a member reference. */
    public interface MemberReferenceInterface extends EnumInterface {
        int toC();
    }

    /** This type represents the rewriting node. */
    public interface RewritingNodeInterface {
        /** Return the None value for this type. */
        @CompilerDirectives.TruffleBoundary
        static RewritingNodeInterface getNONE() {
            throw new NotImplementedException();
        }

        /** Get the kind of this node. */
        @CompilerDirectives.TruffleBoundary
        default NodeKindInterface getKind() {
            throw new NotImplementedException();
        }

        /** Return a copy of this node. */
        RewritingNodeInterface clone();

        /** Get whether the rewriting node is a null node. */
        boolean isNone();

        /** Return whether this rewriting node is tied. */
        boolean isTied();

        /** Insert a node before this node. */
        @CompilerDirectives.TruffleBoundary
        default void insertBefore(
            final RewritingNodeInterface toInsert)
        {
            throw new NotImplementedException();
        }

        /** Replace this node by a new node. */
        @CompilerDirectives.TruffleBoundary
        default void replace(RewritingNodeInterface newNode) {
            throw new NotImplementedException();
        }

        /** Insert a node after this node. */
        @CompilerDirectives.TruffleBoundary
        default void insertAfter(RewritingNodeInterface toInsert) {
            throw new NotImplementedException();
        }

        /** Insert a node first amongst this node siblings. */
        @CompilerDirectives.TruffleBoundary
        default void insertFirst(RewritingNodeInterface toInsert) {
            throw new NotImplementedException();
        }

        /** Insert a node last amongst this node siblings. */
        @CompilerDirectives.TruffleBoundary
        default void insertLast(RewritingNodeInterface toInsert) {
            throw new NotImplementedException();
        }

        /** Remove this node from its parent. */
        void removeFromParent();

        /** Get a child of this node. */
        @CompilerDirectives.TruffleBoundary
        default RewritingNodeInterface getChild(
            MemberReferenceInterface childReference
        ) {
            throw new NotImplementedException();
        }

        /** Set the child of this node. */
        @CompilerDirectives.TruffleBoundary
        default void setChild(
            MemberReferenceInterface childMember,
            RewritingNodeInterface child
        ) {
            throw new NotImplementedException();
        }
    }

    /** The base type shared by all Langkit nodes. */
    public interface NodeInterface extends TruffleObject {
        /** The description of the node. */
        public abstract Reflection.Node getDescription();

        /** The list of all field names of the node. */
        public abstract String[] getFieldNames();

        /**
         * The map containing the list of all field names and their description.
         */
        public abstract Map<String, ? extends Reflection.Field>
            getFieldDescriptions();

        /** Get the description of a field by its name. */
        public abstract Reflection.Field getFieldDescription(String name);

        /** Whether the node is a list node. */
        public abstract boolean isListNode();

        /** Whether the node is a token node. */
        public abstract boolean isTokenNode();

        /** The token starting this node. */
        public abstract TokenInterface tokenStart();

        /** The token ending this node. */
        public abstract TokenInterface tokenEnd();

        /** Whether the node is a none node. */
        public abstract boolean isNone();

        /** The analysis unit owning the node. */
        public abstract AnalysisUnit getUnit();

        /** The list of children nodes. */
        public abstract NodeInterface[] children();

        /** The number of children. */
        public abstract int getChildrenCount();

        /** The nth child of the node. */
        public abstract NodeInterface getChild(int n);

        /** Get a stream on this node subtree. */
        Stream<? extends NodeInterface> walk();

        /** The text of the node. */
        public abstract String getText();

        /** The image of the node. */
        public abstract String getImage();

        /** The source location range of the node. */
        public abstract SourceLocationRange getSourceLocationRange();

        /** The rewriting node of the node. */
        @CompilerDirectives.TruffleBoundary
        public default RewritingNodeInterface getRewritingNode() {
            throw new NotImplementedException();
        }

        /** The parsing tree in a string. */
        public abstract String dumpTree();

        /** Dumps the parsing tree in the given string builder. */
        public abstract void dumpTree(StringBuilder builder);

        /** The parent of the node. */
        public abstract NodeInterface parent();

        /** The parents of the node. */
        public abstract NodeInterface[] parents(boolean includingSelf);
    }

    /**
     * Describes an interpretation of a reference. Can be attached to logic
     * atoms (e.g. Binds) to indicate under which interpretation this
     * particular atom was produced, which can in turn be used to produce
     * informative diagnostics for resolution failures.
     */
    public interface LogicContextInterface {
        public default NodeInterface gRefNode() {
            throw new NotImplementedException();
        }

        public default NodeInterface gDeclNode() {
            throw new NotImplementedException();
        }
    }

    /**
     * A raw diagnostic produced by a solver resolution failure.
     * This contains as much information as possible to allow formatters
     * down the chain to filter/choose which diagnostics to show among
     * a set of diagnostics produced for a single equation.
     */
    public interface SolverDiagnosticInterface {
        /**
         * Return the string explaining the error, which may contain holes
         * represented by the ``{}`` characters.
         */
        public default String gMessageTemplate() {
            throw new NotImplementedException();
        }

        /**
         * Return an array of nodes, which are to be plugged in the holes of
         * the template in the same order (i.e. the first argument goes into
         * the first hole of the template, etc.).
         */
        public default NodeInterface[] gArgs() {
            throw new NotImplementedException();
        }

        /** Return the node which indicates the location of the error. */
        public default NodeInterface gLocation() {
            throw new NotImplementedException();
        }

        /**
         * Return the array of contexts that were deemed relevant for this
         * error.
         */
        public default LogicContextInterface[] gContexts() {
            throw new NotImplementedException();
        }
    }

    /**
     * Interface to be implemented by all nodes that will support common LSP
     * requests: run name resolution or code completion.
     */
    public interface LspNodeInterface extends NodeInterface {
        /** Return True if this node is an entry point for name resolution. */
        public default boolean gXrefEntryPoint() {
            throw new NotImplementedException();
        }

        /** Return a list of completion item. */
        public default CompletionItemInterface[] gCompleteItems() {
            throw new NotImplementedException();
        }

        /**
         * Run name resolution on this node if it is an entry point and return
         * all raised diagnostics, if any.
         */
        public default SolverDiagnosticInterface[] gNameresDiagnostics() {
            throw new NotImplementedException();
        }
    }

    /**
     * Interface representing identifiers that define an entity in the
     * analyzed source code.
     */
    public interface DefiningNameInterface extends NodeInterface {
        /** Return the full name defined by this DefiningName. */
        public default String gFullName() {
            throw new NotImplementedException();
        }

        /**
         * Return a string containing the detail of this defining name to
         * display when hovering or in completion items (generally the type or
         * prototype).
         */
        public default String gDeclDetail() {
            throw new NotImplementedException();
        }

        /**
         * Return an integer correspoding to the LSP's CompletionItemKind
         * type.
         */
        public default int gCompletionItemKind() {
            throw new NotImplementedException();
        }

        /** Return the documentation associated to this defining name. */
        public default String gDocumentation() {
            throw new NotImplementedException();
        }

        /** Return the type associated to this defining name. */
        public default TypeInterface gGetType() {
            throw new NotImplementedException();
        }

        /**
         * Return an array of RefResults containing all references in the given
         * AnalysisUnits.
         */
        public default RefResultInterface[] gFindAllReferences(
                final AnalysisUnit[] units) {
            throw new NotImplementedException();
        }

        /**
         * Return an array of DefiningName containing all implementations of
         * the DefiningName in the given units.
         */
        public default DefiningNameInterface[] gFindImplementations(
                final AnalysisUnit[] units) {
            throw new NotImplementedException();
        }
    }

    /** Interface representing types in the analyzed source code. */
    public interface TypeInterface extends NodeInterface {
        /** Return the full name of the type. */
        public default String gFullName() {
            throw new NotImplementedException();
        }

        /** Return the DefiningName of the type associated to this type. */
        public default DefiningNameInterface gDefiningName() {
            throw new NotImplementedException();
        }
    }

    /**
     * Interface representing nodes that can have a type in the analyzed source
     * code.
     */
    public interface TypableNodeInterface extends NodeInterface {
        /** Return the type of the associated to this node. */
        public default TypeInterface gExprType() {
            throw new NotImplementedException();
        }
    }

    /** Interface representing nodes that reference a definition. */
    public interface ReferenceInterface extends NodeInterface {
        /** Return the DefiningName referenced by this object. */
        public default DefiningNameInterface gReferencedDefiningName() {
            throw new NotImplementedException();
        }
    }

    /**
     * Interface representing a declaration containing at least one defined
     * name.
     */
    public interface DeclarationInterface extends NodeInterface {
        /** Return the full name declared by this node. */
        public default String[] gFullNames() {
            throw new NotImplementedException();
        }

        /** Return the list of names defined by this definition. */
        public default DefiningNameInterface[] gDefiningNames() {
            throw new NotImplementedException();
        }
    }

    /**
     * Interface representing a struct that contains completion information.
     */
    public interface CompletionItemInterface {
        /** Return the declaration for this completion item. */
        public default DeclarationInterface gDecl() {
            throw new NotImplementedException();
        }
    }

    /**
     * Interface representing a struct that contains referencing information.
     */
    public interface RefResultInterface {
        /** Return the reference of this RefResult. */
        public default ReferenceInterface gRef() {
            throw new NotImplementedException();
        }
    }
}
