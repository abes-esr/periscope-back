package fr.abes.periscope.core.criterion;

import fr.abes.periscope.core.exception.CriterionOperatorMismatchException;
import fr.abes.periscope.core.exception.IllegalCriterionException;
import fr.abes.periscope.core.exception.IllegalOperatorException;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;

import static org.junit.jupiter.api.Assertions.*;

class CriterionNormalizationTest {

    @Test
    @DisplayName("Normalisation CriterionTitleWords et CriterionEditor avec listes non modifiables sans mutation des entrées")
    void testUnmodifiableInputsAndNoMutation() {
        List<String> rawWords = Collections.unmodifiableList(Arrays.asList("  monde  ", "  ", "\tlibre\n"));
        List<String> rawWordOps = Collections.unmodifiableList(Arrays.asList(LogicalOperator.AND, LogicalOperator.OR, LogicalOperator.EXCEPT));

        CriterionTitleWords titleWords = new CriterionTitleWords(LogicalOperator.OR, rawWords, rawWordOps);
        assertEquals(Arrays.asList("monde", "libre"), titleWords.getTitleWords());
        assertEquals(Arrays.asList(LogicalOperator.AND, LogicalOperator.EXCEPT), titleWords.getTitleWordOperators());
        assertEquals(LogicalOperator.OR, titleWords.getBlocOperator());
        assertEquals(Arrays.asList("  monde  ", "  ", "\tlibre\n"), rawWords);

        List<String> rawEditors = Collections.unmodifiableList(Arrays.asList("  Presses   Universitaires  ", null, "  Elsevier  "));
        List<String> rawEditorOps = Collections.unmodifiableList(Arrays.asList(LogicalOperator.AND, LogicalOperator.EXCEPT, LogicalOperator.OR));

        CriterionEditor editor = new CriterionEditor(rawEditors, rawEditorOps);
        assertEquals(Arrays.asList("Presses   Universitaires", "Elsevier"), editor.getEditors());
        assertEquals(Arrays.asList(LogicalOperator.AND, LogicalOperator.OR), editor.getEditorOperators());
        assertEquals(LogicalOperator.AND, editor.getBlocOperator());
        assertEquals(Arrays.asList("  Presses   Universitaires  ", null, "  Elsevier  "), rawEditors);
    }

    @Test
    @DisplayName("Filtrage partiel conserve l'alignement strict valeurs/opérateurs")
    void testPartialFilteringPreservesOperatorAlignment() {
        List<String> values = Arrays.asList(" ", "foo", "  ", "bar");
        List<String> operators = Arrays.asList(LogicalOperator.AND, LogicalOperator.OR, LogicalOperator.EXCEPT, LogicalOperator.EXCEPT);

        CriterionTitleWords titleWords = new CriterionTitleWords(values, operators);
        assertEquals(Arrays.asList("foo", "bar"), titleWords.getTitleWords());
        assertEquals(Arrays.asList(LogicalOperator.OR, LogicalOperator.EXCEPT), titleWords.getTitleWordOperators());

        CriterionEditor editor = new CriterionEditor(LogicalOperator.EXCEPT, values, operators);
        assertEquals(Arrays.asList("foo", "bar"), editor.getEditors());
        assertEquals(Arrays.asList(LogicalOperator.OR, LogicalOperator.EXCEPT), editor.getEditorOperators());
        assertEquals(LogicalOperator.EXCEPT, editor.getBlocOperator());
    }

    @Test
    @DisplayName("Valeurs uniquement blanches ou nulles produisent des listes normalisées vides sans exception")
    void testAllBlankOrNullValuesYieldEmptyListsWithoutException() {
        CriterionTitleWords titleWords = new CriterionTitleWords(
                Arrays.asList("   ", "\t\n", null),
                Arrays.asList(LogicalOperator.AND, LogicalOperator.OR, LogicalOperator.EXCEPT)
        );
        assertTrue(titleWords.getTitleWords().isEmpty());
        assertTrue(titleWords.getTitleWordOperators().isEmpty());

        CriterionEditor editor = new CriterionEditor(
                LogicalOperator.OR,
                Arrays.asList("   ", "\u0020", null),
                Arrays.asList(LogicalOperator.AND, LogicalOperator.OR, LogicalOperator.EXCEPT)
        );
        assertTrue(editor.getEditors().isEmpty());
        assertTrue(editor.getEditorOperators().isEmpty());
    }

    @Test
    @DisplayName("Exceptions conservées : liste vide/nulle, désalignement opérateurs, opérateur illégal même avec valeur blanche")
    void testValidationExceptionsPreserved() {
        assertThrows(IllegalCriterionException.class,
                () -> new CriterionTitleWords(Collections.emptyList(), Collections.emptyList()));
        assertThrows(IllegalCriterionException.class,
                () -> new CriterionTitleWords(null, Collections.emptyList()));
        assertThrows(IllegalCriterionException.class,
                () -> new CriterionEditor(Collections.emptyList(), Collections.emptyList()));
        assertThrows(IllegalCriterionException.class,
                () -> new CriterionEditor(LogicalOperator.AND, null, Collections.emptyList()));

        assertThrows(CriterionOperatorMismatchException.class,
                () -> new CriterionTitleWords(Arrays.asList("a", "b"), Collections.singletonList(LogicalOperator.AND)));
        assertThrows(CriterionOperatorMismatchException.class,
                () -> new CriterionEditor(Collections.singletonList("a"), null));

        assertThrows(IllegalOperatorException.class,
                () -> new CriterionTitleWords(Collections.singletonList("   "), Collections.singletonList("INVALID")));
        assertThrows(IllegalOperatorException.class,
                () -> new CriterionEditor(Arrays.asList("a", "   "), Arrays.asList(LogicalOperator.AND, "XOR")));
        assertThrows(IllegalOperatorException.class,
                () -> new CriterionEditor("BAD_BLOC", Collections.singletonList("a"), Collections.singletonList(LogicalOperator.AND)));
    }

    @Test
    @DisplayName("normalizeValuesAndOperators vide les listes cibles pré-remplies et rejette les cibles nulles")
    void testNormalizeValuesAndOperatorsTargetListContracts() {
        List<String> targetValues = new ArrayList<>(Arrays.asList("stale"));
        List<String> targetOperators = new ArrayList<>(Arrays.asList(LogicalOperator.EXCEPT));

        Criterion.normalizeValuesAndOperators(
                Arrays.asList("  alpha  ", "   "),
                Arrays.asList(LogicalOperator.OR, LogicalOperator.AND),
                targetValues,
                targetOperators
        );

        assertEquals(Collections.singletonList("alpha"), targetValues);
        assertEquals(Collections.singletonList(LogicalOperator.OR), targetOperators);

        assertThrows(NullPointerException.class, () -> Criterion.normalizeValuesAndOperators(
                Collections.singletonList("a"), Collections.singletonList(LogicalOperator.AND), null, targetOperators));
        assertThrows(NullPointerException.class, () -> Criterion.normalizeValuesAndOperators(
                Collections.singletonList("a"), Collections.singletonList(LogicalOperator.AND), targetValues, null));
    }
}
