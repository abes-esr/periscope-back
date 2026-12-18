package fr.abes.periscope.core.criterion;

import fr.abes.periscope.core.exception.CriterionOperatorMismatchException;
import fr.abes.periscope.core.exception.IllegalCriterionException;
import fr.abes.periscope.core.exception.IllegalOperatorException;
import fr.abes.periscope.core.util.TYPE_NOTICE;
import lombok.Getter;
import lombok.Setter;

import java.util.List;
import java.util.Objects;

/**
 * Représente un bloc générique de recherche.
 * Une requête de recherche est formalisée selon :
 * Bloc0 <span class="strong">Connecteur1 Bloc1</span> Connecteur2 Bloc2 ConnecteurN BlocN
 * Cette classe représente un bloc générique de recherche avec son connecteur logique.
 */
@Getter
@Setter
public abstract class Criterion {

    /** Vrai si le bloc est le premier bloc de la requête : Bloc0
     *  Faux si le bloc est connecté avec un autre bloc via @link{#blocOperator}
     * Connecteur1 Bloc1
     */
    protected Boolean isFirst;

    /** Connecteur logique pour le bloc (ET/OU/SAUF) */
    protected String blocOperator;

    protected TYPE_NOTICE typeNotice;
    /**
     * Constrcteur de critère de recherche pour un premier bloc.
     * L'opérateur appliqué par défaut est @link{LogicalOperator.AND}
     */
    protected Criterion() {
        this.isFirst = true;
        this.typeNotice = TYPE_NOTICE.BIBLIO;
        this.blocOperator = LogicalOperator.AND; //Par defaut
    }

    protected Criterion(TYPE_NOTICE typeNotice) {
        this.isFirst = true;
        this.typeNotice = typeNotice;
        this.blocOperator = LogicalOperator.AND;
    }

    /**
     * Constrcteur de critère de recherche avec un connecteur de bloc
     * @param operator String Connecteur logique
     * @param typeNotice Indique le type de notice concernée par le critère
     * @throws IllegalOperatorException si le connecteur n'est pas reconnu
     */
    protected Criterion(String operator, TYPE_NOTICE typeNotice) {
        this.isFirst = false;
        this.typeNotice = typeNotice;

        switch (operator) {
            case LogicalOperator.AND:
                this.blocOperator = LogicalOperator.AND;
                break;
            case LogicalOperator.OR:
                this.blocOperator = LogicalOperator.OR;
                break;
            case LogicalOperator.EXCEPT:
                this.blocOperator = LogicalOperator.EXCEPT;
                break;
            default:
                throw new IllegalOperatorException("Bloc operator doesn't match ["+LogicalOperator.AND+", "+LogicalOperator.OR+", "+LogicalOperator.EXCEPT+"]");
        }
    }

    /**
     * Valide les listes candidates de valeurs et d'opérateurs, supprime les espaces en début et fin
     * de chaque valeur et filtre les valeurs nulles ou vides ainsi que leurs opérateurs associés.
     * Si toutes les valeurs candidates deviennent vides après nettoyage, les listes cibles restent
     * vides sans lever d'exception afin de permettre au constructeur de requête d'ignorer le critère.
     *
     * @param candidatesValues    Liste brute des valeurs candidates
     * @param candidatesOperators Liste brute des opérateurs associés
     * @param normalizedValues    Liste cible recevant les valeurs nettoyées et non vides
     * @param normalizedOperators Liste cible recevant les opérateurs alignés avec {@code normalizedValues}
     * @throws IllegalCriterionException          si {@code candidatesValues} est nul ou vide
     * @throws CriterionOperatorMismatchException si {@code candidatesOperators} est nul ou de taille différente
     * @throws IllegalOperatorException           si {@code candidatesOperators} contient un opérateur non autorisé
     */
    protected static void normalizeValuesAndOperators(
            List<String> candidatesValues,
            List<String> candidatesOperators,
            List<String> normalizedValues,
            List<String> normalizedOperators) {
        Objects.requireNonNull(normalizedValues, "normalizedValues must not be null");
        Objects.requireNonNull(normalizedOperators, "normalizedOperators must not be null");

        if (candidatesValues == null || candidatesValues.isEmpty()) {
            throw new IllegalCriterionException("Criteria list is empty");
        }

        if (candidatesOperators == null || candidatesOperators.size() != candidatesValues.size()) {
            throw new CriterionOperatorMismatchException("Criteria list size mismatch the operators list size");
        }

        boolean onlyAcceptedOperator = candidatesOperators.stream().allMatch(operator ->
                LogicalOperator.AND.equals(operator)
                        || LogicalOperator.OR.equals(operator)
                        || LogicalOperator.EXCEPT.equals(operator));

        if (!onlyAcceptedOperator) {
            throw new IllegalOperatorException("Operators contains illegal values. Accepted value : "
                    + LogicalOperator.AND + "/" + LogicalOperator.OR + "/" + LogicalOperator.EXCEPT);
        }

        normalizedValues.clear();
        normalizedOperators.clear();

        for (int i = 0; i < candidatesValues.size(); i++) {
            String rawValue = candidatesValues.get(i);
            if (rawValue != null) {
                String trimmed = rawValue.trim();
                if (!trimmed.isEmpty()) {
                    normalizedValues.add(trimmed);
                    normalizedOperators.add(candidatesOperators.get(i));
                }
            }
        }
    }
}
