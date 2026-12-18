package fr.abes.periscope.core.repository.solr;

import fr.abes.periscope.core.criterion.*;
import fr.abes.periscope.core.entity.solr.NoticeSolr;
import fr.abes.periscope.core.entity.solr.NoticeSolrField;
import fr.abes.periscope.core.repository.solr.impl.AdvancedNoticeSolrRepositoryImpl;
import org.assertj.core.util.Lists;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.data.domain.PageRequest;
import org.springframework.data.domain.Sort;
import org.springframework.data.solr.core.DefaultQueryParser;
import org.springframework.data.solr.core.SolrTemplate;
import org.springframework.data.solr.core.query.Criteria;
import org.springframework.data.solr.core.query.FacetQuery;
import org.springframework.data.solr.core.query.SimpleFacetQuery;
import org.springframework.data.solr.core.query.SimpleField;
import org.springframework.data.solr.core.query.SimpleQuery;
import org.springframework.data.solr.core.query.result.FacetPage;
import org.springframework.data.solr.core.query.result.SolrResultPage;

import java.util.*;

import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.*;


public class SolrQueryBuilderTest {

    private SolrQueryBuilder builderQuery = new SolrQueryBuilder();

    @Test
    @DisplayName("Test construction requête à facettes avec une zone biblio")
    void testConstructRequeteFacetteWithZoneBiblio() {
        List<Criterion> criteresNotices = new LinkedList<>();

        List<String> ppn = Arrays.asList("123456789");
        String ppnOperators = "ET";
        CriterionPpn criterionPpn = new CriterionPpn(ppnOperators, ppn);
        criteresNotices.add(criterionPpn);

        FacetQuery query = builderQuery.constructFacetQuery(criteresNotices, new LinkedList<>());
        DefaultQueryParser dqp = new DefaultQueryParser(null);
        String actualQuery = dqp.getQueryString(query, null);
        assertEquals(actualQuery, "(zone_001:123456789)");
    }

    @Test
    @DisplayName("Test construction requête à facettes avec une zone exemplaire")
    void testConsructRequeteFacetteWithZoneExemplaire() {
        List<Criterion> criteresExemp = new LinkedList<>();

        List<String> pcp = Arrays.asList("PCAq", "PCAuv");
        List<String> pcpOperators = Arrays.asList("OU", "OU");
        CriterionPcp criterionPcp = new CriterionPcp(pcp, pcpOperators);
        criteresExemp.add(criterionPcp);

        FacetQuery query = builderQuery.constructFacetQuery(new LinkedList<>(), criteresExemp);
        DefaultQueryParser dqp = new DefaultQueryParser(null);
        String actualQuery = dqp.getQueryString(query, null);
        assertEquals(actualQuery, "{!parent which=notice_type:notice}((pcpList:PCAq OR pcpList:PCAuv))");

        List<String> rcr = Arrays.asList("123456789");
        List<String> rcrOperators = Arrays.asList("ET");
        CriterionRcr criterionRcr = new CriterionRcr(rcr, rcrOperators);
        criteresExemp.add(criterionRcr);

        query = builderQuery.constructFacetQuery(new LinkedList<>(), criteresExemp);
        actualQuery = dqp.getQueryString(query, null);
        assertEquals(actualQuery, "{!parent which=notice_type:notice}(((pcpList:PCAq OR pcpList:PCAuv)) AND ((rcrList:123456789)))");
    }

    @Test
    @DisplayName("Test construction requête à facette avec des zones de tous les niveaux")
    void testConstructRequeteFacetteWithZones() {
        List<Criterion> criteresNotices = new LinkedList<>();
        List<Criterion> criteresExemp = new LinkedList<>();

        List<String> ppn = Arrays.asList("123456789");
        String ppnOperators = "OU";
        CriterionPpn criterionPpn = new CriterionPpn(ppnOperators, ppn);
        criteresNotices.add(criterionPpn);


        List<String> pcp = Arrays.asList("PCAq", "PCAuv");
        List<String> pcpOperators = Arrays.asList("ET", "ET");
        CriterionPcp criterionPcp = new CriterionPcp(pcp, pcpOperators);
        criteresNotices.add(criterionPcp);

        FacetQuery query = builderQuery.constructFacetQuery(criteresNotices, criteresExemp);
        DefaultQueryParser dqp = new DefaultQueryParser(null);
        String actualQuery = dqp.getQueryString(query, null);
        assertEquals("((zone_001:123456789) AND ((pcpList:PCAq AND pcpList:PCAuv)))", actualQuery);

    }

    @Test
    @DisplayName("Test ajout facettes")
    void testAjoutFacette(){
        List<String> facettes = new ArrayList<>();
        facettes.add("DOCUMENT_TYPE");
        FacetQuery query = new SimpleFacetQuery();
        query = builderQuery.addFacetsNotices(query, facettes);
        assertTrue(query.hasFacetOptions());
        assertTrue(query.getFacetOptions().getFacetOnFields().contains(new SimpleField(NoticeSolrField.DOCUMENT_TYPE)));

        facettes.add("NB_LOC");
        query = builderQuery.addFacetsNotices(query, facettes);
        assertTrue(query.hasFacetOptions());
        assertEquals(query.getFacetOptions().getFacetOnFields().size(), 2);
        assertTrue(query.getFacetOptions().getFacetOnFields().contains(new SimpleField(NoticeSolrField.NB_LOC)));
    }

    @Test
    @DisplayName("test construction filtres facettes")
    void testFiltreFacette() {
        List<CriterionFacette> facettes = new LinkedList<>();
        facettes.add(new CriterionFacette("DOCUMENT_TYPE", Lists.newArrayList("Périodiques")));
        facettes.add(new CriterionFacette("LANGUAGE", Lists.newArrayList("FR", "US")));

        FacetQuery query = new SimpleFacetQuery();
        query = builderQuery.addFacetsFilters(query, facettes);

        assertEquals(2, query.getFilterQueries().size());
        assertEquals("document_type", query.getFilterQueries().get(0).getCriteria().getField().getName());
        assertEquals("Périodiques", query.getFilterQueries().get(0).getCriteria().getPredicates().iterator().next().getValue());
        assertEquals("language", query.getFilterQueries().get(1).getCriteria().getField().getName());
        Iterator<Criteria.Predicate> language = query.getFilterQueries().get(1).getCriteria().getPredicates().iterator();
        assertEquals("FR", language.next().getValue());
        assertEquals("US", language.next().getValue());
    }

    @Test
    @DisplayName("test construction filtres facettes si vide")
    void testFiltreFacetteEmpty() {
        List<CriterionFacette> facettes = new LinkedList<>();

        FacetQuery query = new SimpleFacetQuery();
        query = builderQuery.addFacetsFilters(query, facettes);

        assertEquals(0, query.getFilterQueries().size());
    }

    private String toQueryString(Criteria criteria) {
        DefaultQueryParser dqp = new DefaultQueryParser(null);
        return dqp.getQueryString(new SimpleQuery(criteria), null);
    }

    @Test
    @DisplayName("Trim des espaces début/fin pour CriterionTitleWords et CriterionEditor (espaces internes conservés pour éditeur)")
    void testTrimTitleWordsAndEditorInBuildQuery() {
        CriterionTitleWords titleCriterion = new CriterionTitleWords(
                Arrays.asList("  monde  ", "\tlibre\n"),
                Arrays.asList(LogicalOperator.AND, LogicalOperator.AND)
        );
        Criteria titleCriteria = builderQuery.buildQuery(Collections.singletonList(titleCriterion));
        assertNotNull(titleCriteria);
        String titleQuery = toQueryString(titleCriteria);
        assertEquals(
                "(((zone_530$a:monde OR zone_531$a_t:monde OR zone_200$a_t:monde OR zone_200$c_t:monde OR zone_200$d_t:monde OR zone_200$e_t:monde OR zone_200$i_t:monde) AND ((zone_530$a:libre OR zone_531$a_t:libre OR zone_200$a_t:libre OR zone_200$c_t:libre OR zone_200$d_t:libre OR zone_200$e_t:libre OR zone_200$i_t:libre))))",
                titleQuery
        );

        CriterionEditor editorCriterion = new CriterionEditor(
                Arrays.asList("  Presses   Universitaires  ", "  Elsevier  "),
                Arrays.asList(LogicalOperator.AND, LogicalOperator.OR)
        );
        Criteria editorCriteria = builderQuery.buildQuery(Collections.singletonList(editorCriterion));
        assertNotNull(editorCriteria);
        String editorQuery = toQueryString(editorCriteria);
        assertEquals("((zone_210$c_t:\"Presses   Universitaires\" OR (zone_210$c_t:Elsevier)))", editorQuery);
    }

    @Test
    @DisplayName("Filtrage partiel des valeurs vides/nulles et préservation de l'alignement des opérateurs (ET/OU/SAUF)")
    void testPartialEmptyValuesPreserveOperatorAlignmentInQuery() {
        List<String> rawValues = Arrays.asList(" ", "foo", "  ", "bar");
        List<String> rawOperators = Arrays.asList(LogicalOperator.AND, LogicalOperator.OR, LogicalOperator.EXCEPT, LogicalOperator.EXCEPT);

        CriterionTitleWords titleCriterion = new CriterionTitleWords(rawValues, rawOperators);
        String titleQuery = toQueryString(builderQuery.buildQuery(Collections.singletonList(titleCriterion)));
        assertEquals(
                "(((zone_530$a:foo OR zone_531$a_t:foo OR zone_200$a_t:foo OR zone_200$c_t:foo OR zone_200$d_t:foo OR zone_200$e_t:foo OR zone_200$i_t:foo) AND -((zone_530$a:bar OR zone_531$a_t:bar OR zone_200$a_t:bar OR zone_200$c_t:bar OR zone_200$d_t:bar OR zone_200$e_t:bar OR zone_200$i_t:bar))))",
                titleQuery
        );

        CriterionEditor editorCriterion = new CriterionEditor(rawValues, rawOperators);
        String editorQuery = toQueryString(builderQuery.buildQuery(Collections.singletonList(editorCriterion)));
        assertEquals("((zone_210$c_t:foo AND -(zone_210$c_t:bar)))", editorQuery);

        CriterionEditor editorWithNull = new CriterionEditor(
                Arrays.asList("  ", null, "Gallimard"),
                Arrays.asList(LogicalOperator.AND, LogicalOperator.OR, LogicalOperator.EXCEPT)
        );
        assertEquals("((zone_210$c_t:Gallimard))", toQueryString(builderQuery.buildQuery(Collections.singletonList(editorWithNull))));
    }

    @Test
    @DisplayName("Critères uniquement blancs/nuls retournent null seuls et sont ignorés proprement en début, milieu ou fin de requête")
    void testAllBlankCriteriaYieldNullAloneAndAreSkippedInAnyPosition() {
        CriterionTitleWords emptyTitle = new CriterionTitleWords(
                Arrays.asList("   ", "\t\n", null),
                Arrays.asList(LogicalOperator.AND, LogicalOperator.OR, LogicalOperator.EXCEPT)
        );
        CriterionEditor emptyEditor = new CriterionEditor(
                LogicalOperator.EXCEPT,
                Arrays.asList("  ", null),
                Arrays.asList(LogicalOperator.AND, LogicalOperator.OR)
        );

        assertNull(builderQuery.buildQuery(null));
        assertNull(builderQuery.buildQuery(Collections.emptyList()));
        assertNull(builderQuery.buildQuery(Collections.singletonList(emptyTitle)));
        assertNull(builderQuery.buildQuery(Collections.singletonList(emptyEditor)));
        assertNull(builderQuery.buildQuery(Arrays.asList(emptyTitle, null, emptyEditor)));

        // Premier bloc vide suivi d'un bloc valide en OU ou SAUF -> le bloc valide devient la racine
        CriterionIssn issnAfterEmptyOr = new CriterionIssn(LogicalOperator.OR, Collections.singletonList("1234-5678"));
        assertEquals("(zone_011$a:1234\\-5678)", toQueryString(builderQuery.buildQuery(Arrays.asList(emptyTitle, issnAfterEmptyOr))));

        CriterionPpn ppnAfterEmptyExcept = new CriterionPpn(LogicalOperator.EXCEPT, Collections.singletonList("038042681"));
        assertEquals("(zone_001:038042681)", toQueryString(builderQuery.buildQuery(Arrays.asList(emptyEditor, ppnAfterEmptyExcept))));

        // Bloc vide au milieu (avec SAUF) entre deux blocs valides
        CriterionIssn issnFirst = new CriterionIssn(Collections.singletonList("1234-5678"));
        CriterionPpn ppnLast = new CriterionPpn(LogicalOperator.AND, Collections.singletonList("038042681"));
        assertEquals(
                "((zone_011$a:1234\\-5678) AND (zone_001:038042681))",
                toQueryString(builderQuery.buildQuery(Arrays.asList(issnFirst, emptyEditor, ppnLast)))
        );

        // Bloc vide en fin de liste (avec ET, OU, SAUF)
        for (String blocOp : Arrays.asList(LogicalOperator.AND, LogicalOperator.OR, LogicalOperator.EXCEPT)) {
            CriterionTitleWords trailingEmpty = new CriterionTitleWords(blocOp, Collections.singletonList("   "), Collections.singletonList(LogicalOperator.AND));
            assertEquals("(zone_011$a:1234\\-5678)", toQueryString(builderQuery.buildQuery(Arrays.asList(issnFirst, trailingEmpty))));
        }
    }

    @Test
    @DisplayName("constructFacetQuery gère proprement criteriaNotice vide, criteriaExemp vide ou les deux vides après filtrage")
    void testConstructFacetQueryWithEmptyFilteredCriteria() {
        DefaultQueryParser dqp = new DefaultQueryParser(null);
        CriterionTitleWords emptyNoticeCriterion = new CriterionTitleWords(
                Arrays.asList("   ", "\t"),
                Arrays.asList(LogicalOperator.AND, LogicalOperator.OR)
        );
        CriterionEditor emptyExempLikeCriterion = new CriterionEditor(
                Collections.singletonList("   "),
                Collections.singletonList(LogicalOperator.AND)
        );

        // 1. criteriaNotice devient vide, criteriaExemp valide
        CriterionPcp validPcp = new CriterionPcp(Collections.singletonList("PCAq"), Collections.singletonList(LogicalOperator.AND));
        FacetQuery onlyExempQuery = builderQuery.constructFacetQuery(
                Collections.singletonList(emptyNoticeCriterion),
                Collections.singletonList(validPcp)
        );
        assertNotNull(onlyExempQuery.getCriteria());
        assertEquals("{!parent which=notice_type:notice}((pcpList:PCAq))", dqp.getQueryString(onlyExempQuery, null));
        assertTrue(onlyExempQuery.getFilterQueries().isEmpty());

        // 2. criteriaExemp devient vide, criteriaNotice valide
        CriterionPpn validPpn = new CriterionPpn(Collections.singletonList("123456789"));
        FacetQuery onlyNoticeQuery = builderQuery.constructFacetQuery(
                Collections.singletonList(validPpn),
                Collections.singletonList(emptyExempLikeCriterion)
        );
        assertNotNull(onlyNoticeQuery.getCriteria());
        assertEquals("(zone_001:123456789)", dqp.getQueryString(onlyNoticeQuery, null));
        assertTrue(onlyNoticeQuery.getFilterQueries().isEmpty());

        // 3. Les deux listes deviennent vides après filtrage -> pas de SimpleQuery(null) ni addCriteria(null)
        FacetQuery bothEmptyQuery = builderQuery.constructFacetQuery(
                Collections.singletonList(emptyNoticeCriterion),
                Collections.singletonList(emptyExempLikeCriterion)
        );
        assertNull(bothEmptyQuery.getCriteria());
        assertTrue(bothEmptyQuery.getFilterQueries().isEmpty());
    }

    @Test
    @DisplayName("Tous les autres types de critères vides (ou listes nulles) sont ignorés sans exception par SolrQueryBuilder")
    void testAllOtherEmptyCriteriaIgnoredSafely() {
        List<Criterion> emptyCriteria = Arrays.asList(
                mock(CriterionPpn.class),
                mock(CriterionIssn.class),
                mock(CriterionRcr.class),
                mock(CriterionPcp.class),
                mock(CriterionPpnParent.class),
                mock(CriterionCountry.class),
                mock(CriterionLanguage.class),
                mock(CriterionStatutBib.class),
                mock(CriterionTitleWords.class),
                mock(CriterionEditor.class)
        );

        assertNull(builderQuery.buildQuery(emptyCriteria));

        CriterionIssn validIssn = new CriterionIssn(LogicalOperator.OR, Collections.singletonList("9999-9999"));
        List<Criterion> mixed = new ArrayList<>(emptyCriteria);
        mixed.add(validIssn);
        assertEquals("(zone_011$a:9999\\-9999)", toQueryString(builderQuery.buildQuery(mixed)));
    }

    @Test
    @DisplayName("AdvancedNoticeSolrRepositoryImpl renvoie un résultat vide sans appeler SolrTemplate si tous les critères sont vides après filtrage")
    void testAdvancedNoticeSolrRepositoryHandlesAllEmptyCriteriaWithoutQueryingSolr() {
        SolrTemplate solrTemplate = mock(SolrTemplate.class);
        AdvancedNoticeSolrRepositoryImpl repository = new AdvancedNoticeSolrRepositoryImpl(solrTemplate, builderQuery);
        repository.setCore("periscope-v2");
        repository.setNbExemplaires("100");

        CriterionTitleWords emptyTitle = new CriterionTitleWords(Collections.singletonList("   "), Collections.singletonList(LogicalOperator.AND));
        CriterionEditor emptyEditor = new CriterionEditor(LogicalOperator.EXCEPT, Collections.singletonList(" \t "), Collections.singletonList(LogicalOperator.AND));

        List<NoticeSolr> listResult = repository.findNoticesByCriteria(
                Arrays.asList(emptyTitle, emptyEditor),
                Sort.unsorted(),
                PageRequest.of(0, 10)
        );
        assertTrue(listResult.isEmpty());

        FacetPage<NoticeSolr> facetResult = repository.findNoticesWithFacetQuery(
                Collections.singletonList(emptyTitle),
                Collections.singletonList(emptyEditor),
                Collections.singletonList("DOCUMENT_TYPE"),
                Collections.emptyList(),
                Sort.unsorted(),
                PageRequest.of(0, 10)
        );
        assertTrue(facetResult.getContent().isEmpty());
        assertEquals(0L, facetResult.getTotalElements());
        verifyNoInteractions(solrTemplate);

        // Contrôle positif : avec un critère valide après nettoyage, SolrTemplate est bien sollicité
        when(solrTemplate.queryForPage(eq("periscope-v2"), any(), eq(NoticeSolr.class)))
                .thenReturn(new SolrResultPage<>(Collections.emptyList()));
        when(solrTemplate.queryForFacetPage(eq("periscope-v2"), any(), eq(NoticeSolr.class)))
                .thenReturn(new SolrResultPage<>(Collections.emptyList()));

        CriterionTitleWords validTitle = new CriterionTitleWords(Collections.singletonList("  monde  "), Collections.singletonList(LogicalOperator.AND));
        repository.findNoticesByCriteria(Collections.singletonList(validTitle), Sort.unsorted(), PageRequest.of(0, 10));
        repository.findNoticesWithFacetQuery(
                Collections.singletonList(validTitle),
                Collections.singletonList(emptyEditor),
                Collections.singletonList("DOCUMENT_TYPE"),
                Collections.emptyList(),
                Sort.unsorted(),
                PageRequest.of(0, 10)
        );

        verify(solrTemplate, times(1)).queryForPage(eq("periscope-v2"), any(), eq(NoticeSolr.class));
        verify(solrTemplate, times(1)).queryForFacetPage(eq("periscope-v2"), any(), eq(NoticeSolr.class));
    }
}
