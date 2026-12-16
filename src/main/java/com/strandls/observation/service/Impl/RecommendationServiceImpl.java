/**
 * 
 */
package com.strandls.observation.service.Impl;

import java.util.ArrayList;
import java.util.Collections;
import java.util.Date;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Map.Entry;
import java.util.Objects;
import java.util.Set;
import java.util.stream.Collectors;

import org.hibernate.Session;
import org.hibernate.SessionFactory;
import org.pac4j.core.profile.CommonProfile;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import com.fasterxml.jackson.databind.ObjectMapper;
import com.strandls.activity.pojo.RecoVoteActivity;
import com.strandls.esmodule.controllers.EsServicesApi;
import com.strandls.esmodule.pojo.TaxonomyBulkUpdateData;
import com.strandls.esmodule.pojo.TaxonomyBulkUpdateRequest;
import com.strandls.esmodule.pojo.TaxonomyUpdateData;
import com.strandls.observation.dao.ObservationDAO;
import com.strandls.observation.dao.RecommendationDao;
import com.strandls.observation.dao.RecommendationVoteDao;
import com.strandls.observation.pojo.AllRecoSugguestions;
import com.strandls.observation.pojo.Observation;
import com.strandls.observation.pojo.ObservationUserPermission;
import com.strandls.observation.pojo.RecoCreate;
import com.strandls.observation.pojo.RecoIbp;
import com.strandls.observation.pojo.RecoNameAndVotes;
import com.strandls.observation.pojo.RecoSet;
import com.strandls.observation.pojo.RecoShow;
import com.strandls.observation.pojo.Recommendation;
import com.strandls.observation.pojo.RecommendationVote;
import com.strandls.observation.pojo.UniqueRecoVote;
import com.strandls.observation.pojo.UniqueSpeciesInfo;
import com.strandls.observation.service.ObservationService;
import com.strandls.observation.service.RecommendationService;
import com.strandls.observation.util.ObservationInputException;
import com.strandls.observation.util.PropertyFileUtil;
import com.strandls.observation.util.TokenGenerator;
import com.strandls.taxonomy.controllers.TaxonomyServicesApi;
import com.strandls.taxonomy.controllers.TaxonomyTreeServicesApi;
import com.strandls.taxonomy.pojo.BreadCrumb;
import com.strandls.taxonomy.pojo.TaxonomyDefinition;
import com.strandls.user.ApiException;
import com.strandls.user.controller.UserServiceApi;
import com.strandls.user.pojo.UserIbp;
import com.strandls.utility.controller.UtilityServiceApi;
import com.strandls.utility.pojo.ParsedName;

import jakarta.inject.Inject;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.ws.rs.core.HttpHeaders;

/**
 * @author Abhishek Rudra
 *
 */
public class RecommendationServiceImpl implements RecommendationService {

	private final Logger logger = LoggerFactory.getLogger(RecommendationServiceImpl.class);

	@Inject
	private ObjectMapper objectMapper;

	@Inject
	private ObservationService observaitonService;

	@Inject
	private LogActivities logActivities;

	@Inject
	private ObservationDAO observationDao;

	@Inject
	private RecommendationVoteDao recoVoteDao;

	@Inject
	private RecommendationDao recoDao;

	@Inject
	private SessionFactory sessionFactory;

	@Inject
	private TaxonomyServicesApi taxonomyService;

	@Inject
	private TaxonomyTreeServicesApi taxonomyTreeService;

	@Inject
	private UtilityServiceApi utilityService;

	@Inject
	private UserServiceApi userService;

	@Inject
	private EsServicesApi esServicesApi;

	private Long defaultLanguageId = Long
			.parseLong(PropertyFileUtil.fetchProperty("config.properties", "defaultLanguageId"));

	@Override
	public RecoIbp fetchRecoVote(Long id) {

		String givenName = "";
		String scientificName = "";
		Long speciesId = null;
		RecoIbp ibpData = null;
		RecommendationVote recoVote = recoVoteDao.findById(id);

		if (recoVote == null)
			return null;
		if (recoVote.getGivenSciName() != null)
			givenName = givenName + " " + recoVote.getGivenSciName();
		if (recoVote.getGivenCommonName() != null)
			givenName = givenName + " " + recoVote.getGivenCommonName();

		Recommendation reco = recoDao.findById(recoVote.getRecommendationId());

		try {
			scientificName = scientificName + reco.getName();
			if (recoVote.getCommonNameRecoId() != null && recoVote.getGivenCommonName() != null) {
				Recommendation recoCommon = recoDao.findById(recoVote.getCommonNameRecoId());
				scientificName = scientificName + " " + recoCommon.getName();
			}

			UserIbp user = userService.getUserIbp(recoVote.getAuthorId().toString());

			ibpData = new RecoIbp(givenName, scientificName, null, speciesId, null, null, null, user, null, null);

		} catch (Exception e) {
			logger.error(e.getMessage());
		}

		return ibpData;
	}

	@Override
	public RecoIbp fetchByRecoId(Long recoId) {

		try {
			Recommendation reco = recoDao.findById(recoId);
			Long speciesId = null;
			String scientificName = "";
			Long taxonId = null;
			if (reco.getTaxonConceptId() != null) {

				TaxonomyDefinition taxonomyDefinition = taxonomyService
						.getTaxonomyConceptName(reco.getTaxonConceptId().toString());
				taxonId = reco.getTaxonConceptId();
				scientificName = (taxonomyDefinition.getItalicisedForm() != null
						&& !taxonomyDefinition.getItalicisedForm().isEmpty()) ? taxonomyDefinition.getItalicisedForm()
								: taxonomyDefinition.getNormalizedForm();

			} else {
				scientificName = reco.getName();
			}

			RecoIbp recoIbp = new RecoIbp(null, scientificName, taxonId, speciesId, null, null, null, null, null,
					null);
			return recoIbp;

		} catch (Exception e) {
			logger.error(e.getMessage());
		}

		return null;
	}

	/**
	 * Collects every recommendationId/commonNameRecoId referenced by the given
	 * votes (plus optionally one extra id, e.g. the top-voted recoId) and fetches
	 * all of them in a single batched query instead of one query per vote.
	 */
	private Map<Long, Recommendation> batchFetchRecommendations(List<RecommendationVote> votes, Long extraRecoId) {
		Session session = sessionFactory.openSession();
		try {
			return batchFetchRecommendations(session, votes, extraRecoId);
		} finally {
			session.close();
		}
	}

	/**
	 * Same as {@link #batchFetchRecommendations(List, Long)} but runs on a
	 * caller-provided session, so it can be combined with other queries on a single
	 * pooled connection instead of each opening its own.
	 */
	private Map<Long, Recommendation> batchFetchRecommendations(Session session, List<RecommendationVote> votes,
			Long extraRecoId) {
		Set<Long> ids = new HashSet<Long>();
		if (extraRecoId != null)
			ids.add(extraRecoId);
		for (RecommendationVote vote : votes) {
			if (vote.getRecommendationId() != null)
				ids.add(vote.getRecommendationId());
			if (vote.getCommonNameRecoId() != null)
				ids.add(vote.getCommonNameRecoId());
		}
		Map<Long, Recommendation> recoMap = new HashMap<Long, Recommendation>();
		if (ids.isEmpty())
			return recoMap;
		List<Recommendation> recoList = recoDao.findByIdList(session, new ArrayList<Long>(ids));
		if (recoList != null) {
			for (Recommendation reco : recoList) {
				recoMap.put(reco.getId(), reco);
			}
		}
		return recoMap;
	}

	/**
	 * Builds the RecoIbp for a single recoId given the observation's full vote list
	 * and a pre-fetched Recommendation lookup map, instead of querying
	 * recommendation_vote/recommendation again.
	 */
	private RecoIbp buildRecoIbp(Long recoId, List<RecommendationVote> allVotesOnObservation,
			Map<Long, Recommendation> recoCache) throws com.strandls.taxonomy.ApiException {

		Long speciesId = null;
		String commonName = "";
		String scientificName = "";
		Long taxonId = null;
		List<BreadCrumb> breadCrumb = null;
		String status = null;

		List<RecommendationVote> recoVotes = new ArrayList<RecommendationVote>();
		for (RecommendationVote vote : allVotesOnObservation) {
			if (recoId.equals(vote.getRecommendationId()))
				recoVotes.add(vote);
		}
		Integer recoVoteCount = allVotesOnObservation.size();
		Recommendation reco = recoCache.get(recoId);
		if (reco == null) {
			logger.error("buildRecoIbp: recommendation id={} missing from batch-fetched cache", recoId);
		} else if (reco.getTaxonConceptId() != null) {

			TaxonomyDefinition taxonomyDefinition = taxonomyService
					.getTaxonomyConceptName(reco.getTaxonConceptId().toString());
			taxonId = reco.getTaxonConceptId();
			breadCrumb = taxonomyTreeService.getTaxonomyBreadCrumb(reco.getTaxonConceptId().toString());
			scientificName = (taxonomyDefinition.getItalicisedForm() != null
					&& !taxonomyDefinition.getItalicisedForm().isEmpty()) ? taxonomyDefinition.getItalicisedForm()
							: taxonomyDefinition.getNormalizedForm();
			status = taxonomyDefinition.getStatus();

		} else {
			scientificName = reco.getName();
		}

		for (RecommendationVote recoVote : recoVotes) {
			if (recoVote.getCommonNameRecoId() != null) {
				Recommendation commonReco = recoCache.get(recoVote.getCommonNameRecoId());
				if (commonReco != null) {
					String tempName = commonReco.getName();
					if (!commonName.contains(tempName))
						commonName = commonName + tempName + "||";
				}
			}
		}
		if (!(commonName.isEmpty()))
			commonName = commonName.substring(0, commonName.length() - 2);

		return new RecoIbp(commonName, scientificName, taxonId, speciesId, breadCrumb, recoVoteCount, status, null,
				null, null);
	}

	/**
	 * Builds the per-vote RecoIbp list given a pre-fetched Recommendation lookup
	 * map, instead of querying recommendation once per vote.
	 */
	private List<RecoIbp> buildAllRecoVotes(List<RecommendationVote> allVotesOnObservation,
			Map<Long, Recommendation> recoCache) throws ApiException, com.strandls.taxonomy.ApiException {
		List<RecoIbp> allRecoVotes = new ArrayList<RecoIbp>();
		for (RecommendationVote recoVote : allVotesOnObservation) {
			Long speciesId = null;
			String scientificName = "";
			String commonName = "";
			Long taxon = null;
			UserIbp user = userService.getUserIbp(recoVote.getAuthorId().toString());
			Recommendation reco = recoCache.get(recoVote.getRecommendationId());
			if (reco == null) {
				logger.error("buildAllRecoVotes: recommendation id={} missing from batch-fetched cache",
						recoVote.getRecommendationId());
			} else if (reco.getTaxonConceptId() != null) {
				taxon = reco.getTaxonConceptId();
				TaxonomyDefinition taxonomyDefinition = taxonomyService
						.getTaxonomyConceptName(reco.getTaxonConceptId().toString());
				scientificName = (taxonomyDefinition.getItalicisedForm() != null
						&& !taxonomyDefinition.getItalicisedForm().isEmpty()) ? taxonomyDefinition.getItalicisedForm()
								: taxonomyDefinition.getNormalizedForm();

			} else {
				scientificName = reco.getName();
			}

			if (recoVote.getCommonNameRecoId() != null) {
				Recommendation commonNameReco = recoCache.get(recoVote.getCommonNameRecoId());
				if (commonNameReco != null) {
					commonName = commonNameReco.getName();
				}
			}

			allRecoVotes
					.add(new RecoIbp(commonName, scientificName, taxon, speciesId, null, null, null, user, null, null));
		}
		return allRecoVotes;
	}

	@Override
	public RecoIbp fetchRecoName(Long obvId, Long recoId) {
		try {
			List<RecommendationVote> allVotes = recoVoteDao.findRecoVoteOnObservation(obvId);
			Map<Long, Recommendation> recoCache = batchFetchRecommendations(allVotes, recoId);
			return buildRecoIbp(recoId, allVotes, recoCache);

		} catch (Exception e) {
			logger.error(e.getMessage());
		}

		return null;
	}

	@Override
	public RecoNameAndVotes fetchRecoNameAndAllVotes(Long obvId, Long recoId) {
		Session session = sessionFactory.openSession();
		try {
			List<RecommendationVote> allVotes = recoVoteDao.findRecoVoteOnObservation(session, obvId);
			Map<Long, Recommendation> recoCache = batchFetchRecommendations(session, allVotes, recoId);
			RecoIbp reco = buildRecoIbp(recoId, allVotes, recoCache);
			List<RecoIbp> allRecoVotes = buildAllRecoVotes(allVotes, recoCache);
			return new RecoNameAndVotes(reco, allRecoVotes);

		} catch (Exception e) {
			logger.error(e.getMessage());
		} finally {
			session.close();
		}

		return null;
	}

	@Override
	public Long createRecoVote(HttpServletRequest request, Long userId, Long observationId, Long taxonid,
			RecoCreate recoCreate, Boolean createObservation) {
		RecommendationVote previousVote = recoVoteDao.findRecoVoteIdByRecoId(observationId, userId, null, null);
		if (previousVote != null) {
			recoVoteDao.delete(previousVote);
		}

		RecommendationVote recoVote = null;
		if (recoCreate.getScientificNameId() != null) {
			recoVote = new RecommendationVote(null, userId, observationId, recoCreate.getScientificNameId(), new Date(),
					recoCreate.getCommonNameId(), recoCreate.getCommonName(), recoCreate.getScientificName(),
					recoCreate.getFlag(), recoCreate.getSource());
		} else {
			recoVote = new RecommendationVote(null, userId, observationId, recoCreate.getCommonNameId(), new Date(),
					recoCreate.getCommonNameId(), recoCreate.getCommonName(), null, recoCreate.getFlag(),
					recoCreate.getSource());
		}
		recoVote = recoVoteDao.save(recoVote);
		Long maxRecoVote = maxRecoVote(observationId);

		String description = "";
		RecoVoteActivity rvActivity = new RecoVoteActivity();
		try {
			if (taxonid != null) {
				TaxonomyDefinition taxonomyDef = taxonomyService.getTaxonomyConceptName(taxonid.toString());
				rvActivity.setScientificName(
						(taxonomyDef.getItalicisedForm() != null && !taxonomyDef.getItalicisedForm().isEmpty())
								? taxonomyDef.getItalicisedForm()
								: taxonomyDef.getNormalizedForm());

			}
			if (recoCreate.getCommonName() != null && recoCreate.getCommonName().trim().length() > 0)
				rvActivity.setCommonName(recoCreate.getCommonName());
			if (recoCreate.getScientificName() != null && recoCreate.getScientificName().trim().length() > 0)
				rvActivity.setGivenName(recoCreate.getScientificName());

			rvActivity.setSource(recoCreate.getSource());

			description = objectMapper.writeValueAsString(rvActivity);

		} catch (Exception e) {
			logger.error(e.getMessage());
		}
		Observation observation = observationDao.findById(observationId);
		observation.setLastRevised(new Date());
		observationDao.update(observation);
		TokenGenerator tokenGenerator = new TokenGenerator();
		try {
			String userAuthToken = tokenGenerator.generate(userService.getUser(userId.toString()));
			if (createObservation) {
				logActivities.LogActivity(userAuthToken, description, observationId, observationId, "observation",
						recoVote.getId(), "Suggested species name", null);
			} else {
				maxRecoVote = observaitonService.updateMaxVotedReco(observationId, maxRecoVote);
//				Bg process for userGroup filter rule
				logActivities.LogActivity(userAuthToken, description, observationId, observationId, "observation",
						recoVote.getId(), "Suggested species name", observaitonService.generateMailData(observationId));
				observaitonService.bgfilterRule(request, observationId);

			}
		} catch (ApiException e) {
			logger.error(e.getMessage());
		}
		return maxRecoVote;

	}

	private Long maxRecoVote(Long observationId) {
		List<RecommendationVote> recoVoteList = recoVoteDao.findRecoVoteOnObservation(observationId);
		if (!(recoVoteList.isEmpty())) {
			Map<Long, UniqueRecoVote> resultMap = prepareUniqueRecord(recoVoteList);
			UniqueRecoVote maxRecoVote = null;
			for (Entry<Long, UniqueRecoVote> entry : resultMap.entrySet()) {
				int value = entry.getValue().compareTo(maxRecoVote);
				if (value > 0) {
					maxRecoVote = entry.getValue();
				}
			}
			if (maxRecoVote != null)
				return maxRecoVote.getRecoId();
		}
		return null;

	}

	private Map<Long, UniqueRecoVote> prepareUniqueRecord(List<RecommendationVote> recoVotes) {
		Map<Long, UniqueRecoVote> uniqueRecoVotes = new HashMap<Long, UniqueRecoVote>();

		for (RecommendationVote recommendationVote : recoVotes) {
			Long recoId = recommendationVote.getRecommendationId();
			Recommendation reco = recoDao.findById(recoId);

			UniqueRecoVote uniqueRecoVote = mapToUniqueRecoVote(recommendationVote, reco);
			if (uniqueRecoVotes.containsKey(recoId)) {
				UniqueRecoVote originalRecoVote = uniqueRecoVotes.get(recoId);
				originalRecoVote = updateToUniqueRecoVote(originalRecoVote, uniqueRecoVote);
			} else {
				uniqueRecoVotes.put(recoId, uniqueRecoVote);
			}
		}
		return uniqueRecoVotes;
	}

	/**
	 * @param originalRecoVote
	 * @param uniqueRecoVote
	 * @return
	 */
	private UniqueRecoVote updateToUniqueRecoVote(UniqueRecoVote originalRecoVote, UniqueRecoVote uniqueRecoVote) {
		if (uniqueRecoVote.getIsCommonName())
			originalRecoVote.setIsCommonName(true);
		if (uniqueRecoVote.getIsScientificName())
			originalRecoVote.setIsScientificName(true);
		if (uniqueRecoVote.getIsTaxon())
			originalRecoVote.setIsTaxon(true);
		if (uniqueRecoVote.getLastestDate().getTime() > originalRecoVote.getLastestDate().getTime())
			originalRecoVote.setLastestDate(uniqueRecoVote.getLastestDate());
		if (uniqueRecoVote.getIsAccepted())
			originalRecoVote.setIsAccepted(true);
		originalRecoVote.setVoteCount(originalRecoVote.getVoteCount() + 1);
		return originalRecoVote;
	}

	/**
	 * @param recommendationVote
	 * @return
	 */
	private UniqueRecoVote mapToUniqueRecoVote(RecommendationVote recommendationVote, Recommendation reco) {

		UniqueRecoVote uniqueRecoVote = new UniqueRecoVote();
		Long recoId = recommendationVote.getRecommendationId();
		Long cnId = recommendationVote.getCommonNameRecoId();
		if (cnId == null) {
			uniqueRecoVote.setIsScientificName(true);
			uniqueRecoVote.setIsCommonName(false);
		} else if (recoId.equals(cnId)) {
			uniqueRecoVote.setIsScientificName(false);
			uniqueRecoVote.setIsCommonName(true);
		} else {
			uniqueRecoVote.setIsScientificName(true);
			uniqueRecoVote.setIsCommonName(true);
		}
		if (reco.getTaxonConceptId() != null)
			uniqueRecoVote.setIsTaxon(true);
		else
			uniqueRecoVote.setIsTaxon(false);
		uniqueRecoVote.setIsAccepted(reco.isAcceptedName());
		uniqueRecoVote.setVoteCount(1);
		uniqueRecoVote.setLastestDate(recommendationVote.getVotedOn());
		uniqueRecoVote.setRecoId(recoId);

		return uniqueRecoVote;
	}

	@Override
	public Long fetchTaxonId(Long maxRecoVoteId) {
		Recommendation reco = recoDao.findById(maxRecoVoteId);
		if (reco.getTaxonConceptId() != null)
			return reco.getTaxonConceptId();
		return null;
	}

	@Override
	public Recommendation createRecommendation(String name, Long taxonId, String canonicalName, Boolean isScientific,
			Long languageId, Long accepedNameId) {
		Recommendation reco = new Recommendation(null, new Date(), name, taxonId, isScientific,
				languageId != null ? languageId : defaultLanguageId, name.toLowerCase(), null, false, accepedNameId,
				canonicalName);

		Recommendation result = recoDao.save(reco);
		return result;
	}

	@Override
	public List<Long> updateCanonicalName() {
		List<Recommendation> recoList = recoDao.findAllScientificName();
		int counter = 0;
		List<Long> errorList = new ArrayList<Long>();
		for (Recommendation recommendation : recoList) {

			try {
				System.out.println("RECO ID : " + recommendation.getId());
				ParsedName parsedName = utilityService.getNameParsed(recommendation.getName());
				if (parsedName == null)
					errorList.add(recommendation.getId());
				else {
					recommendation.setCanonicalName(parsedName.getCanonical().getSimple());
					recoDao.update(recommendation);
					counter++;
					System.out.println("COUNTER :" + counter);
				}

			} catch (Exception e) {
				logger.error(e.getMessage());
			}

		}

		if (counter == recoList.size())
			System.out.println("ALL Reco updated");
		return errorList;

	}

	@Override
	public RecoShow removeRecoVote(HttpServletRequest request, Long observationId, Long userId, RecoSet recoSet) {

		Observation observation = observationDao.findById(observationId);
		if (!(observation.getIsLocked())) {

			RecommendationVote recoVote = recoVoteDao.findRecoVoteIdByRecoId(observationId, userId, null, null);
			if (recoVote != null) {
				recoVoteDao.delete(recoVote);
			}
			Long maxRecoVote = maxRecoVote(observationId);
			RecoShow result = new RecoShow();
			Long newMaxRecoVote = observaitonService.updateMaxVotedReco(observationId, maxRecoVote);
			if (maxRecoVote != null) {
				result = fetchCurrentRecoState(observationId, newMaxRecoVote);
			}
			String description = "";

			try {
				RecoVoteActivity rvActivity = new RecoVoteActivity();

				if (recoSet.getTaxonId() != null) {
					TaxonomyDefinition taxonomyDef = taxonomyService
							.getTaxonomyConceptName(recoSet.getTaxonId().toString());
					rvActivity.setScientificName(
							(taxonomyDef.getItalicisedForm() != null && !taxonomyDef.getItalicisedForm().isEmpty())
									? taxonomyDef.getItalicisedForm()
									: taxonomyDef.getNormalizedForm());

				}
				if (recoSet.getCommonName().trim().length() > 0)
					rvActivity.setCommonName(recoSet.getCommonName());
				if (recoSet.getScientificName().trim().length() > 0)
					rvActivity.setGivenName(recoSet.getScientificName());

				description = objectMapper.writeValueAsString(rvActivity);
//				Bg process for userGroup filter rule

				logActivities.LogActivity(request.getHeader(HttpHeaders.AUTHORIZATION), description, observationId,
						observationId, "observation", observationId, "Suggestion removed",
						observaitonService.generateMailData(observationId));

				observaitonService.bgfilterRule(request, observationId);

			} catch (Exception e) {
				logger.error(e.getMessage());
			}

			return result;

		} else {
			try {
				throw new ObservationInputException("Observaiton Is locked");
			} catch (ObservationInputException e) {
				logger.error(e.getMessage());
			}
		}

		return null;

	}

	@Override
	public RecoShow agreeRecoVote(HttpServletRequest request, Long observationId, Long userId, RecoSet recoSet) {

		Observation observation = observationDao.findById(observationId);
		if (!(observation.getIsLocked())) {

			observation.setLastRevised(new Date());
			observationDao.update(observation);

			Recommendation scientificNameReco = new Recommendation();
			List<Recommendation> scientificNameRecoList = new ArrayList<Recommendation>();
			List<Recommendation> commonNameRecoList = new ArrayList<Recommendation>();
			if (recoSet.getTaxonId() != null) {
				scientificNameReco = recoDao.findRecoByTaxonId(recoSet.getTaxonId(), true);
				scientificNameRecoList.add(scientificNameReco);
			}

			if (recoSet.getScientificName() != null && recoSet.getScientificName().trim().length() != 0
					&& scientificNameReco.getId() == null)
				scientificNameRecoList = recoDao.findByRecoName(recoSet.getScientificName(), true);
			if (recoSet.getCommonName() != null && recoSet.getCommonName().trim().length() != 0)
				commonNameRecoList = recoDao.findByRecoName(recoSet.getCommonName(), false);

			List<RecommendationVote> recoVoteList = recoVoteDao.findRecoVoteOnObservation(observationId);
			List<RecommendationVote> filteredList = new ArrayList<RecommendationVote>();
			for (RecommendationVote recoVote : recoVoteList) {
				if (scientificNameRecoList.isEmpty()) {
					for (Recommendation reco : commonNameRecoList) {
						if (recoVote.getRecommendationId().equals(reco.getId())) {
							filteredList.add(recoVote);
						}
					}
				} else {
					for (Recommendation reco : scientificNameRecoList) {
						if (recoVote.getRecommendationId().equals(reco.getId())) {
							filteredList.add(recoVote);
						}
					}
				}

			}
			RecommendationVote recoVote = new RecommendationVote();
			if (filteredList.size() == 1) {
				recoVote = filteredList.get(0);
			} else {
				List<RecommendationVote> finalFilteredList = new ArrayList<RecommendationVote>();
				for (RecommendationVote rVote : filteredList) {
					for (Recommendation reco : commonNameRecoList) {
						if (rVote.getCommonNameRecoId() != null && rVote.getCommonNameRecoId().equals(reco.getId()))
							finalFilteredList.add(rVote);
					}
				}
				if (finalFilteredList.isEmpty())
					recoVote = filteredList.get(0);
				else
					recoVote = finalFilteredList.get(0);
			}

			if (recoVote != null) {
				RecommendationVote previousVote = recoVoteDao.findRecoVoteIdByRecoId(observationId, userId, null, null);

				if (previousVote == null
						|| !(previousVote.getRecommendationId().equals(recoVote.getRecommendationId()))) {
					if (previousVote != null)
						recoVoteDao.delete(previousVote);

					recoVote.setId(null);
					recoVote.setAuthorId(userId);
					recoVote = recoVoteDao.save(recoVote);
					String description = "";
					try {
						RecoVoteActivity rvActivity = new RecoVoteActivity();

						if (recoSet.getTaxonId() != null) {
							TaxonomyDefinition taxonomyDef = taxonomyService
									.getTaxonomyConceptName(recoSet.getTaxonId().toString());
							rvActivity.setScientificName((taxonomyDef.getItalicisedForm() != null
									&& !taxonomyDef.getItalicisedForm().isEmpty()) ? taxonomyDef.getItalicisedForm()
											: taxonomyDef.getNormalizedForm());

						}
						if (recoSet.getCommonName() != null && recoSet.getCommonName().trim().length() > 0)
							rvActivity.setCommonName(recoSet.getCommonName());
						if (recoSet.getScientificName() != null && recoSet.getScientificName().trim().length() > 0)
							rvActivity.setGivenName(recoSet.getScientificName());

						description = objectMapper.writeValueAsString(rvActivity);
					} catch (Exception e) {
						logger.error(e.getMessage());
					}

					logActivities.LogActivity(request.getHeader(HttpHeaders.AUTHORIZATION), description, observationId,
							observationId, "observation", recoVote.getId(), "Agreed on species name",
							observaitonService.generateMailData(observationId));

				}

			}
			Long maxRecoVote = maxRecoVote(observationId);
			Long newMaxRecoVote = observaitonService.updateMaxVotedReco(observationId, maxRecoVote);
//			Bg process for userGroup filter rule
			observaitonService.bgfilterRule(request, observationId);
			RecoShow result = fetchCurrentRecoState(observationId, newMaxRecoVote);

			return result;

		}
		return null;

	}

	@Override
	public RecoShow validateReco(HttpServletRequest request, CommonProfile profile, Long observationId, Long userId,
			RecoSet recoSet) {

		try {

			Observation observation = observationDao.findById(observationId);
			if (observation.getIsLocked())
				return null;

			ObservationUserPermission permission = observaitonService.getUserPermissions(
					request.getHeader(HttpHeaders.AUTHORIZATION), profile, observationId.toString(), userId,
					recoSet.getTaxonId().toString());
			List<Long> permissionList = new ArrayList<Long>();
			if (permission.getValidatePermissionTaxon() != null)
				permissionList = permission.getValidatePermissionTaxon();

			if (permissionList.contains(recoSet.getTaxonId())) {

				agreeRecoVote(request, observationId, userId, recoSet);
				Recommendation scientificNameReco = new Recommendation();
				List<Recommendation> scientificNameRecoList = new ArrayList<Recommendation>();
				List<Recommendation> commonNameRecoList = new ArrayList<Recommendation>();

				if (recoSet.getTaxonId() != null) {
					scientificNameReco = recoDao.findRecoByTaxonId(recoSet.getTaxonId(), true);
					scientificNameRecoList.add(scientificNameReco);
				}

				if (recoSet.getScientificName() != null && recoSet.getScientificName().trim().length() != 0
						&& scientificNameReco.getId() == null)
					scientificNameRecoList = recoDao.findByRecoName(recoSet.getScientificName(), true);
				if (recoSet.getCommonName() != null && recoSet.getCommonName().trim().length() != 0)
					commonNameRecoList = recoDao.findByRecoName(recoSet.getCommonName(), false);

				List<RecommendationVote> recoVoteList = recoVoteDao.findRecoVoteOnObservation(observationId);
				List<RecommendationVote> filteredList = new ArrayList<RecommendationVote>();
				for (RecommendationVote recoVote : recoVoteList) {
					if (scientificNameRecoList.isEmpty()) {
						for (Recommendation reco : commonNameRecoList) {
							if (recoVote.getRecommendationId().equals(reco.getId())) {
								filteredList.add(recoVote);
							}
						}
					} else {
						for (Recommendation reco : scientificNameRecoList) {
							if (recoVote.getRecommendationId().equals(reco.getId())) {
								filteredList.add(recoVote);
							}
						}
					}
				}
				RecommendationVote recoVote = new RecommendationVote();
				if (filteredList.size() == 1) {
					recoVote = filteredList.get(0);
				} else {
					List<RecommendationVote> finalFilteredList = new ArrayList<RecommendationVote>();
					for (RecommendationVote rVote : filteredList) {
						for (Recommendation reco : commonNameRecoList) {
							if (rVote.getCommonNameRecoId() != null && rVote.getCommonNameRecoId().equals(reco.getId()))
								finalFilteredList.add(rVote);
						}
					}
					if (finalFilteredList.isEmpty())
						recoVote = filteredList.get(0);
					else
						recoVote = finalFilteredList.get(0);
				}
				Long maxVotedReco = recoVote.getRecommendationId();
				observation.setIsLocked(true);
				observation.setMaxVotedRecoId(maxVotedReco);
				observation.setLastRevised(new Date());
				observation.setNoOfIdentifications(recoVoteDao.findRecoVoteCount(observationId));
				observationDao.update(observation);
				RecoShow result = fetchCurrentRecoState(observationId, maxVotedReco);

				String description = "";

				RecoVoteActivity rvActivity = new RecoVoteActivity();

				if (recoSet.getTaxonId() != null) {
					TaxonomyDefinition taxonomyDef = taxonomyService
							.getTaxonomyConceptName(recoSet.getTaxonId().toString());
					rvActivity.setScientificName(
							(taxonomyDef.getItalicisedForm() != null && !taxonomyDef.getItalicisedForm().isEmpty())
									? taxonomyDef.getItalicisedForm()
									: taxonomyDef.getNormalizedForm());

				}
				if (recoSet.getCommonName() != null && recoSet.getCommonName().trim().length() > 0)
					rvActivity.setCommonName(recoSet.getCommonName());
				if (recoSet.getScientificName() != null && recoSet.getScientificName().trim().length() > 0)
					rvActivity.setGivenName(recoSet.getScientificName());

				description = objectMapper.writeValueAsString(rvActivity);
//				Bg process for userGroup filter rule

				logActivities.LogActivity(request.getHeader(HttpHeaders.AUTHORIZATION), description, observationId,
						observationId, "observation", recoVote.getId(), "obv locked",
						observaitonService.generateMailData(observationId));
				observaitonService.bgfilterRule(request, observationId);

				observaitonService.produceToRabbitMQ(observationId.toString(), "obv locked");

				return result;
			}

		} catch (Exception e) {
			logger.error(e.getMessage());
		}

		return null;
	}

	@Override
	public RecoShow unlockReco(HttpServletRequest request, CommonProfile profile, Long observationId, Long userId,
			RecoSet recoSet) {
		try {
			Observation observation = observationDao.findById(observationId);
			if (observation.getIsLocked()) {

				ObservationUserPermission permission = observaitonService.getUserPermissions(
						request.getHeader(HttpHeaders.AUTHORIZATION), profile, observationId.toString(), userId,
						recoSet.getTaxonId().toString());
				List<Long> permissionList = new ArrayList<Long>();
				if (permission.getValidatePermissionTaxon() != null)
					permissionList = permission.getValidatePermissionTaxon();

				if (permissionList.contains(recoSet.getTaxonId())) {

					Long maxVotedReco = maxRecoVote(observationId);
					observation.setIsLocked(false);
					observation.setMaxVotedRecoId(maxVotedReco);
					observation.setLastRevised(new Date());
					observation.setNoOfIdentifications(recoVoteDao.findRecoVoteCount(observationId));
					observationDao.update(observation);
					RecoShow result = fetchCurrentRecoState(observationId, maxVotedReco);
					String description = "";

					RecoVoteActivity rvActivity = new RecoVoteActivity();

					if (recoSet.getTaxonId() != null) {
						TaxonomyDefinition taxonomyDef = taxonomyService
								.getTaxonomyConceptName(recoSet.getTaxonId().toString());
						rvActivity.setScientificName(
								(taxonomyDef.getItalicisedForm() != null && !taxonomyDef.getItalicisedForm().isEmpty())
										? taxonomyDef.getItalicisedForm()
										: taxonomyDef.getNormalizedForm());

					}
					if (recoSet.getCommonName().trim().length() > 0)
						rvActivity.setCommonName(recoSet.getCommonName());
					if (recoSet.getScientificName().trim().length() > 0)
						rvActivity.setGivenName(recoSet.getScientificName());

					description = objectMapper.writeValueAsString(rvActivity);

//					Bg process for userGroup filter rule

					logActivities.LogActivity(request.getHeader(HttpHeaders.AUTHORIZATION), description, observationId,
							observationId, "observation", observation.getMaxVotedRecoId(), "obv unlocked",
							observaitonService.generateMailData(observationId));
					observaitonService.bgfilterRule(request, observationId);

					return result;
				}
			}
			return null;
		} catch (Exception e) {
			logger.error(e.getMessage());
		}
		return null;

	}

	@Override
	public List<RecoIbp> allRecoVote(Long observationId) {
		try {
			List<RecommendationVote> allVotes = recoVoteDao.findRecoVoteOnObservation(observationId);
			Map<Long, Recommendation> recoCache = batchFetchRecommendations(allVotes, null);
			return buildAllRecoVotes(allVotes, recoCache);

		} catch (Exception e) {
			logger.error(e.getMessage());
		}

		return null;

	}

	@Override
	public RecoShow fetchCurrentRecoState(Long observationId, Long maxVotedReco) {

		RecoNameAndVotes recoNameAndVotes = fetchRecoNameAndAllVotes(observationId, maxVotedReco);
		List<AllRecoSugguestions> allReco = observaitonService
				.aggregateAllRecoSuggestions(recoNameAndVotes.getAllRecoVotes());
		Boolean isLocked = observationDao.findById(observationId).getIsLocked();
		RecoShow recoShow = new RecoShow(recoNameAndVotes.getReco(), allReco, isLocked);
		return recoShow;
	}

	@Override
	public void recoCountRecalculate() {
		Boolean hasNext = true;
		int startPoint = 0;
		int total = 0;
		int counter = 0;
		System.out.println("Processing started!!!!!!");
		while (hasNext) {
			System.out.println("START POINT = " + startPoint);
			System.out.println("TOTAL = " + total);
			List<Observation> observationBatch = observationDao.fetchInBatchRecoCalculate(startPoint);
			System.out.println("Observation Batch Size = " + observationBatch.size());
			total = total + observationBatch.size();
			startPoint = total + 1;

			for (Observation obv : observationBatch) {
				System.out.println("Observation Id: " + obv.getId());
				int recoCount = recoVoteDao.findRecoVoteCount(obv.getId());
				System.out.println("");

				System.out.println("Actully reco Count : " + recoCount);
				System.out.println("Previous reco Count : " + obv.getNoOfIdentifications());

				System.out.println("");
				if (recoCount != obv.getNoOfIdentifications() && recoCount != 0) {
					obv.setNoOfIdentifications(recoCount);
					observationDao.update(obv);
					counter++;
					System.out.println(" Updated Observaion id : " + obv.getId());
					System.out.println("");

				}
			}

			if (observationBatch.size() != 5000) {
				System.out.println("Observation Batch inside if = " + observationBatch.size());
				System.out.println("Total = " + total);
				hasNext = false;
			}
		}
		System.out.println("Total " + total + " observation Modified  =   " + counter + "!!!!!!!!!!!!!!!!");
		System.out.println("Process complted!!!!!!!!!!!!");

	}

	@Override
	public Map<Long, List<UniqueSpeciesInfo>> getIdentifiedObservationInfo(Long userId, Long sGroupId, Boolean hasMedia,
			Long offset) {
		try {
//			map of recoId to freq count
			Map<Long, Long> recoFreq = recoVoteDao.getUniqueRecoVoteByUser(userId, sGroupId, hasMedia, offset);

			List<UniqueSpeciesInfo> uniqueSpeciesList = new ArrayList<>();
			for (Entry<Long, Long> entrySet : recoFreq.entrySet()) {
				if (entrySet.getKey() != null) {
					Recommendation reco = recoDao.findById(entrySet.getKey());
					if (reco != null) {
						Long speciesId = null;
						uniqueSpeciesList.add(new UniqueSpeciesInfo(reco.getName(), entrySet.getKey(), speciesId,
								reco.getTaxonConceptId(), entrySet.getValue()));
					}
				}

			}
			Map<Long, List<UniqueSpeciesInfo>> result = new HashMap<Long, List<UniqueSpeciesInfo>>();
			result.put(recoFreq.get(null), uniqueSpeciesList);
			return result;

		} catch (Exception e) {
			logger.error(e.getMessage());
		}

		return null;
	}

	@Override
	public void recoCleanUp() {
		List<Recommendation> recoList = recoDao.findAll();
		Map<Long, List<Recommendation>> taxonRecoListMap = new HashMap<Long, List<Recommendation>>();
		List<Recommendation> duplicateRecoList = null;
//		grouping reco on basis of taxonId
		for (Recommendation reco : recoList) {
			if (reco.getTaxonConceptId() != null) {
				if (taxonRecoListMap.containsKey(reco.getTaxonConceptId())) {
					duplicateRecoList = taxonRecoListMap.get(reco.getTaxonConceptId());
					duplicateRecoList.add(reco);
					taxonRecoListMap.put(reco.getTaxonConceptId(), duplicateRecoList);
				} else {
					duplicateRecoList = new ArrayList<Recommendation>();
					duplicateRecoList.add(reco);
					taxonRecoListMap.put(reco.getTaxonConceptId(), duplicateRecoList);
				}
			}
		}
//		filtering out taxon having multiple reco
		for (Entry<Long, List<Recommendation>> entry : taxonRecoListMap.entrySet()) {
			if (entry.getValue().size() > 1) {
				Long latestRecoId = findLatestReco(entry.getValue());
				cleanRecoVote(latestRecoId, entry.getValue());
			}
		}

	}

//	find the latest reco Id
	private Long findLatestReco(List<Recommendation> recoList) {
		Long recoId = recoList.get(0).getId();
		Date recoDate = recoList.get(0).getLastModified();
		for (Recommendation reco : recoList) {
			if (reco.getLastModified().compareTo(recoDate) > 0) {
				recoId = reco.getId();
				recoDate = reco.getLastModified();
			}
		}

		return recoId;
	}

//	update recoVote recommendationId, update maxVotedReco and delete extra recoId
	private void cleanRecoVote(Long latestRecoId, List<Recommendation> recoList) {
		Set<Long> observationIdSet = new HashSet<Long>();
		List<Long> recoIdList = new ArrayList<Long>();
		for (Recommendation reco : recoList) {
			if (!reco.getId().equals(latestRecoId)) {
				recoIdList.add(reco.getId());
			}

		}

//		scientific name
		List<RecommendationVote> recoVoteList = recoVoteDao.findByRecoIdList(recoIdList);
		for (RecommendationVote recoVote : recoVoteList) {
			observationIdSet.add(recoVote.getObservationId());
			recoVote.setRecommendationId(latestRecoId);
			recoVoteDao.update(recoVote);
		}

//		common name
		List<RecommendationVote> recoCommonNameVoteList = recoVoteDao.findCommonNameMatchByRecoIdList(recoIdList);
		for (RecommendationVote recoVote : recoCommonNameVoteList) {
			observationIdSet.add(recoVote.getObservationId());
			recoVote.setCommonNameRecoId(null);
			recoVoteDao.update(recoVote);
		}

		for (Long obvId : observationIdSet) {
			Long maxRecoVote = maxRecoVote(obvId);
			observaitonService.updateMaxVotedReco(obvId, maxRecoVote);
		}

		for (Recommendation reco : recoList) {
			if (!reco.getId().equals(latestRecoId)) {
				recoDao.delete(reco);
			} else {
				if (!reco.getIsScientificName()) {
					reco.setIsScientificName(true);
					recoDao.update(reco);
				}

			}
		}
	}

	public void handleTaxonByName(TaxonomyUpdateData updateData) {
		if (updateData.getStatus() != null) {
			handleStatusUpdate(updateData);
		}

		List<Long> allTransferRecoIds = new ArrayList<>();

		if (updateData.getBulkIds() != null && updateData.getNewId() != null) {
			allTransferRecoIds.addAll(handleBulkMerge(updateData));
		}

		if (updateData.getTransferSynonymIds() != null) {
			allTransferRecoIds.addAll(handleTransferSynonyms(updateData));
		}

		if (!allTransferRecoIds.isEmpty()) {
			updateData.setTransferRecoIds(allTransferRecoIds);
		}

		if (updateData.getDeleteRecoIds() != null) {
			handleDelete(updateData);
		}

		if (!Objects.equals(updateData.getOldName(), updateData.getName())) {
			handleNameChange(updateData);
		}

		try {
			esServicesApi.updateObservation(updateData);
		} catch (com.strandls.esmodule.ApiException e) {
			logger.error("Exception in es update: {}", e.getMessage(), e);
		} catch (Exception e) {
			logger.error("Exception in async update: {}", e.getMessage(), e);
		}
	}

	public void handleBulkTaxonUpdate(TaxonomyBulkUpdateRequest updateData) {
		if (updateData == null || updateData.getUpdates() == null || updateData.getUpdates().isEmpty()) {
			logger.warn("Bulk taxonomy update received without any updates, skipping");
			return;
		}

		// Taxon ids (not recommendation ids): used to load the recommendations here and
		// by esmodule to select which observation documents to update
		Set<Long> taxonIds = new LinkedHashSet<>();
		if (updateData.getRecoIds() != null) {
			updateData.getRecoIds().stream().filter(Objects::nonNull).forEach(taxonIds::add);
		}
		for (TaxonomyBulkUpdateData update : updateData.getUpdates()) {
			if (update == null) {
				continue;
			}
			if (update.getTargetId() != null) {
				taxonIds.add(update.getTargetId());
			}
			if (update.getTransferSynonymIds() != null) {
				update.getTransferSynonymIds().stream().filter(Objects::nonNull).forEach(taxonIds::add);
			}
		}

		List<Recommendation> recos = taxonIds.isEmpty() ? Collections.emptyList()
				: recoDao.findByTaxonIds(new ArrayList<>(taxonIds));
		if (recos == null) {
			logger.error("Could not load recommendations for taxon ids {}, only the search index will be updated",
					taxonIds);
			recos = Collections.emptyList();
		}
		Map<Long, Recommendation> recoMapping = new HashMap<>();
		for (Recommendation reco : recos) {
			recoMapping.put(reco.getTaxonConceptId(), reco);
		}

		// Each update is followed by the entries for the synonyms it moves, so the
		// index applies them in the same order as the database
		List<TaxonomyBulkUpdateData> allUpdates = new ArrayList<>();
		for (TaxonomyBulkUpdateData update : updateData.getUpdates()) {
			if (update == null) {
				continue;
			}
			allUpdates.add(update);

			Recommendation reco = recoMapping.get(update.getTargetId());
			if (reco != null) {
				if (update.getName() != null) {
					reco.setName(update.getName());
					reco.setLowercaseName(update.getName().toLowerCase());
					reco.setCanonicalName(update.getCanonicalForm());

					reco = recoDao.update(reco);
					update.setScientificName(reco.getName());
				}
				if (update.getStatus() != null) {
					Long acceptedNameId = "ACCEPTED".equals(update.getStatus()) ? update.getTargetId()
							: update.getNewId();
					reco.setAcceptedNameId(acceptedNameId);

					reco = recoDao.update(reco);
				} else if (update.getNewId() != null) {
					reco.setAcceptedNameId(update.getNewId());

					reco = recoDao.update(reco);
				}
				update.setRecoId(reco.getId());
			}

			allUpdates.addAll(transferSynonyms(update, recoMapping));
		}

		updateData.setUpdates(allUpdates);
		updateData.setRecoIds(new ArrayList<>(taxonIds));

		try {
			esServicesApi.updateBulkObservation(updateData);
		} catch (com.strandls.esmodule.ApiException e) {
			logger.error("Exception in es update: {}", e.getMessage(), e);
		} catch (Exception e) {
			logger.error("Exception in async update: {}", e.getMessage(), e);
		}
	}

	/**
	 * Points the synonyms moved by this update to their new accepted name and
	 * returns one index update per moved synonym.
	 */
	private List<TaxonomyBulkUpdateData> transferSynonyms(TaxonomyBulkUpdateData update,
			Map<Long, Recommendation> recoMapping) {
		List<TaxonomyBulkUpdateData> synonymUpdates = new ArrayList<>();
		if (update.getTransferSynonymIds() == null || update.getNewId() == null) {
			return synonymUpdates;
		}

		for (Long synonymId : update.getTransferSynonymIds()) {
			Recommendation synonymReco = recoMapping.get(synonymId);
			if (synonymReco == null) {
				continue;
			}
			synonymReco.setAcceptedNameId(update.getNewId());
			synonymReco = recoDao.update(synonymReco);

			TaxonomyBulkUpdateData synonymUpdate = new TaxonomyBulkUpdateData();
			synonymUpdate.setTargetId(synonymId);
			synonymUpdate.setNewId(update.getNewId());
			synonymUpdate.setRecoId(synonymReco.getId());
			synonymUpdates.add(synonymUpdate);
		}
		return synonymUpdates;
	}

	private void handleStatusUpdate(TaxonomyUpdateData updateData) {
		Recommendation reco = recoDao.findRecoByTaxonId(updateData.getTargetId(), true);
		if (reco == null)
			return;

		Long acceptedNameId = "ACCEPTED".equals(updateData.getStatus()) ? updateData.getTargetId()
				: updateData.getNewId();
		reco.setAcceptedNameId(acceptedNameId);

		reco = recoDao.update(reco);
		updateData.setRecoId(reco.getId());
	}

	private List<Long> handleBulkMerge(TaxonomyUpdateData updateData) {
		List<Long> transferRecoIds = new ArrayList<>();

		List<Recommendation> recos = recoDao.findByTaxonIds(updateData.getBulkIds());
		for (Recommendation reco : recos) {
			reco.setTaxonConceptId(updateData.getNewId());
			reco.setAcceptedNameId(updateData.getNewId());
		}
		List<Recommendation> savedRecos = recoDao.updateAll(recos);
		for (Recommendation saved : savedRecos) {
			if (updateData.getNewId().equals(saved.getTaxonConceptId())
					&& updateData.getNewId().equals(saved.getAcceptedNameId())) {
				transferRecoIds.add(saved.getId());
			}
		}

		List<Recommendation> transferRecos = recoDao.findByAcceptedNameIds(updateData.getBulkIds());
		for (Recommendation reco : transferRecos) {
			reco.setAcceptedNameId(updateData.getNewId());
		}
		List<Recommendation> savedTransfers = recoDao.updateAll(transferRecos);
		for (Recommendation saved : savedTransfers) {
			if (updateData.getNewId().equals(saved.getAcceptedNameId())) {
				transferRecoIds.add(saved.getId());
			}
		}

		return transferRecoIds;
	}

	private List<Long> handleTransferSynonyms(TaxonomyUpdateData updateData) {
		List<Recommendation> recos = updateData.getTransferSynonymIds().stream()
				.map(id -> recoDao.findRecoByTaxonId(id, true)).filter(Objects::nonNull).collect(Collectors.toList());

		for (Recommendation reco : recos) {
			reco.setAcceptedNameId(updateData.getNewId());
		}

		List<Long> transferRecoIds = new ArrayList<>();
		List<Recommendation> saved = recoDao.updateAll(recos); // single round-trip
		for (Recommendation reco : saved) {
			if (updateData.getNewId().equals(reco.getAcceptedNameId())) {
				transferRecoIds.add(reco.getId());
			}
		}
		return transferRecoIds;
	}

	private void handleDelete(TaxonomyUpdateData updateData) {
		List<Recommendation> recos = updateData.getDeleteRecoIds().stream()
				.map(id -> recoDao.findRecoByTaxonId(id, true)).filter(Objects::nonNull).collect(Collectors.toList());

		for (Recommendation reco : recos) {
			reco.setTaxonConceptId(null);
			reco.setAcceptedNameId(null);
		}

		List<Recommendation> saved = recoDao.updateAll(recos);

		List<Long> successfulDeleteIds = saved.stream()
				.filter(r -> r.getTaxonConceptId() == null && r.getAcceptedNameId() == null).map(Recommendation::getId)
				.collect(Collectors.toList());

		updateData.setDeleteRecoIds(successfulDeleteIds);
	}

	private void handleNameChange(TaxonomyUpdateData updateData) {
		Recommendation reco = recoDao.findRecoByTaxonId(updateData.getTargetId(), true);
		if (reco == null)
			return;

		reco.setName(updateData.getName());
		reco.setLowercaseName(updateData.getName().toLowerCase());
		reco.setCanonicalName(updateData.getCanonicalForm());

		reco = recoDao.update(reco);
		updateData.setRecoId(reco.getId());
		updateData.setScientificName(reco.getName());
	}

}