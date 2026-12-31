/*
 * Copyright 2023 HM Revenue & Customs
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package uk.gov.hmrc.cgtpropertydisposalsfrontend.controllers.returns.supportingevidence

import cats.data.EitherT
import cats.instances.future.*
import cats.syntax.eq.*
import com.google.inject.{Inject, Singleton}
import play.api.Configuration
import play.api.data.Form
import play.api.data.Forms.{mapping, of}
import play.api.http.Writeable
import play.api.mvc.*
import uk.gov.hmrc.cgtpropertydisposalsfrontend.config.ErrorHandler
import uk.gov.hmrc.cgtpropertydisposalsfrontend.controllers
import uk.gov.hmrc.cgtpropertydisposalsfrontend.controllers.SessionUpdates
import uk.gov.hmrc.cgtpropertydisposalsfrontend.controllers.actions.{AuthenticatedAction, RequestWithSessionData, SessionDataAction, WithAuthAndSessionDataAction}
import uk.gov.hmrc.cgtpropertydisposalsfrontend.controllers.returns.StartingToAmendToFillingOutReturnBehaviour
import uk.gov.hmrc.cgtpropertydisposalsfrontend.controllers.returns.supportingevidence.SupportingEvidenceController.*
import uk.gov.hmrc.cgtpropertydisposalsfrontend.models.JourneyStatus.{FillingOutReturn, StartingToAmendReturn}
import uk.gov.hmrc.cgtpropertydisposalsfrontend.models.ids.UUIDGenerator
import uk.gov.hmrc.cgtpropertydisposalsfrontend.models.onboarding.SubscribedDetails
import uk.gov.hmrc.cgtpropertydisposalsfrontend.models.returns.*
import uk.gov.hmrc.cgtpropertydisposalsfrontend.models.returns.DraftReturn.duplicateEvidenceCheck
import uk.gov.hmrc.cgtpropertydisposalsfrontend.models.returns.SupportingEvidenceAnswers.{CompleteSupportingEvidenceAnswers, IncompleteSupportingEvidenceAnswers, SupportingEvidence}
import uk.gov.hmrc.cgtpropertydisposalsfrontend.models.returns.YearToDateLiabilityAnswers.NonCalculatedYTDAnswers
import uk.gov.hmrc.cgtpropertydisposalsfrontend.models.upscan.*
import uk.gov.hmrc.cgtpropertydisposalsfrontend.models.upscan.UpscanCallBack.{UpscanFailure, UpscanSuccess}
import uk.gov.hmrc.cgtpropertydisposalsfrontend.models.{BooleanFormatter, Error, SessionData}
import uk.gov.hmrc.cgtpropertydisposalsfrontend.repos.SessionStore
import uk.gov.hmrc.cgtpropertydisposalsfrontend.services.returns.ReturnsService
import uk.gov.hmrc.cgtpropertydisposalsfrontend.services.upscan.UpscanService
import uk.gov.hmrc.cgtpropertydisposalsfrontend.util.Logging.LoggerOps
import uk.gov.hmrc.cgtpropertydisposalsfrontend.util.{Logging, given}
import uk.gov.hmrc.cgtpropertydisposalsfrontend.views.html.returns.supportingevidence as pages
import uk.gov.hmrc.http.HeaderCarrier
import uk.gov.hmrc.play.bootstrap.frontend.controller.FrontendController

import scala.concurrent.{ExecutionContext, Future}

@Singleton
class SupportingEvidenceController @Inject() (
  val authenticatedAction: AuthenticatedAction,
  val sessionDataAction: SessionDataAction,
  val sessionStore: SessionStore,
  val errorHandler: ErrorHandler,
  returnsService: ReturnsService,
  upscanService: UpscanService,
  uuidGenerator: UUIDGenerator,
  cc: MessagesControllerComponents,
  val configuration: Configuration,
  doYouWantToUploadPage: pages.do_you_want_to_upload,
  uploadPage: pages.upload,
  expiredPage: pages.expired,
  checkYourAnswersPage: pages.check_your_answers,
  scanProgressPage: pages.scan_progress,
  uploadFailedPage: pages.upload_failed,
  scanFailedPage: pages.scan_failed
)(implicit ec: ExecutionContext)
    extends FrontendController(cc)
    with WithAuthAndSessionDataAction
    with Logging
    with SessionUpdates
    with StartingToAmendToFillingOutReturnBehaviour {

  private val maxUploads = configuration.get[Int](s"microservice.services.upscan-initiate.max-uploads")

  private def withUploadSupportingEvidenceAnswers(
    f: (
      SessionData,
      FillingOutReturn,
      SupportingEvidenceAnswers
    ) => Future[Result]
  )(implicit request: RequestWithSessionData[?]): Future[Result] =
    request.sessionData.flatMap(s => s.journeyStatus.map(s -> _)) match {
      case Some((_, s: StartingToAmendReturn)) =>
        convertFromStartingAmendToFillingOutReturn(s, sessionStore, errorHandler, uuidGenerator)
      case Some(
            (
              s,
              r @ FillingOutReturn(_: SubscribedDetails, _, _, d: DraftReturn, _, _)
            )
          ) =>
        val maybeSupportingEvidenceAnswers = d.fold(
          _.supportingEvidenceAnswers,
          _.supportingEvidenceAnswers,
          _.supportingEvidenceAnswers,
          _.supportingEvidenceAnswers,
          _.supportingEvidenceAnswers
        )
        maybeSupportingEvidenceAnswers.fold[Future[Result]](
          f(s, r, IncompleteSupportingEvidenceAnswers.empty)
        ) {
          case incomplete: IncompleteSupportingEvidenceAnswers =>
            f(s, r, incomplete)

          case complete: CompleteSupportingEvidenceAnswers =>
            f(
              s,
              r,
              IncompleteSupportingEvidenceAnswers(
                doYouWantToUploadSupportingEvidence = Some(complete.doYouWantToUploadSupportingEvidence),
                evidences = complete.evidences,
                expiredEvidences = List.empty
              )
            )
        }
      case _                                   => Redirect(controllers.routes.StartController.start())
    }

  private def isReplaymentDue(optionalAnswers: Option[YearToDateLiabilityAnswers]) =
    optionalAnswers.fold(ifEmpty = false) {
      case nonCalculatedYTDAnswers: NonCalculatedYTDAnswers =>
        nonCalculatedYTDAnswers
          .fold(
            _.checkForRepayment,
            _.checkForRepayment
          )
          .getOrElse(false)
      case _                                                => false
    }

  private def commonDisplayBehaviour[A, P : Writeable, R](
    currentAnswers: SupportingEvidenceAnswers
  )(form: SupportingEvidenceAnswers => Form[A])(
    page: (Form[A], Call) => P
  )(
    requiredPreviousAnswer: SupportingEvidenceAnswers => Option[R],
    redirectToIfNoRequiredPreviousAnswer: Call
  ) =
    if (requiredPreviousAnswer(currentAnswers).isDefined) {
      val backLink = currentAnswers.fold(
        _ => redirectToIfNoRequiredPreviousAnswer,
        _ => routes.SupportingEvidenceController.checkYourAnswers()
      )
      Ok(page(form(currentAnswers), backLink))
    } else {
      Redirect(redirectToIfNoRequiredPreviousAnswer)
    }

  def doYouWantToUploadSupportingEvidence(): Action[AnyContent] =
    authenticatedActionWithSessionData.async { implicit request =>
      withUploadSupportingEvidenceAnswers { (_, f, answers) =>
        commonDisplayBehaviour(answers)(
          form = _.fold(
            _.doYouWantToUploadSupportingEvidence
              .fold(doYouWantToUploadForm)(doYouWantToUploadForm.fill),
            c => doYouWantToUploadForm.fill(c.doYouWantToUploadSupportingEvidence)
          )
        )(
          page = doYouWantToUploadPage(
            _,
            _,
            f.isAmendReturn,
            isReplaymentDue(f.draftReturn.yearToDateLiabilityAnswers)
          )
        )(
          requiredPreviousAnswer = { _ => Some(()) },
          redirectToIfNoRequiredPreviousAnswer = controllers.returns.routes.TaskListController.taskList()
        )
      }
    }

  def doYouWantToUploadSupportingEvidenceSubmit(): Action[AnyContent]  =
    authenticatedActionWithSessionData.async { implicit request =>
      withUploadSupportingEvidenceAnswers { (_, fillingOutReturn, answers) =>
        doYouWantToUploadForm
          .bindFromRequest()
          .fold(
            errors =>
              BadRequest(
                doYouWantToUploadPage(
                  errors,
                  controllers.returns.routes.TaskListController.taskList(),
                  fillingOutReturn.isAmendReturn,
                  isReplaymentDue(fillingOutReturn.draftReturn.yearToDateLiabilityAnswers)
                )
              ),
            newDoYouWantToUploadSupportingEvidenceAnswer =>
              if (newDoYouWantToUploadSupportingEvidenceAnswer) {
                val updatedAnswers: SupportingEvidenceAnswers = answers match {
                  case IncompleteSupportingEvidenceAnswers(
                        _,
                        evidences,
                        expiredEvidences
                      ) =>
                    IncompleteSupportingEvidenceAnswers(
                      Some(true),
                      evidences,
                      expiredEvidences
                    )
                  case CompleteSupportingEvidenceAnswers(_, evidences) =>
                    IncompleteSupportingEvidenceAnswers(
                      Some(true),
                      evidences,
                      List.empty
                    )
                }

                val newDraftReturn = fillingOutReturn.draftReturn.fold(
                  _.copy(supportingEvidenceAnswers = Some(updatedAnswers)),
                  _.copy(supportingEvidenceAnswers = Some(updatedAnswers)),
                  _.copy(supportingEvidenceAnswers = Some(updatedAnswers)),
                  _.copy(supportingEvidenceAnswers = Some(updatedAnswers)),
                  _.copy(supportingEvidenceAnswers = Some(updatedAnswers))
                )

                val newJourney =
                  fillingOutReturn.copy(draftReturn = newDraftReturn)

                val result = for {
                  _ <- returnsService.storeDraftReturn(newJourney)
                  _ <- EitherT(
                         updateSession(sessionStore, request.toSession)(_.copy(journeyStatus = Some(newJourney)))
                       )
                } yield ()
                result.fold(
                  { e =>
                    logger.warn("Could not update session", e)
                    errorHandler.errorResult()
                  },
                  _ =>
                    Redirect(
                      routes.SupportingEvidenceController.checkYourAnswers()
                    )
                )
              } else {
                val updatedAnswers: SupportingEvidenceAnswers = answers.fold(
                  _ =>
                    IncompleteSupportingEvidenceAnswers(
                      Some(false),
                      List.empty,
                      List.empty
                    ),
                  _ =>
                    CompleteSupportingEvidenceAnswers(
                      doYouWantToUploadSupportingEvidence = false,
                      List.empty
                    )
                )
                val newDraftReturn                            = fillingOutReturn.draftReturn.fold(
                  _.copy(supportingEvidenceAnswers = Some(updatedAnswers)),
                  _.copy(supportingEvidenceAnswers = Some(updatedAnswers)),
                  _.copy(supportingEvidenceAnswers = Some(updatedAnswers)),
                  _.copy(supportingEvidenceAnswers = Some(updatedAnswers)),
                  _.copy(supportingEvidenceAnswers = Some(updatedAnswers))
                )

                val newJourney = fillingOutReturn.copy(draftReturn = newDraftReturn)

                val result = for {
                  _ <- returnsService.storeDraftReturn(newJourney)
                  _ <- EitherT(
                         updateSession(sessionStore, request.toSession)(
                           _.copy(journeyStatus = Some(newJourney))
                         )
                       )
                } yield ()

                result.fold(
                  { e =>
                    logger.warn("Could not update session", e)
                    errorHandler.errorResult()
                  },
                  _ =>
                    Redirect(
                      routes.SupportingEvidenceController.checkYourAnswers()
                    )
                )
              }
          )
      }
    }
  private def isMaxUpload(answers: SupportingEvidenceAnswers): Boolean =
    answers.fold(_.evidences, _.evidences).length >= maxUploads

  def uploadSupportingEvidence(): Action[AnyContent] =
    authenticatedActionWithSessionData.async { implicit request =>
      withUploadSupportingEvidenceAnswers { (_, fillingOutReturn, answers) =>
        if (isMaxUpload(answers)) {
          Redirect(routes.SupportingEvidenceController.checkYourAnswers())
        } else if (fillingOutReturn.draftReturn.pendingUploadRef.isDefined) {
          val result = for {
            uploadReference <- EitherT.fromOption[Future](
                                 fillingOutReturn.draftReturn.pendingUploadRef,
                                 Error("Failed to get pending upload reference")
                               )
            upscanUpload    <- upscanService.getUpscanUpload(uploadReference)
          } yield upscanUpload

          result.fold(
            { e =>
              logger.warn("could not get existing upload reference", e)
              errorHandler.errorResult()
            },
            upscanUpload =>
              BadRequest(
                uploadPage(
                  upscanUpload,
                  routes.SupportingEvidenceController.doYouWantToUploadSupportingEvidence(),
                  fillingOutReturn.isAmendReturn,
                  isReplaymentDue(fillingOutReturn.draftReturn.yearToDateLiabilityAnswers),
                  isPendingReferenceAlreadyExists = true
                )
              )
          )
        } else {

          val result = for {
            upscanUpload <- upscanService.initiate(
                              routes.SupportingEvidenceController
                                .handleUpscanErrorRedirect(),
                              routes.SupportingEvidenceController.handleUpscanSuccessRedirect()
                            )
            _            <- updatePendingUploadReference(fillingOutReturn, Some(upscanUpload.uploadReference))
          } yield upscanUpload
          result
            .fold(
              { e =>
                logger.warn("could not start upload supporting evidence", e)
                errorHandler.errorResult()
              },
              uploadUpscan =>
                Ok(
                  uploadPage(
                    uploadUpscan,
                    routes.SupportingEvidenceController.doYouWantToUploadSupportingEvidence(),
                    fillingOutReturn.isAmendReturn,
                    isReplaymentDue(fillingOutReturn.draftReturn.yearToDateLiabilityAnswers),
                    hasDuplicateFileNameError = false
                  )
                )
            )
        }
      }
    }

  def handleUpscanErrorRedirect(): Action[AnyContent] =
    authenticatedActionWithSessionData.async { implicit request =>
      withUploadSupportingEvidenceAnswers { (_, fillingOutReturn, _) =>
        (request.getQueryString("key"), fillingOutReturn.draftReturn.pendingUploadRef) match {
          case (Some(key), Some(uploadReference)) =>
            val result = for {
              upscanUpload           <- upscanService.getUpscanUpload(uploadReference)
              keyMatchesPendingUpload = upscanUpload.upscanUploadMeta.reference == key
              _                      <- if (keyMatchesPendingUpload)
                                          updatePendingUploadReference(fillingOutReturn, None)
                                        else
                                          EitherT.rightT[Future, Error](())
            } yield keyMatchesPendingUpload

            result.fold(
              { e =>
                logger.warn("could not handle upscan error redirect", e)
                errorHandler.errorResult()
              },
              keyMatchesPendingUpload =>
                if (keyMatchesPendingUpload)
                  Redirect(routes.SupportingEvidenceController.documentDidNotUpload())
                else
                  Redirect(routes.SupportingEvidenceController.uploadSupportingEvidence())
            )
          case (_, Some(_))                       =>
            Redirect(routes.SupportingEvidenceController.uploadSupportingEvidence())
          case _                                  =>
            Redirect(routes.SupportingEvidenceController.documentDidNotUpload())
        }
      }
    }

  def documentDidNotUpload(): Action[AnyContent] =
    authenticatedActionWithSessionData(implicit request => Ok(uploadFailedPage()))

  def handleUpscanCallBackFailures(): Action[AnyContent] =
    authenticatedActionWithSessionData.async { implicit request =>
      withUploadSupportingEvidenceAnswers { (_, fillingOutReturn, _) =>
        if (fillingOutReturn.draftReturn.pendingUploadRef.isDefined) {
          updatePendingUploadReference(fillingOutReturn, None).fold(
            e => {
              logger.warn("Could not remove pending upscan upload", e)
              errorHandler.errorResult()
            },
            _ => Ok(scanFailedPage())
          )
        } else {
          Ok(scanFailedPage())
        }
      }
    }
  def handleUpscanSuccessRedirect(): Action[AnyContent]  =
    authenticatedActionWithSessionData.async { implicit request =>
      withUploadSupportingEvidenceAnswers { (_, fillingOutReturn, _) =>
        (request.getQueryString("key"), fillingOutReturn.draftReturn.pendingUploadRef) match {
          case (Some(key), Some(uploadReference)) =>
            upscanService
              .getUpscanUpload(uploadReference)
              .fold(
                { e =>
                  logger.warn("could not get existing upload reference", e)
                  errorHandler.errorResult()
                },
                upscanUpload =>
                  if (upscanUpload.upscanUploadMeta.reference == key)
                    Redirect(routes.SupportingEvidenceController.scanProgress())
                  else
                    Redirect(routes.SupportingEvidenceController.uploadSupportingEvidence())
              )
          case (_, Some(_))                       =>
            Redirect(routes.SupportingEvidenceController.uploadSupportingEvidence())
          case _                                  =>
            Redirect(routes.SupportingEvidenceController.documentDidNotUpload())
        }
      }
    }

  def scanProgress(): Action[AnyContent] =
    authenticatedActionWithSessionData.async { implicit request =>
      withUploadSupportingEvidenceAnswers { (_, fillingOutReturn, answers) =>
        if (isMaxUpload(answers)) {
          Redirect(routes.SupportingEvidenceController.checkYourAnswers())
        } else {
          answers match {
            case _: CompleteSupportingEvidenceAnswers                   =>
              Redirect(routes.SupportingEvidenceController.checkYourAnswers())
            case incompleteAnswers: IncompleteSupportingEvidenceAnswers =>
              val result = for {
                uploadReference <- EitherT.fromOption[Future](
                                     fillingOutReturn.draftReturn.pendingUploadRef,
                                     Error("Failed to get pending upload reference")
                                   )
                upscanUpload    <- upscanService.getUpscanUpload(uploadReference)
                storeResult     <- upscanUpload.upscanCallBack match {
                                     case Some(success: UpscanSuccess) =>
                                       storeUpscanSuccess(
                                         upscanUpload,
                                         success,
                                         incompleteAnswers,
                                         fillingOutReturn
                                       )
                                     case _                            =>
                                       EitherT.rightT[Future, Error](
                                         StoredUpscanSuccess: StoreUpscanSuccessResult
                                       )
                                   }
              } yield (upscanUpload, storeResult)
              result.value.flatMap {
                case Left(e) =>
                  logger.warn(s"could not update the status of upscan upload to uploaded : ${e.toString}")
                  Future.successful(errorHandler.errorResult())

                case Right((_, DuplicateUpscanFileName)) =>
                  val result = for {
                    upscanUpload <- upscanService
                                      .initiate(
                                        routes.SupportingEvidenceController.handleUpscanErrorRedirect(),
                                        routes.SupportingEvidenceController.handleUpscanSuccessRedirect()
                                      )
                    _            <- updatePendingUploadReference(fillingOutReturn, Some(upscanUpload.uploadReference))
                  } yield upscanUpload

                  result.fold(
                    { e =>
                      logger.warn("could not start upload supporting evidence", e)
                      errorHandler.errorResult()
                    },
                    upscanUpload =>
                      BadRequest(
                        uploadPage(
                          upscanUpload,
                          routes.SupportingEvidenceController.doYouWantToUploadSupportingEvidence(),
                          fillingOutReturn.isAmendReturn,
                          isReplaymentDue(fillingOutReturn.draftReturn.yearToDateLiabilityAnswers),
                          hasDuplicateFileNameError = true
                        )
                      )
                  )

                case Right((upscanUpload, StoredUpscanSuccess)) =>
                  Future.successful {
                    upscanUpload.upscanCallBack match {
                      case Some(_: UpscanSuccess) =>
                        Redirect(routes.SupportingEvidenceController.checkYourAnswers())

                      case Some(_: UpscanFailure) =>
                        Redirect(routes.SupportingEvidenceController.handleUpscanCallBackFailures())

                      case None =>
                        Ok(scanProgressPage())
                    }
                  }
              }
          }
        }
      }
    }
  private def updatePendingUploadReference(
    currentJourney: FillingOutReturn,
    uploadReference: Option[UploadReference]
  )(implicit
    request: RequestWithSessionData[?]
  ): EitherT[Future, Error, Unit] = {
    val newDraftReturn = updateDraftReturn(uploadReference, currentJourney.draftReturn)
    val newJourney     = currentJourney.copy(draftReturn = newDraftReturn)
    for {
      _ <- returnsService.storeDraftReturn(newJourney)
      _ <- EitherT(
             updateSession(sessionStore, request.toSession)(_.copy(journeyStatus = Some(newJourney)))
           )
    } yield ()
  }

  private def updateDraftReturn(
    uploadReference: Option[UploadReference],
    draftReturn: DraftReturn
  ): DraftReturn =
    draftReturn.fold(
      _.copy(pendingUploadRef = uploadReference),
      _.copy(pendingUploadRef = uploadReference),
      _.copy(pendingUploadRef = uploadReference),
      _.copy(pendingUploadRef = uploadReference),
      _.copy(pendingUploadRef = uploadReference)
    )

  def scanProgressSubmit(): Action[AnyContent] =
    authenticatedActionWithSessionData.async { _ =>
      Redirect(
        routes.SupportingEvidenceController
          .scanProgress()
      )
    }

  private def storeUpscanSuccess(
    upscanUpload: UpscanUpload,
    upscanCallBack: UpscanSuccess,
    answers: IncompleteSupportingEvidenceAnswers,
    fillingOutReturn: FillingOutReturn
  )(implicit
    request: RequestWithSessionData[?],
    hc: HeaderCarrier
  ): EitherT[Future, Error, StoreUpscanSuccessResult] = {
    val supportingEvidence =
      SupportingEvidence(
        upscanUpload.uploadReference,
        upscanUpload.upscanUploadMeta,
        upscanUpload.uploadedOn,
        upscanCallBack,
        upscanCallBack.fileName
      )
    val newAnswers         = answers.copy(evidences = supportingEvidence :: answers.evidences)
    val newDraftReturn     = fillingOutReturn.draftReturn.fold(
      _.copy(supportingEvidenceAnswers = Some(newAnswers)),
      _.copy(supportingEvidenceAnswers = Some(newAnswers)),
      _.copy(supportingEvidenceAnswers = Some(newAnswers)),
      _.copy(supportingEvidenceAnswers = Some(newAnswers)),
      _.copy(supportingEvidenceAnswers = Some(newAnswers))
    )

    if (duplicateEvidenceCheck(newDraftReturn)) {
      EitherT.rightT[Future, Error](
        DuplicateUpscanFileName: StoreUpscanSuccessResult
      )
    } else {
      val newJourney = fillingOutReturn.copy(draftReturn = newDraftReturn)

      for {
        _ <- returnsService.storeDraftReturn(newJourney)
        _ <- EitherT(
               updateSession(sessionStore, request.toSession)(
                 _.copy(journeyStatus = Some(newJourney))
               )
             )
      } yield StoredUpscanSuccess: StoreUpscanSuccessResult
    }
  }

  def deleteSupportingEvidence(
    uploadReference: UploadReference,
    addNew: Boolean
  ): Action[AnyContent] =
    authenticatedActionWithSessionData.async { implicit request =>
      withUploadSupportingEvidenceAnswers { (_, fillingOutReturn, answers) =>
        val updatedAnswers = answers.fold(
          incomplete =>
            incomplete.copy(
              evidences = incomplete.evidences
                .filterNot(_.uploadReference === uploadReference),
              expiredEvidences = incomplete.expiredEvidences.filterNot(
                _.uploadReference === uploadReference
              )
            ),
          { complete =>
            val newEvidences = complete.evidences
              .filterNot(_.uploadReference === uploadReference)
            IncompleteSupportingEvidenceAnswers(
              Some(complete.doYouWantToUploadSupportingEvidence),
              newEvidences,
              List.empty
            )
          }
        )

        val newDraftReturn = fillingOutReturn.draftReturn.fold(
          _.copy(supportingEvidenceAnswers = Some(updatedAnswers)),
          _.copy(supportingEvidenceAnswers = Some(updatedAnswers)),
          _.copy(supportingEvidenceAnswers = Some(updatedAnswers)),
          _.copy(supportingEvidenceAnswers = Some(updatedAnswers)),
          _.copy(supportingEvidenceAnswers = Some(updatedAnswers))
        )
        val newJourney     = fillingOutReturn.copy(draftReturn = newDraftReturn)

        val result = for {
          _ <- returnsService.storeDraftReturn(newJourney)
          _ <- EitherT(
                 updateSession(sessionStore, request.toSession)(
                   _.copy(journeyStatus = Some(newJourney))
                 )
               )
        } yield ()

        result.fold(
          { e =>
            logger.warn("Could not update session", e)
            errorHandler.errorResult()
          },
          _ =>
            if (addNew) {
              Redirect(
                routes.SupportingEvidenceController.uploadSupportingEvidence()
              )
            } else {
              Redirect(routes.SupportingEvidenceController.checkYourAnswers())
            }
        )
      }
    }

  def checkYourAnswers(
    hasDuplicateFileNameError: Boolean = false
  ): Action[AnyContent] =
    authenticatedActionWithSessionData.async { implicit request =>
      withUploadSupportingEvidenceAnswers { (_, fillingOutReturn, answers) =>
        if (fillingOutReturn.draftReturn.pendingUploadRef.isDefined) {
          updatePendingUploadReference(fillingOutReturn, None).fold(
            e => {
              logger.warn("Could not remove pending upscan upload", e)
              errorHandler.errorResult()
            },
            _ => checkYourAnswersHandler(answers, hasDuplicateFileNameError)
          )
        } else {
          checkYourAnswersHandler(answers, hasDuplicateFileNameError)
        }

      }
    }

  def checkYourAnswersSubmit(): Action[AnyContent] =
    authenticatedActionWithSessionData.async { implicit request =>
      withUploadSupportingEvidenceAnswers { (_, fillingOutReturn, answers) =>
        if (duplicateEvidenceCheck(fillingOutReturn.draftReturn)) {
          checkYourAnswersHandler(answers, hasDuplicateFileNameError = true)
        } else {
          val updatedAnswers: SupportingEvidenceAnswers = answers match {
            case IncompleteSupportingEvidenceAnswers(None, _, _) =>
              sys.error(
                "Could not find answer to 'do you want to upload?' question in incomplete supporting evidence answers"
              )

            case IncompleteSupportingEvidenceAnswers(
                  Some(doYouWantToUploadSupportingEvidence),
                  evidences,
                  _
                ) =>
              CompleteSupportingEvidenceAnswers(
                doYouWantToUploadSupportingEvidence,
                evidences
              )
            case CompleteSupportingEvidenceAnswers(
                  doYouWantToUploadSupportingEvidence,
                  evidences
                ) =>
              CompleteSupportingEvidenceAnswers(
                doYouWantToUploadSupportingEvidence,
                evidences
              )
          }

          val newDraftReturn = fillingOutReturn.draftReturn.fold(
            _.copy(supportingEvidenceAnswers = Some(updatedAnswers)),
            _.copy(supportingEvidenceAnswers = Some(updatedAnswers)),
            _.copy(supportingEvidenceAnswers = Some(updatedAnswers)),
            _.copy(supportingEvidenceAnswers = Some(updatedAnswers)),
            _.copy(supportingEvidenceAnswers = Some(updatedAnswers))
          )
          val newJourney     = fillingOutReturn.copy(draftReturn = newDraftReturn)

          val result = for {
            _ <- returnsService.storeDraftReturn(newJourney)
            _ <- EitherT(
                   updateSession(sessionStore, request.toSession)(
                     _.copy(journeyStatus = Some(newJourney))
                   )
                 )
          } yield ()

          result.fold(
            { e =>
              logger.warn("Could not update session", e)
              errorHandler.errorResult()
            },
            _ => Redirect(controllers.returns.routes.TaskListController.taskList())
          )
        }
      }
    }

  private def checkYourAnswersHandler(
    answers: SupportingEvidenceAnswers,
    hasDuplicateFileNameError: Boolean
  )(implicit request: RequestWithSessionData[?]) =
    answers match {
      case IncompleteSupportingEvidenceAnswers(_, _, expiredEvidences) if expiredEvidences.nonEmpty =>
        Redirect(
          routes.SupportingEvidenceController.supportingEvidenceExpired()
        )

      case IncompleteSupportingEvidenceAnswers(None, _, _) =>
        Redirect(
          routes.SupportingEvidenceController
            .doYouWantToUploadSupportingEvidence()
        )

      case IncompleteSupportingEvidenceAnswers(
            Some(true),
            supportingEvidences,
            _
          ) if supportingEvidences.isEmpty =>
        Redirect(routes.SupportingEvidenceController.uploadSupportingEvidence())

      case IncompleteSupportingEvidenceAnswers(
            Some(doYouWantToUploadSupportingEvidence),
            supportingEvidences,
            _
          ) =>
        Ok(
          checkYourAnswersPage(
            CompleteSupportingEvidenceAnswers(
              doYouWantToUploadSupportingEvidence,
              supportingEvidences
            ),
            maxUploads,
            hasDuplicateFileNameError
          )
        )

      case CompleteSupportingEvidenceAnswers(
            doYouWantToUploadSupportingEvidenceAnswer,
            supportingEvidences
          ) =>
        Ok(
          checkYourAnswersPage(
            CompleteSupportingEvidenceAnswers(
              doYouWantToUploadSupportingEvidenceAnswer,
              supportingEvidences
            ),
            maxUploads,
            hasDuplicateFileNameError
          )
        )
    }

  def supportingEvidenceExpired(): Action[AnyContent] =
    authenticatedActionWithSessionData.async { implicit request =>
      withUploadSupportingEvidenceAnswers { (_, _, answers) =>
        answers match {
          case IncompleteSupportingEvidenceAnswers(_, _, expired) if expired.nonEmpty =>
            Ok(expiredPage(expired))
          case _                                                                      =>
            Redirect(routes.SupportingEvidenceController.checkYourAnswers())
        }
      }
    }

  def supportingEvidenceExpiredSubmit(): Action[AnyContent] =
    authenticatedActionWithSessionData.async { implicit request =>
      withUploadSupportingEvidenceAnswers { (_, fillingOutReturn, answers) =>
        answers match {
          case IncompleteSupportingEvidenceAnswers(_, _, expired) if expired.nonEmpty =>
            val updatedAnswers     = answers.fold(
              _.copy(expiredEvidences = List.empty),
              complete =>
                IncompleteSupportingEvidenceAnswers(
                  Some(complete.doYouWantToUploadSupportingEvidence),
                  complete.evidences,
                  List.empty
                )
            )
            val updatedDraftReturn = fillingOutReturn.draftReturn.fold(
              _.copy(supportingEvidenceAnswers = Some(updatedAnswers)),
              _.copy(supportingEvidenceAnswers = Some(updatedAnswers)),
              _.copy(supportingEvidenceAnswers = Some(updatedAnswers)),
              _.copy(supportingEvidenceAnswers = Some(updatedAnswers)),
              _.copy(supportingEvidenceAnswers = Some(updatedAnswers))
            )
            val updatedJourney     = fillingOutReturn.copy(draftReturn = updatedDraftReturn)

            val result = for {
              _ <- returnsService.storeDraftReturn(updatedJourney)
              _ <- EitherT(
                     updateSession(sessionStore, request.toSession)(
                       _.copy(journeyStatus = Some(updatedJourney))
                     )
                   )
            } yield ()

            result.fold(
              { e =>
                logger.warn("Could not update draft return", e)
                errorHandler.errorResult()
              },
              { _ =>
                logger.info(s"Deleted expired evidence}")
                Redirect(
                  routes.SupportingEvidenceController.checkYourAnswers()
                )
              }
            )

          case _ =>
            Redirect(routes.SupportingEvidenceController.checkYourAnswers())
        }
      }
    }
}

object SupportingEvidenceController {
  private val doYouWantToUploadForm =
    Form(
      mapping(
        "supporting-evidence.do-you-want-to-upload" -> of(using
          BooleanFormatter.formatter
        )
      )(identity)(Some(_))
    )
}
