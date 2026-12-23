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

package uk.gov.hmrc.cgtpropertydisposalsfrontend.controllers.returns

import uk.gov.hmrc.cgtpropertydisposalsfrontend.models.TimeUtils
import uk.gov.hmrc.cgtpropertydisposalsfrontend.models.returns.DraftReturn
import uk.gov.hmrc.cgtpropertydisposalsfrontend.models.returns.YearToDateLiabilityAnswers.{CalculatedYTDAnswers, NonCalculatedYTDAnswers}

import java.time.LocalDateTime

object S3UploadExpiry {

  def hasExpired(uploadedOn: LocalDateTime, expirySeconds: Long): Boolean =
    uploadedOn.plusSeconds(expirySeconds).isBefore(TimeUtils.now())

  def hasExpiredFiles(draftReturn: DraftReturn, expirySeconds: Long): Boolean =
    draftReturn.supportingEvidenceAnswers.exists(
      _.fold(_.evidences, _.evidences).exists(evidence => hasExpired(evidence.uploadedOn, expirySeconds))
    ) || draftReturn.yearToDateLiabilityAnswers.exists {
      case c: CalculatedYTDAnswers    =>
        c.fold(_.mandatoryEvidence, _.mandatoryEvidence)
          .exists(evidence => hasExpired(evidence.uploadedOn, expirySeconds))
      case n: NonCalculatedYTDAnswers =>
        n.fold(_.mandatoryEvidence, _.mandatoryEvidence)
          .exists(evidence => hasExpired(evidence.uploadedOn, expirySeconds))
    }
}
