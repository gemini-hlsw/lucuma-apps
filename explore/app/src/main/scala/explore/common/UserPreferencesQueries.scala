// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.common

import cats.ApplicativeThrow
import cats.MonadThrow
import cats.Order.*
import cats.data.NonEmptyList
import cats.data.OptionT
import cats.syntax.all.*
import clue.FetchClient
import clue.data.Input
import clue.data.syntax.*
import clue.syntax.*
import eu.timepit.refined.*
import eu.timepit.refined.numeric.*
import explore.model.AladinFullScreen
import explore.model.AladinMouseScroll
import explore.model.AsterismVisualOptions
import explore.model.Attachment
import explore.model.ChartOp
import explore.model.ColorsInverted
import explore.model.GlobalPreferences
import explore.model.Observation
import explore.model.Transformation
import explore.model.UserPreferences
import explore.model.UserPreferences.AsterismKey
import explore.model.enums.GridBreakpointName
import explore.model.enums.GridLayoutSection
import explore.model.enums.LineOfSightMotion
import explore.model.enums.PlotRange
import explore.model.enums.TableId
import explore.model.enums.TimeDisplay
import explore.model.enums.Visible
import explore.model.enums.WavelengthUnits
import explore.model.itc.*
import explore.model.layout.*
import io.circe.parser.*
import io.circe.syntax.*
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.model.Program
import lucuma.core.model.Target
import lucuma.core.model.User
import lucuma.core.util.Enumerated
import lucuma.itc.GraphType
import lucuma.react.gridlayout.*
import lucuma.react.table.*
import lucuma.react.table.facade.compat as raw
import lucuma.ui.aladin.Fov
import lucuma.ui.aladin.ImageSurvey
import lucuma.ui.enums.Theme
import lucuma.ui.table.hooks.*
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.extras.LogLevel
import queries.common.UserPreferencesQueriesGQL.*
import queries.common.UserPreferencesQueriesGQL.UserGridLayoutUpdates.Data.LucumaGridLayoutPositions
import queries.schemas.UserPreferencesDB
import queries.schemas.UserPreferencesDB.Enums.*
import queries.schemas.UserPreferencesDB.Types.*

import scala.collection.immutable.SortedMap
import scala.scalajs.js.JSON

object UserPreferencesQueries:
  type TableColumnPreferences = TablePreferencesQuery.Data
  val TableColumnPreferences = TablePreferencesQuery.Data

  object GlobalUserPreferences:
    def loadPreferences[F[_]: MonadThrow: Logger](
      userId: User.Id
    )(using FetchClient[F, UserPreferencesDB]): F[GlobalPreferences] =
      UserPreferencesQuery[F]
        .query(userId.show)
        .raiseGraphQLErrors
        .map(_.lucumaUserPreferencesByPk)
        // A schema mismatch with the prefs DB shows up here, and would otherwise look
        // like preferences silently reverting to their defaults on every load.
        .handleErrorWith: t =>
          Logger[F]
            .error(t)("Error loading global user preferences, falling back to defaults")
            .as(none)
        .map(_.getOrElse(GlobalPreferences.Default))

    // We could pass the full prefs but this is more efficient
    def storeAladinPreferences[F[_]: ApplicativeThrow](
      userId:             User.Id,
      aladinMouseScroll:  Option[AladinMouseScroll] = None,
      fullScreen:         Option[AladinFullScreen] = None,
      showCatalog:        Option[Visible] = None,
      agsOverlay:         Option[Visible] = None,
      scienceOffsets:     Option[Visible] = None,
      acquisitionOffsets: Option[Visible] = None
    )(using FetchClient[F, UserPreferencesDB]): F[Unit] =
      UserPreferencesAladinUpdate[F]
        .execute(
          objects = LucumaUserPreferencesInsertInput(
            userId = userId.show.assign,
            aladinMouseScroll = aladinMouseScroll.map(_.value).orIgnore,
            showCatalog = showCatalog.map(_.value).orIgnore,
            agsOverlay = agsOverlay.map(_.value).orIgnore,
            scienceOffsets = scienceOffsets.map(_.value).orIgnore,
            acquisitionOffsets = acquisitionOffsets.map(_.value).orIgnore,
            fullScreen = fullScreen.map(_.value).orIgnore
          ),
          update_columns = List(
            LucumaUserPreferencesUpdateColumn.AladinMouseScroll.some
              .filter(_ => aladinMouseScroll.isDefined),
            LucumaUserPreferencesUpdateColumn.ShowCatalog.some.filter(_ => showCatalog.isDefined),
            LucumaUserPreferencesUpdateColumn.AgsOverlay.some.filter(_ => agsOverlay.isDefined),
            LucumaUserPreferencesUpdateColumn.ScienceOffsets.some.filter(_ =>
              scienceOffsets.isDefined
            ),
            LucumaUserPreferencesUpdateColumn.AcquisitionOffsets.some.filter(_ =>
              acquisitionOffsets.isDefined
            ),
            LucumaUserPreferencesUpdateColumn.FullScreen.some.filter(_ => fullScreen.isDefined)
          ).flattenOption.widen[LucumaUserPreferencesUpdateColumn]
        )
        .attempt
        .void

    def storeTableFilterPreferences[F[_]: ApplicativeThrow](
      userId:                         User.Id,
      observationTableFilters:        Option[Visible] = None,
      programsTableFilters:           Option[Visible] = None,
      spectroscopyModesTableFilters:  Option[Visible] = None,
      imagingModesTableFilters:       Option[Visible] = None,
      archiveDuplicationTableFilters: Option[Visible] = None
    )(using FetchClient[F, UserPreferencesDB]): F[Unit] =
      UserPreferencesAladinUpdate[F]
        .execute(
          objects = LucumaUserPreferencesInsertInput(
            userId = userId.show.assign,
            observationTableFilters = observationTableFilters.map(_.value).orIgnore,
            programsTableFilters = programsTableFilters.map(_.value).orIgnore,
            spectroscopyModesTableFilters = spectroscopyModesTableFilters.map(_.value).orIgnore,
            imagingModesTableFilters = imagingModesTableFilters.map(_.value).orIgnore,
            archiveDuplicationTableFilters = archiveDuplicationTableFilters.map(_.value).orIgnore
          ),
          update_columns = List(
            LucumaUserPreferencesUpdateColumn.ObservationTableFilters.some
              .filter(_ => observationTableFilters.isDefined),
            LucumaUserPreferencesUpdateColumn.ProgramsTableFilters.some
              .filter(_ => programsTableFilters.isDefined),
            LucumaUserPreferencesUpdateColumn.SpectroscopyModesTableFilters.some
              .filter(_ => spectroscopyModesTableFilters.isDefined),
            LucumaUserPreferencesUpdateColumn.ImagingModesTableFilters.some
              .filter(_ => imagingModesTableFilters.isDefined),
            LucumaUserPreferencesUpdateColumn.ArchiveDuplicationTableFilters.some
              .filter(_ => archiveDuplicationTableFilters.isDefined)
          ).flattenOption.widen[LucumaUserPreferencesUpdateColumn]
        )
        .attempt
        .void

    def storeExploreGuideButtonPreference[F[_]: ApplicativeThrow](
      userId:             User.Id,
      exploreGuideButton: Visible
    )(using FetchClient[F, UserPreferencesDB]): F[Unit] =
      UserPreferencesAladinUpdate[F]
        .execute(
          objects = LucumaUserPreferencesInsertInput(
            userId = userId.show.assign,
            exploreGuideButton = exploreGuideButton.value.assign
          ),
          update_columns = List(LucumaUserPreferencesUpdateColumn.ExploreGuideButton)
        )
        .attempt
        .void

    def storeObsTreeWidthPreference[F[_]: ApplicativeThrow](
      userId:       User.Id,
      obsTreeWidth: Int
    )(using FetchClient[F, UserPreferencesDB]): F[Unit] =
      UserPreferencesAladinUpdate[F]
        .execute(
          objects = LucumaUserPreferencesInsertInput(
            userId = userId.show.assign,
            obsTreeWidth = obsTreeWidth.assign
          ),
          update_columns = List(LucumaUserPreferencesUpdateColumn.ObsTreeWidth)
        )
        .attempt
        .void

    def storeShowObsTreePreference[F[_]: ApplicativeThrow](
      userId:      User.Id,
      showObsTree: Visible
    )(using FetchClient[F, UserPreferencesDB]): F[Unit] =
      UserPreferencesAladinUpdate[F]
        .execute(
          objects = LucumaUserPreferencesInsertInput(
            userId = userId.show.assign,
            showObsTree = showObsTree.value.assign
          ),
          update_columns = List(LucumaUserPreferencesUpdateColumn.ShowObsTree)
        )
        .attempt
        .void

  end GlobalUserPreferences

  object GridLayouts:
    extension (e: BreakpointName)
      def toGridBreakpointName: GridBreakpointName =
        Enumerated[GridBreakpointName].unsafeFromTag(e.name)

    private trait DBLayoutPosition[A]:
      extension (a: A)
        def breapointName: BreakpointName
        def layoutItem: LayoutItem

    private given dataPos: DBLayoutPosition[UserGridLayoutQuery.Data.LucumaGridLayoutPositions] with
      extension (a: UserGridLayoutQuery.Data.LucumaGridLayoutPositions)
        def breapointName: BreakpointName = breakpointNameFromString(a.breakpointName.tag)
        def layoutItem: LayoutItem        = LayoutItem(a.width, a.height, a.x, a.y, a.tile)

    private given subsPos: DBLayoutPosition[UserGridLayoutUpdates.Data.LucumaGridLayoutPositions]
    with
      extension (a: UserGridLayoutUpdates.Data.LucumaGridLayoutPositions)
        def breapointName: BreakpointName = breakpointNameFromString(a.breakpointName.tag)
        def layoutItem: LayoutItem        = LayoutItem(a.width, a.height, a.x, a.y, a.tile)

    private def positions2LayoutMap[A](
      g: (GridBreakpointName, List[A])
    )(using dbPos: DBLayoutPosition[A]): (BreakpointName, (Int, Int, Layout)) =
      val bn = breakpointNameFromString(g._1.tag)
      bn -> ((breakpointWidth(bn),
              breakpointCols(bn),
              Layout(
                g._2.map(_.layoutItem)
              )
      ))

    // Gets the layouts for all of the sections.
    def queryLayouts[F[_]: MonadThrow](
      userId: Option[User.Id]
    )(using FetchClient[F, UserPreferencesDB]): F[Option[Map[GridLayoutSection, LayoutsMap]]] =
      (for {
        uid <- OptionT.fromOption[F](userId)
        r   <-
          OptionT
            .liftF[F, Map[GridLayoutSection, SortedMap[BreakpointName, (Int, Int, Layout)]]] {
              UserGridLayoutQuery[F]
                .query(uid.show)
                .raiseGraphQLErrors
                .map: r =>
                  r.lucumaGridLayoutPositions match {
                    case l if l.isEmpty => Map.empty
                    case l              =>
                      l.groupBy(_.section).map { case (s, l) =>
                        s -> SortedMap.from(
                          l.groupBy(_.breakpointName).map(positions2LayoutMap)
                        )
                      }
                  }
            }
            .handleErrorWith(_ => OptionT.none)
      } yield r).value

    def updateLayouts(
      data: List[LucumaGridLayoutPositions]
    ): Map[GridLayoutSection, LayoutsMap] => Map[GridLayoutSection, LayoutsMap] = original =>
      data match {
        case l if l.isEmpty => original
        case l              =>
          val newMap = l.groupBy(_.section).map { case (s, l) =>
            s -> SortedMap.from(
              l.groupBy(_.breakpointName).map(positions2LayoutMap)
            )
          }
          mergeSectionLayoutsMaps(original, newMap)
      }

    def storeLayoutsPreference[F[_]: ApplicativeThrow](
      userId:  Option[User.Id],
      section: GridLayoutSection,
      layouts: ResponsiveLayouts
    )(using FetchClient[F, UserPreferencesDB]): F[Unit] =
      userId.traverse { uid =>
        UserGridLayoutUpsert[F]
          .execute(
            layouts.toList.flatMap: (breakpoint, layout) =>
              layout.asList.collect:
                case i if i.i.nonEmpty && i.h > 0 =>
                  LucumaGridLayoutPositionsInsertInput(
                    userId = uid.show.assign,
                    section = section.assign,
                    breakpointName = breakpoint.toGridBreakpointName.assign,
                    width = i.w.assign,
                    height = i.h.assign,
                    x = i.x.assign,
                    y = i.y.assign,
                    tile = i.i.assign
                  )
          )
          .attempt
      }.void

    def deleteLayoutsPreference[F[_]: ApplicativeThrow](userId: User.Id)(using
      FetchClient[F, UserPreferencesDB]
    ): F[Unit] =
      UserGridLayoutsDelete[F].execute(userId.show).void

  end GridLayouts

  object AsterismPreferences:
    private def toEntry(
      id:                 Int,
      fovRA:              Option[Long],
      fovDec:             Option[Long],
      viewOffsetP:        Option[Long],
      viewOffsetQ:        Option[Long],
      saturation:         Option[Int],
      brightness:         Option[Int],
      imageSurvey:        Option[ImageSurvey],
      imageSurveyDefault: Option[ImageSurvey],
      targetIds:          List[String]
    ): Option[(AsterismKey, AsterismVisualOptions)] =
      targetIds
        .traverse(Target.Id.parse)
        .flatMap(NonEmptyList.fromList)
        .map: tids =>
          val key = AsterismKey.fromTargetIds(tids)

          val Fov(fovRAAngle, fovDecAngle) =
            (fovRA.map(Angle.fromMicroarcseconds), fovDec.map(Angle.fromMicroarcseconds))
              .mapN(Fov.apply)
              .filter(AsterismVisualOptions.isUsableFov)
              .getOrElse(
                Fov(AsterismVisualOptions.Default.fovRA, AsterismVisualOptions.Default.fovDec)
              )

          val offset =
            (viewOffsetP.map(Angle.fromMicroarcseconds(_).p),
             viewOffsetQ.map(Angle.fromMicroarcseconds(_).q)
            ).mapN(Offset.apply).getOrElse(Offset.Zero)

          def rangeProp(range: Option[Int]) =
            range
              .flatMap(refineV[Interval.Closed[0, 100]](_).toOption)
              .getOrElse(AsterismVisualOptions.Default.saturation)

          key -> AsterismVisualOptions(id.some,
                                       fovRAAngle,
                                       fovDecAngle,
                                       offset,
                                       rangeProp(saturation),
                                       rangeProp(brightness),
                                       imageSurvey,
                                       imageSurveyDefault
          )

    def queryAsterism[F[_]: MonadThrow](
      uid:  User.Id,
      tids: NonEmptyList[Target.Id]
    )(using FetchClient[F, UserPreferencesDB]): F[Option[AsterismVisualOptions]] =
      val requestedKey = AsterismKey.fromTargetIds(tids)
      AsterismPreferencesQuery[F]
        .query(uid.show, tids.toList.map(_.show).assign)
        .raiseGraphQLErrors
        .map(
          // Old rows can be duplicated for an asterism, the newest one wins
          _.exploreAsterismPreferences
            .sortBy(_.id)
            .flatMap: r =>
              toEntry(r.id,
                      r.fovRA,
                      r.fovDec,
                      r.viewOffsetP,
                      r.viewOffsetQ,
                      r.saturation,
                      r.brightness,
                      r.imageSurvey,
                      r.imageSurveyDefault,
                      r.lucumaAsterisms.map(_.targetId)
              )
            .collect:
              case (key, opts) if key === requestedKey => opts
            .lastOption
        )
        .handleError(_ => none)

    def updateAsterismPreferences(
      data: List[AsterismPreferencesUpdates.Data.ExploreAsterismPreferences]
    ): UserPreferences => UserPreferences =
      prefs =>
        data
          .sortBy(_.id)
          .foldLeft(prefs): (acc, r) =>
            toEntry(r.id,
                    r.fovRA,
                    r.fovDec,
                    r.viewOffsetP,
                    r.viewOffsetQ,
                    r.saturation,
                    r.brightness,
                    r.imageSurvey,
                    r.imageSurveyDefault,
                    r.lucumaAsterisms.map(_.targetId)
            ).fold(acc): (key, opts) =>
              UserPreferences.asterismPreferences.modify(_ + (key -> opts))(acc)

    def updateAladinPreferences[F[_]: MonadThrow](
      prefsId:    Option[Int],
      uid:        User.Id,
      targetId:   NonEmptyList[Target.Id],
      fovRA:      Option[Angle] = None,
      fovDec:     Option[Angle] = None,
      saturation: Option[Int] = None,
      brightness: Option[Int] = None,
      offset:     Option[Offset] = None,
      survey:     Option[(Option[ImageSurvey], Option[ImageSurvey])] = None
    )(using FetchClient[F, UserPreferencesDB]): F[Option[Int]] =
      AsterismUpsert[F]
        .execute(
          ExploreAsterismPreferencesInsertInput(
            id = prefsId.orIgnore,
            userId = uid.show.assign,
            brightness = brightness.orIgnore,
            saturation = saturation.orIgnore,
            fovRA = fovRA.map(_.toMicroarcseconds).orIgnore,
            fovDec = fovDec.map(_.toMicroarcseconds).orIgnore,
            viewOffsetP = offset.map(_.p.toAngle.toMicroarcseconds).orIgnore,
            viewOffsetQ = offset.map(_.q.toAngle.toMicroarcseconds).orIgnore,
            imageSurvey = survey.fold(Input.ignore)(_._1.orUnassign),
            imageSurveyDefault = survey.fold(Input.ignore)(_._2.orUnassign),
            lucumaAsterisms = LucumaAsterismArrRelInsertInput(
              data =
                targetId.map(t => LucumaAsterismInsertInput(targetId = t.toString.assign)).toList,
              onConflict = LucumaAsterismOnConflict(
                constraint = LucumaAsterismConstraint.LucumaAsterismPkey,
                update_columns = List(
                  LucumaAsterismUpdateColumn.TargetId.some
                ).flattenOption
              ).assign
            ).assign
          ),
          updateColumns = List(
            ExploreAsterismPreferencesUpdateColumn.FovRA.some.filter(_ => fovRA.isDefined),
            ExploreAsterismPreferencesUpdateColumn.FovDec.some.filter(_ => fovDec.isDefined),
            ExploreAsterismPreferencesUpdateColumn.Saturation.some.filter(_ =>
              saturation.isDefined
            ),
            ExploreAsterismPreferencesUpdateColumn.Brightness.some.filter(_ =>
              brightness.isDefined
            ),
            ExploreAsterismPreferencesUpdateColumn.ViewOffsetP.some.filter(_ => offset.isDefined),
            ExploreAsterismPreferencesUpdateColumn.ViewOffsetQ.some.filter(_ => offset.isDefined),
            ExploreAsterismPreferencesUpdateColumn.ImageSurvey.some.filter(_ => survey.isDefined),
            ExploreAsterismPreferencesUpdateColumn.ImageSurveyDefault.some.filter(_ =>
              survey.isDefined
            )
          ).flattenOption
        )
        .raiseGraphQLErrors
        .map(_.insertExploreAsterismPreferencesOne.map(_.id))
        .attempt
        .map(_.getOrElse(None))

  object TargetPreferences:
    def queryLineOfSightMotion[F[_]: MonadThrow](
      userId:   User.Id,
      targetId: Target.Id
    )(using FetchClient[F, UserPreferencesDB]): F[Option[LineOfSightMotion]] =
      TargetPreferencesQuery[F]
        .query(userId.show, targetId.show)
        .raiseGraphQLErrors
        .map(_.lucumaTargetByPk.map(_.lineOfSightMotion))
        .handleError(_ => none)

    def upsertLineOfSightMotion[F[_]: ApplicativeThrow](
      userId:            User.Id,
      targetId:          Target.Id,
      lineOfSightMotion: LineOfSightMotion
    )(using FetchClient[F, UserPreferencesDB]): F[Unit] =
      TargetPreferencesUpsert[F]
        .execute(
          LucumaTargetInsertInput(
            userId = userId.show.assign,
            targetId = targetId.show.assign,
            lineOfSightMotion = lineOfSightMotion.assign
          ),
          updateColumns = List(
            LucumaTargetUpdateColumn.LineOfSightMotion
          )
        )
        .attempt
        .void

  object FinderChartPreferences:
    // Gets the prefs for the itc plot
    def queryWithDefault[F[_]: MonadThrow](
      oid: Observation.Id,
      aid: Attachment.Id
    )(using FetchClient[F, UserPreferencesDB]): F[Transformation] =
      FinderChartTransformationQuery[F]
        .query(aid.show, oid.show)
        .raiseGraphQLErrors
        .map: r =>
          r.exploreFinderChartByPk.map: r =>
            Transformation(
              ChartOp.Rotate(r.rotate),
              ChartOp.ScaleX(r.scaleX.toDouble / 100),
              ChartOp.ScaleY(r.scaleY.toDouble / 100),
              ChartOp.FlipX(r.flipX),
              ChartOp.FlipY(r.flipY),
              ColorsInverted(r.inverted)
            )
        .handleError(_ => none)
        .map(_.getOrElse(Transformation.Default))

    def updateTransformation[F[_]: ApplicativeThrow](
      oid:       Observation.Id,
      aid:       Attachment.Id,
      transform: Transformation
    )(using FetchClient[F, UserPreferencesDB]): F[Unit] =
      FinderChartUpsert[F]
        .execute(
          observationId = oid.show,
          ExploreFinderChartInsertInput(
            attachmentId = aid.show.assign,
            flipX = transform.flipX.flip.assign,
            flipY = transform.flipY.flip.assign,
            rotate = transform.rotate.deg.assign,
            scaleX = (transform.scaleX.scale * 100).toInt.assign,
            scaleY = (transform.scaleY.scale * 100).toInt.assign,
            inverted = transform.inverted.value.assign
          )
        )
        .attempt
        .void

  object ObservationPreferences:
    def upsertPreferredTarget[F[_]: ApplicativeThrow](
      observationId:     Observation.Id,
      preferredTargetId: Option[Target.Id]
    )(using FetchClient[F, UserPreferencesDB]): F[Unit] =
      ObservationPreferencesUpsert[F]
        .execute(
          observationId = observationId.show,
          perferredTargetId = preferredTargetId.map(_.show).orUnassign
        )
        .attempt
        .void

  object ItcPlotPreferences:
    def updatePlotPreferences[F[_]: ApplicativeThrow](
      userId:         User.Id,
      itcChartType:   GraphType,
      itcDetailsOpen: PlotDetails
    )(using FetchClient[F, UserPreferencesDB]): F[Unit] =
      UserPreferencesItcPlotUpdate[F]
        .execute(
          userId = userId.show.assign,
          itcChartType = itcChartType,
          itcDetailsOpen = itcDetailsOpen.value
        )
        .attempt
        .void
  end ItcPlotPreferences

  object WavelengthUnitsPreference:
    def updateWavelengthUnits[F[_]: ApplicativeThrow](
      userId: User.Id,
      units:  WavelengthUnits
    )(using FetchClient[F, UserPreferencesDB]): F[Unit] =
      UserWavelengthUnitsUpdate[F]
        .execute(
          userId = userId.show.assign,
          wavelengthUnits = units.assign
        )
        .attempt
        .void
  end WavelengthUnitsPreference

  object ThemePreference:
    def updateTheme[F[_]: ApplicativeThrow](
      userId: User.Id,
      theme:  Theme
    )(using FetchClient[F, UserPreferencesDB]): F[Unit] =
      UserThemeUpdate[F]
        .execute(
          userId = userId.show.assign,
          theme = theme.assign
        )
        .attempt
        .void
  end ThemePreference

  object LogLevelPreference:
    def updateLogLevel[F[_]: ApplicativeThrow](
      userId:   User.Id,
      logLevel: LogLevel
    )(using FetchClient[F, UserPreferencesDB]): F[Unit] =
      UserLogLevelUpdate[F]
        .execute(
          userId = userId.show.assign,
          logLevel = logLevel.toString.toUpperCase.assign
        )
        .attempt
        .void
  end LogLevelPreference

  object LastOpenProgramsPreference:

    def setPrograms[F[_]: ApplicativeThrow](
      userId:   User.Id,
      programs: List[Program.Id]
    )(using FetchClient[F, UserPreferencesDB]): F[Unit] =
      UserLastOpenProgramsUpdate[F]
        .execute(
          userId = userId.show,
          lastOpenPrograms = programs.map(_.show).asJson
        )
        .attempt
        .void
  end LastOpenProgramsPreference

  object ElevationPlotPreference:
    def updatePlotPreferences[F[_]: ApplicativeThrow](
      userId:                               User.Id,
      range:                                PlotRange,
      time:                                 TimeDisplay,
      scheduling:                           Boolean,
      elevationPlotElevationVisible:        Visible,
      elevationPlotParallacticAngleVisible: Visible,
      elevationPlotSkyBrightnessVisible:    Visible,
      elevationPlotLunarElevationVisible:   Visible
    )(using FetchClient[F, UserPreferencesDB]): F[Unit] =
      UserPreferencesElevPlotUpdate[F]
        .execute(
          userId = userId.show.assign,
          elevationPlotRange = range,
          elevationPlotTime = time,
          elevationPlotScheduling = scheduling,
          elevationPlotElevationVisible = elevationPlotElevationVisible,
          elevationPlotParallacticAngleVisible = elevationPlotParallacticAngleVisible,
          elevationPlotSkyBrightnessVisible = elevationPlotSkyBrightnessVisible,
          elevationPlotLunarElevationVisible = elevationPlotLunarElevationVisible
        )
        .attempt
        .void
  end ElevationPlotPreference

  case class TableStore[F[_]: MonadThrow, TF](
    userId:  Option[User.Id],
    tableId: TableId
  )(using FetchClient[F, UserPreferencesDB], Logger[F])
      extends TableStateStore[F, TF]:

    // We do Js-level Json (de)serialization of TableState
    def load(): F[Option[TableState[TF]]] =
      userId
        .flatTraverse: uid =>
          TablePreferencesQuery[F]
            .query(userId = uid.show, tableId = tableId)
            .raiseGraphQLErrors
            .map(_.lucumaTablePreferencesByPk.map(_.preferences))
            .recoverWith: t =>
              Logger[F]
                .error(t)(s"Error loading table preferences for [$tableId]")
                .as(none)
            .flatMap:
              _.flatTraverse: json =>
                MonadThrow[F]
                  .catchNonFatal:
                    val state: TableState[TF] = TableState.fromJs[TF]:
                      JSON.parse(json.toString).asInstanceOf[raw.buildLibTypesMod.TableState]
                    val _                     = TablePreferences.fromState(state)
                    state
                  .redeemWith(
                    Logger[F]
                      .warn(_)(s"Discarding unreadable table preferences for [$tableId]")
                      .as(none),
                    _.some.pure[F]
                  )

    def save(state: TableState[TF]): F[Unit] =
      userId.traverse { uid =>
        TableColumnPreferencesUpsert[F]
          .execute(
            LucumaTablePreferencesInsertInput(
              userId = uid.show.assign,
              tableId = tableId.assign,
              preferences = parse(JSON.stringify(state.toJs)).toOption.orIgnore
            )
          )
          .attempt
      }.void
  end TableStore
