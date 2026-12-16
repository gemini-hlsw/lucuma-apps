// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.sequence

import cats.Endo
import cats.syntax.all.*
import crystal.react.View
import eu.timepit.refined.collection.NonEmpty
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.string.NonEmptyString
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.Flamingos2WindowCover
import lucuma.core.enums.GhostBinning
import lucuma.core.enums.GhostReadMode
import lucuma.core.enums.GmosAmpGain
import lucuma.core.enums.GmosAmpReadMode
import lucuma.core.enums.GnirsReadMode
import lucuma.core.enums.Instrument
import lucuma.core.enums.SequenceType
import lucuma.core.enums.StepGuideState
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.math.Wavelength
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.Step
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.ghost.GhostDetector
import lucuma.core.model.sequence.gmos.GmosNodAndShuffle
import lucuma.core.model.sequence.scorpio.ScorpioChannelConfig
import lucuma.core.optics.ValidWedge
import lucuma.core.syntax.validation.*
import lucuma.core.util.Display
import lucuma.core.util.Enumerated
import lucuma.core.util.TimeSpan
import lucuma.core.validation.InputValidWedge
import lucuma.react.common.*
import lucuma.react.primereact.Button
import lucuma.react.primereact.InputNumber
import lucuma.react.primereact.PrimeStyles
import lucuma.react.primereact.SelectItem
import lucuma.react.primereact.ToggleButton
import lucuma.react.primereact.Tooltip
import lucuma.react.primereact.TooltipOptions
import lucuma.react.primereact.tooltip.*
import lucuma.react.primereact.valueOption
import lucuma.react.syntax.*
import lucuma.react.table.*
import lucuma.refined.*
import lucuma.schemas.model.PeakPixel
import lucuma.ui.LucumaStyles
import lucuma.ui.display.given
import lucuma.ui.format.formatSN
import lucuma.ui.input.InputCodec
import lucuma.ui.input.toCodec
import lucuma.ui.primereact.*
import lucuma.ui.primereact.given
import lucuma.ui.syntax.all.*
import lucuma.ui.table.*
import lucuma.ui.table.ColumnSize.*
import monocle.Prism
import org.scalajs.dom

import SequenceRowFormatters.*

// `T` is the actual type of the table row, from which we extract an `R` using `getStep`.
// `D` is the `DynamicConfig`.
// `TM` is the type of the table meta.
// `CM` is the type of the column meta.
// `TF` is the type of the global filter.
class SequenceColumns[D, T, R <: SequenceRow[D], TM <: SequenceTableMeta[D], CM, TF](
  colDef:          ColumnDef.Applied[Expandable[HeaderOrRow[SequenceHeaderContext[D], T]], TM, CM, TF],
  getStepFromRow:  T => Option[R],
  getIndexFromRow: T => Option[StepIndex]
) extends SequenceEditRowHelpers[D, T, R, TM, CM, TF](getStepFromRow):

  private lazy val dragHandleCol: colDef.TypeFor[Boolean] =
    colDef(
      SequenceColumns.DragHandleColumnId,
      _.getStep.map(_.isFinished).getOrElse(true),
      header = "",
      cell = c =>
        for
          seqType <- c.getStep.flatMap(_.sequenceType)
          ctx     <- c.table.options.meta.map(_.editContexts.forSequenceType(seqType))
          if ctx.isEditing.get
        yield
          val isFinished: Boolean = c.value
          <.span(SequenceStyles.DragHandleCell)(
            SequenceIcons.GripDotsVertical.unless(isFinished)
          )
      ,
      enableResizing = false
    )

  private lazy val editControlsCol: colDef.TypeFor[Boolean] =
    colDef(
      SequenceColumns.EditControlsColumnId,
      _.getStep.map(_.isFinished).getOrElse(true),
      header = "",
      cell = c =>
        for
          seqType <- c.getStep.flatMap(_.sequenceType)
          ctx     <- c.table.options.meta.map(_.editContexts.forSequenceType(seqType))
          if ctx.isEditing.get
        yield
          val isFinished: Boolean = c.getStep.forall(_.isFinished)
          <.span(SequenceStyles.EditControlsCell)(
            Button(
              icon = SequenceIcons.Clone,
              clazz = SequenceStyles.CloneButton,
              onClick = c.getStep.foldMap(step => handleAllSeqTypesRowEditAsync(c)(cloneRow(step))),
              tooltip = "Clone Step",
              tooltipOptions = TooltipOptions.Top
            ).mini.compact,
            Button(
              icon = SequenceIcons.StepType.Dark,
              clazz = SequenceStyles.InsertDarkButton,
              onClick =
                c.getStep.foldMap(step => handleAllSeqTypesRowEditAsync(c)(insertDarkRow(step))),
              tooltip = "Insert Dark Step",
              tooltipOptions = TooltipOptions.Top
            ).mini.compact,
            Button(
              icon = SequenceIcons.Trash,
              clazz = SequenceStyles.DeleteButton,
              onClick = c.getFutureStep.foldMap(step => handleRowEdit(c)(deleteRow(step.stepId))),
              tooltip = "Remove Step",
              tooltipOptions = TooltipOptions.Top
            ).mini.compact.unless(isFinished)
          )
      ,
      enableResizing = false
    )

  private lazy val indexAndTypeCol: colDef.TypeFor[(Option[StepIndex], Option[StepTypeDisplay])] =
    colDef(
      SequenceColumns.IndexAndTypeColumnId,
      _.value.toOption
        .map(row => (getIndexFromRow(row), getStepFromRow(row).flatMap(_.stepTypeDisplay)))
        .getOrElse((none, none)),
      header = "Step",
      cell = c =>
        <.span(SequenceStyles.StepIndexCell)(
          <.span(SequenceStyles.StepIndexNumber)(c.value._1.map(_.value.value)),
          c.value._2.map(_.renderVdom)
        )
    )

  private lazy val exposureCol: colDef.TypeFor[Option[TimeSpan]] =
    colDef(
      SequenceColumns.ExposureColumnId,
      _.getStep.flatMap(_.exposureTime),
      header = _ => "Exp (sec)",
      cell = c =>
        val isFinished: Boolean = c.getStep.forall(_.isFinished)
        (c.value, c.getStep.flatMap(_.instrument))
          .mapN[VdomNode]: (v, i) =>
            if c.isRowEditing && !isFinished then
              InputNumber(
                id = s"exposure-${c.row.index}",
                value = v.toSeconds.toDouble,
                maxFractionDigits = i.exposureTimeFractionDigits,
                onValueChange = e =>
                  handleRowValueEdit(c)(exposureReplace):
                    e.valueOption.flatMap(d => TimeSpan.fromSeconds(BigDecimal(d)))
                ,
                clazz = SequenceStyles.SequenceInput
              )
            else i.formatExposureTime(v).value
    )

  private lazy val nodCyclesCol: colDef.TypeFor[Boolean] =
    colDef(
      SequenceColumns.NodCyclesColumnId,
      _.getStep.exists(_.nodsAndShuffles),
      header = "Cycles",
      cell = c => nodAndShuffle(c).map(_.shuffleCycles.value.toString)
    )

  private lazy val coaddsCol: colDef.TypeFor[Option[PosInt]] =
    colDef(
      SequenceColumns.CoaddsColumnId,
      _.getStep.flatMap(_.coadds),
      header = _ => "Coadds",
      cell = c =>
        val isFinished: Boolean = c.getStep.forall(_.isFinished)
        c.value.map[VdomNode]: v =>
          if c.isRowEditing && !isFinished then
            InputNumber(
              id = s"${SequenceColumns.CoaddsColumnId.value}-${c.row.index}",
              value = v.value.toDouble,
              min = 1,
              maxFractionDigits = 0,
              onValueChange = e =>
                handleRowValueEdit(c)(coaddsReplace):
                  e.valueOption.flatMap(d => PosInt.from(d.toInt).toOption)
              ,
              clazz = SequenceStyles.SequenceInput
            )
          else v.value.toString
    )

  private lazy val guideStateCol: colDef.TypeFor[Option[Boolean]] =
    colDef(
      SequenceColumns.GuideColumnId,
      _.getStep.map(_.hasGuiding),
      header = "",
      cell = c =>
        val isFinished: Boolean = c.getStep.forall(_.isFinished)
        if c.isRowEditing && !isFinished then
          c.value.map[VdomNode]: guiding =>
            ToggleButton(
              onIcon = SequenceIcons.Crosshairs.addClass(SequenceStyles.StepGuided),
              offIcon = SequenceIcons.Crosshairs.addClass(SequenceStyles.StepUnguided),
              onLabel = "",
              offLabel = "",
              tooltip = "Toggle Guiding",
              tooltipOptions = TooltipOptions.Top,
              text = true,
              clazz = PrimeStyles.ButtonIconOnly |+| SequenceStyles.GuidingToggle,
              checked = guiding,
              onChange = b =>
                handleRowValueEdit(c)(guidingReplace):
                  (if b then StepGuideState.Enabled else StepGuideState.Disabled).some
            ).mini.compact
        else
          c.value
            .filter(identity) // Only render on Some(true)
            .map(_ => SequenceIcons.Crosshairs.withClass(SequenceStyles.StepGuided))
    )

  private lazy val pOffsetCol: colDef.TypeFor[Option[Offset.P]] =
    colDef(
      SequenceColumns.PColumnId,
      _.getStep.flatMap(_.offset.map(_.p)),
      header = h => nodAHeader(h.table.options.meta, "p"),
      // Not editable in a step that nods and shuffles: its positions are taken from the static
      // config of the sequence, not from the step.
      cell = c =>
        nodAndShuffle(c).fold(
          offsetCell(c, SequenceColumns.PColumnId, pOffsetReplace)(_.toAngle,
                                                                   FormatOffsetP(_).value
          )
        )(ns => offsetValue(FormatOffsetP(ns.telescopeConfigA.offset.p).value).some)
    )

  private lazy val qOffsetCol: colDef.TypeFor[Option[Offset.Q]] =
    colDef(
      SequenceColumns.QColumnId,
      _.getStep.flatMap(_.offset.map(_.q)),
      header = h => nodAHeader(h.table.options.meta, "q"),
      // Not editable in a step that nods and shuffles: its positions are taken from the static
      // config of the sequence, not from the step.
      cell = c =>
        nodAndShuffle(c).fold(
          offsetCell(c, SequenceColumns.QColumnId, qOffsetReplace)(_.toAngle,
                                                                   FormatOffsetQ(_).value
          )
        )(ns => offsetValue(FormatOffsetQ(ns.telescopeConfigA.offset.q).value).some)
    )

  private lazy val nodBPOffsetCol: colDef.TypeFor[Boolean] =
    colDef(
      SequenceColumns.NodBPColumnId,
      _.getStep.exists(_.nodsAndShuffles),
      header = "p (B)",
      cell = c =>
        nodAndShuffle(c).map(ns => offsetValue(FormatOffsetP(ns.telescopeConfigB.offset.p).value))
    )

  private lazy val nodBQOffsetCol: colDef.TypeFor[Boolean] =
    colDef(
      SequenceColumns.NodBQColumnId,
      _.getStep.exists(_.nodsAndShuffles),
      header = "q (B)",
      cell = c =>
        nodAndShuffle(c).map(ns => offsetValue(FormatOffsetQ(ns.telescopeConfigB.offset.q).value))
    )

  // A step that nods and shuffles is taken at the nod positions of its sequence, not at an
  // offset of its own: the p and q columns show position A and two more columns, position B.
  // B goes first, since each cycle starts there (B, A, A, B).
  private def nodAndShuffle[A](c: CellContextType[A]): Option[GmosNodAndShuffle] =
    c.table.options.meta
      .flatMap(_.gmosNodAndShuffle)
      .filter(_ => c.getStep.exists(_.nodsAndShuffles))

  private def nodAHeader(meta: Option[TM], axis: String): String =
    if meta.exists(_.gmosNodAndShuffle.isDefined) then s"$axis (A)" else axis

  private def offsetValue(text: String): VdomNode =
    <.span(SequenceStyles.OffsetValue)(text)

  private def offsetCell[A](
    c:       CellContextType[Option[A]],
    colId:   ColumnId,
    replace: Step.Id => Angle => Endo[List[Atom[D]]]
  )(toAngle: A => Angle, format: A => String): Option[VdomNode] =
    val isFinished: Boolean = c.getStep.forall(_.isFinished)
    c.value.map[VdomNode]: v =>
      if c.isRowEditing && !isFinished then
        val angle: Angle = toAngle(v)
        FormInputTextView(
          id = NonEmptyString.unsafeFrom(s"${colId.value}-${c.row.index}"),
          value = View[Angle](
            angle,
            (mod, cb) =>
              val newAngle: Angle = mod(angle)
              handleRowValueEdit(c)(replace)(newAngle.some) >> cb(angle, newAngle)
          ),
          codec = SequenceColumns.OffsetArcsecondsCodec,
          groupClass = SequenceStyles.SequenceInput |+| SequenceStyles.OffsetInputGroup,
          inputClass = SequenceStyles.OffsetInput,
          units = "″"
        )
      else offsetValue(format(v))

  private lazy val wavelengthCol: colDef.TypeFor[Option[Wavelength]] =
    colDef(
      SequenceColumns.WavelengthColumnId,
      _.getStep.flatMap(_.wavelength),
      header = h =>
        val symbol: String =
          h.table.options.meta.fold(SequenceWavelengthFormat.Nanometers)(_.wavelengthFormat).symbol
        s"λ ($symbol)"
      ,
      cell = c =>
        val wvFormat: SequenceWavelengthFormat =
          c.table.options.meta.fold(SequenceWavelengthFormat.Nanometers)(_.wavelengthFormat)
        val isFinished: Boolean                =
          c.getStep.forall(_.isFinished)
        c.getStep.flatMap(_.gmosGratingWavelength) match
          case Some(wv) if c.isRowEditing && !isFinished =>
            FormInputTextView(
              id = NonEmptyString.unsafeFrom(
                s"${SequenceColumns.WavelengthColumnId.value}-${c.row.index}"
              ),
              value = View[Wavelength](
                wv,
                (mod, cb) =>
                  val newWv: Wavelength = mod(wv)
                  handleRowValueEdit(c)(gmosWavelengthReplace)(newWv.some) >> cb(wv, newWv)
              ),
              codec = wvFormat.codec,
              groupClass = SequenceStyles.SequenceInput,
              inputClass = SequenceStyles.OffsetInput
            ): VdomNode
          case _                                         =>
            c.value.map(wvFormat.display).orEmpty: VdomNode
    )

  private lazy val fpuCol: colDef.TypeFor[Option[String]] =
    colDef(
      SequenceColumns.FPUColumnId,
      _.getStep.flatMap(_.fpuName),
      header = _ => "FPU",
      cell = c =>
        val name = (for
          attachmentId <- c.getStep.flatMap(_.fpuCustomMaskAttachmentId)
          meta         <- c.table.options.meta
          maskName     <- meta.maskName(attachmentId)
        yield maskName.value).orElse(c.value).orEmpty
        c.getStep
          .flatMap(_.fpuMaskId)
          .fold[VdomNode](name): maskId =>
            <.span(name)
              .withTooltip(content = maskId, showDelay = 100, position = Tooltip.Position.Top)
    )

  private lazy val deckerCol: colDef.TypeFor[Option[String]] =
    colDef(
      SequenceColumns.DeckerColumnId,
      _.getStep.flatMap(_.deckerName),
      header = _ => "Decker",
      cell = c =>
        val shortName = c.value.orEmpty
        c.getStep
          .flatMap(_.deckerLongName)
          .fold[VdomNode](shortName): longName =>
            <.span(shortName)
              .withTooltip(content = longName, showDelay = 100, position = Tooltip.Position.Top)
    )

  private lazy val gratingCol: colDef.TypeFor[Option[String]] =
    colDef(
      SequenceColumns.GratingColumnId,
      _.getStep.flatMap(_.gratingName),
      header = "Grating",
      cell = _.value.orEmpty
    )

  private lazy val filterCol: colDef.TypeFor[Option[String]] =
    colDef(
      SequenceColumns.FilterColumnId,
      _.getStep.flatMap(_.filterName),
      header = "Filter",
      cell = _.value.orEmpty
    )

  private lazy val xBinCol: colDef.TypeFor[Option[String]] =
    colDef(
      SequenceColumns.XBinColumnId,
      _.getStep.flatMap(_.readoutXBin),
      header = _ => "Xbin",
      cell = _.value.orEmpty
    )

  private lazy val yBinCol: colDef.TypeFor[Option[String]] =
    colDef(
      SequenceColumns.YBinColumnId,
      _.getStep.flatMap(_.readoutYBin),
      header = _ => "Ybin",
      cell = _.value.orEmpty
    )

  private lazy val roiCol: colDef.TypeFor[Option[String]] =
    colDef(
      SequenceColumns.ROIColumnId,
      _.getStep.flatMap(_.roi),
      header = "ROI",
      cell = _.value.orEmpty
    )

  private lazy val snCol: colDef.TypeFor[Option[SignalToNoiseValue]] =
    colDef(
      SequenceColumns.SNColumnId,
      _.getStep.flatMap(_.signalToNoise),
      header = "S/N",
      cell = _.value
        .map[VdomNode]:
          case SignalToNoiseValue.Value(sn) => formatSN(sn)
          case SignalToNoiseValue.Saturated =>
            <.span(LucumaStyles.IndicatorFail |+| SequenceStyles.SaturatedCell)("Saturated")
        .getOrElse(EmptyVdom)
    )

  private lazy val peakCol: colDef.TypeFor[Option[PeakPixel]] =
    colDef(
      SequenceColumns.PeakColumnId,
      _.getStep.flatMap(_.peakPixel),
      header = "Peak",
      cell = _.value.fold(EmptyVdom): peak =>
        <.span(f"${peak.flux}%.0f e⁻")
          .withTooltip(
            content = f"${peak.adu}%,d ADU",
            showDelay = 100,
            position = Tooltip.Position.Top
          )
    )

  private lazy val readModeCol: colDef.TypeFor[Option[String]] =
    colDef(
      ColumnId("readMode"),
      _.getStep.flatMap(_.readMode),
      header = "Read Mode",
      cell = _.value.orEmpty
    )

  private lazy val windowCoverCol: colDef.TypeFor[Option[Option[Flamingos2WindowCover]]] =
    colDef(
      SequenceColumns.WindowCoverColumnId,
      _.getStep.flatMap(_.flamingos2WindowCover),
      header = "Window Cover",
      cell = c =>
        val isFinished: Boolean = c.getStep.forall(_.isFinished)
        c.value.map[VdomNode]: v =>
          if c.isRowEditing && !isFinished then
            EnumOptionalDropdown[Flamingos2WindowCover](
              id = NonEmptyString.unsafeFrom(
                s"${SequenceColumns.WindowCoverColumnId.value}-${c.row.index}"
              ),
              value = v,
              placeholder = "Auto",
              onChange = wc => handleRowValueEdit(c)(flamingos2WindowCoverReplace)(wc.some),
              clazz = SequenceStyles.SequenceDropdown,
              panelClass = SequenceStyles.SequenceDropdownPanel
            )
          else v.fold("Auto")(_.shortName)
    )

  private lazy val gnirsReadModeCol: colDef.TypeFor[Option[GnirsReadMode]] =
    compactEnumCol(
      SequenceColumns.ReadModeColumnId,
      _.gnirsReadMode,
      "Read Mode",
      gnirsReadModeReplace,
      _.shortName
    )

  private lazy val gmosReadModeCol: colDef.TypeFor[Option[(GmosAmpReadMode, GmosAmpGain)]] =
    colDef(
      SequenceColumns.ReadModeColumnId,
      _.getStep.flatMap(_.gmosReadMode),
      header = "Read Mode",
      cell = _.value.fold(EmptyVdom): (readMode, gain) =>
        // GmosAmpReadMode's shortName is lower case, so we use longName.
        <.span(s"${readMode.longName}, ${gain.shortName}")
          .withTooltip(
            content = s"${readMode.longName}, ${gain.shortName} Gain",
            showDelay = 100,
            position = Tooltip.Position.Top
          )
    )

  private lazy val gcalCol: colDef.TypeFor[Option[StepConfig.Gcal]] =
    colDef(
      SequenceColumns.GCalColumnId,
      _.getStep.flatMap(_.gcal),
      header = "GCal",
      cell = _.value.fold(EmptyVdom): gcal =>
        <.span(gcal.shortName)
          .withTooltip(
            content = gcal.longName,
            showDelay = 100,
            position = Tooltip.Position.Top
          )
    )

  private def ghostDetectorCols(
    getter:               SequenceRow[D] => Option[GhostDetector],
    exposureReplace:      Step.Id => TimeSpan => Endo[List[Atom[D]]],
    exposureCountReplace: Step.Id => PosInt => Endo[List[Atom[D]]],
    readModeReplace:      Step.Id => GhostReadMode => Endo[List[Atom[D]]],
    binningReplace:       Step.Id => GhostBinning => Endo[List[Atom[D]]],
    countId:              ColumnId,
    timeId:               ColumnId,
    readModeId:           ColumnId,
    binningId:            ColumnId
  ): List[colDef.TypeFor[?]] =
    List(
      colDef(
        countId,
        _.getStep.flatMap(getter(_).map(_.exposureCount)),
        header = _ => "Counts",
        cell = c =>
          val isFinished: Boolean = c.getStep.forall(_.isFinished)
          c.value.map[VdomNode]: v =>
            if c.isRowEditing && !isFinished then
              InputNumber(
                id = s"${countId.value}-${c.row.index}",
                value = v.value.toDouble,
                min = 1,
                maxFractionDigits = 0,
                onValueChange = e =>
                  handleRowValueEdit(c)(exposureCountReplace):
                    e.valueOption.flatMap(d => PosInt.from(d.toInt).toOption)
                ,
                clazz = SequenceStyles.SequenceInput
              )
            else v.value.toString
      ),
      colDef(
        timeId,
        _.getStep.flatMap(getter(_).map(_.exposureTime)),
        header = _ => "Exptime",
        cell = c =>
          val isFinished: Boolean = c.getStep.forall(_.isFinished)
          c.value.map[VdomNode]: v =>
            if c.isRowEditing && !isFinished then
              InputNumber(
                id = s"${timeId.value}-${c.row.index}",
                value = v.toSeconds.toDouble,
                maxFractionDigits = Instrument.Ghost.exposureTimeFractionDigits,
                onValueChange = e =>
                  handleRowValueEdit(c)(exposureReplace):
                    e.valueOption.flatMap(d => TimeSpan.fromSeconds(BigDecimal(d)))
                ,
                clazz = SequenceStyles.SequenceInput
              )
            else Instrument.Ghost.formatExposureTime(v).value
      ),
      compactEnumCol(readModeId,
                     getter(_).map(_.readMode),
                     "Readmode",
                     readModeReplace,
                     _.shortName
      ),
      compactEnumCol(
        binningId,
        getter(_).map(_.binning),
        "Binning",
        binningReplace,
        b => s"${b.spectralBinning} x ${b.spatialBinning}"
      )
    )

  // Enumerated settings are rendered compactly, so we don't use the `Display` labels, which
  // are too wide for these columns.
  private def compactEnumCol[A: Enumerated: Display](
    colId:     ColumnId,
    getter:    SequenceRow[D] => Option[A],
    colHeader: String,
    replace:   Step.Id => A => Endo[List[Atom[D]]],
    renderer:  A => String
  ): colDef.TypeFor[Option[A]] =
    colDef(
      colId,
      _.getStep.flatMap(getter),
      header = _ => colHeader,
      cell = c =>
        val isFinished: Boolean = c.getStep.forall(_.isFinished)
        c.value.map[VdomNode]: v =>
          if c.isRowEditing && !isFinished then
            EnumDropdown[A](
              id = NonEmptyString.unsafeFrom(s"${colId.value}-${c.row.index}"),
              value = v,
              onChange = a => handleRowValueEdit(c)(replace)(a.some),
              itemTemplate = (si: SelectItem[A]) => renderer(si.value),
              valueTemplate = (si: SelectItem[A]) => renderer(si.value),
              clazz = SequenceStyles.SequenceDropdown,
              panelClass = SequenceStyles.SequenceDropdownPanel
            )
          else renderer(v)
    )

  private lazy val ghostBlueGroupCol: colDef.Type =
    colDef.group(
      id = SequenceColumns.GhostBlueGroupColumnId,
      header = _ => <.span(LucumaStyles.GhostBlue)("Blue"),
      columns = ghostDetectorCols(
        _.ghostBlue,
        ghostBlueExposureReplace,
        ghostBlueExposureCountReplace,
        ghostBlueReadModeReplace,
        ghostBlueBinningReplace,
        SequenceColumns.GhostBlueExposureCountColumnId,
        SequenceColumns.GhostBlueExposureTimeColumnId,
        SequenceColumns.GhostBlueReadModeColumnId,
        SequenceColumns.GhostBlueBinningColumnId
      )
    )

  private lazy val ghostRedGroupCol: colDef.Type =
    colDef.group(
      id = SequenceColumns.GhostRedGroupColumnId,
      header = _ => <.span(LucumaStyles.GhostRed)("Red"),
      columns = ghostDetectorCols(
        _.ghostRed,
        ghostRedExposureReplace,
        ghostRedExposureCountReplace,
        ghostRedReadModeReplace,
        ghostRedBinningReplace,
        SequenceColumns.GhostRedExposureCountColumnId,
        SequenceColumns.GhostRedExposureTimeColumnId,
        SequenceColumns.GhostRedReadModeColumnId,
        SequenceColumns.GhostRedBinningColumnId
      )
    )

  private lazy val ghostResolutionCol: colDef.TypeFor[Boolean] =
    colDef(
      SequenceColumns.GhostResolutionColumnId,
      _.getStep.isDefined,
      header = "Resolution",
      cell = c =>
        c.table.options.meta
          .flatMap(_.ghostResolutionMode)
          .filter(_ => c.value)
          .map(_.shortName)
          .orEmpty
    )

  private lazy val gnirsWellDepthCol: colDef.TypeFor[Boolean] =
    colDef(
      SequenceColumns.GnirsWellDepthColumnId,
      _.getStep.isDefined,
      header = "Well Depth",
      cell = c =>
        c.table.options.meta
          .flatMap(_.gnirsWellDepth)
          .filter(_ => c.value)
          .map(_.shortName)
          .orEmpty
    )

  private def scorpioChannelGroupCol(
    groupId: ColumnId,
    label:   String,
    style:   Css,
    getter:  SequenceRow[D] => Option[ScorpioChannelConfig.Vis],
    countId: ColumnId,
    timeId:  ColumnId
  ): colDef.Type =
    colDef.group(
      id = groupId,
      header = _ => <.span(style)(label),
      columns = List(
        colDef(
          countId,
          _.getStep.flatMap(getter(_).map(_.exposureCount.value)),
          header = _ => "Counts",
          cell = _.value.map(_.toString).orEmpty
        ),
        colDef(
          timeId,
          _.getStep.flatMap(getter(_).map(_.exposureTime)),
          header = _ => "Exptime",
          cell = _.value.map(Instrument.Scorpio.formatExposureTime(_).value).orEmpty
        )
      )
    )

  private lazy val scorpioChannelGroupCols: List[colDef.Type] =
    List(
      scorpioChannelGroupCol(
        SequenceColumns.ScorpioGGroupColumnId,
        "g",
        LucumaStyles.ScorpioG,
        _.scorpioG,
        SequenceColumns.ScorpioGExposureCountColumnId,
        SequenceColumns.ScorpioGExposureTimeColumnId
      ),
      scorpioChannelGroupCol(
        SequenceColumns.ScorpioRGroupColumnId,
        "r",
        LucumaStyles.ScorpioR,
        _.scorpioR,
        SequenceColumns.ScorpioRExposureCountColumnId,
        SequenceColumns.ScorpioRExposureTimeColumnId
      ),
      scorpioChannelGroupCol(
        SequenceColumns.ScorpioIGroupColumnId,
        "i",
        LucumaStyles.ScorpioI,
        _.scorpioI,
        SequenceColumns.ScorpioIExposureCountColumnId,
        SequenceColumns.ScorpioIExposureTimeColumnId
      ),
      scorpioChannelGroupCol(
        SequenceColumns.ScorpioZGroupColumnId,
        "z",
        LucumaStyles.ScorpioZ,
        _.scorpioZ,
        SequenceColumns.ScorpioZExposureCountColumnId,
        SequenceColumns.ScorpioZExposureTimeColumnId
      )
    )

  private lazy val fowlerCol: colDef.TypeFor[Option[String]] =
    colDef(
      SequenceColumns.FowlerSamplesColumnId,
      _.getStep.flatMap(_.fowlerSamples),
      header = "Fowler samples",
      cell = _.value.orEmpty
    )

  lazy val ForGmos: List[colDef.TypeFor[?]] =
    List(
      dragHandleCol,
      editControlsCol,
      indexAndTypeCol,
      exposureCol,
      nodCyclesCol,
      guideStateCol,
      nodBPOffsetCol,
      nodBQOffsetCol,
      pOffsetCol,
      qOffsetCol,
      wavelengthCol,
      fpuCol,
      gratingCol,
      filterCol,
      xBinCol,
      yBinCol,
      gmosReadModeCol,
      roiCol,
      gcalCol,
      peakCol,
      snCol
    )

  lazy val ForFlamingos2: List[colDef.TypeFor[?]] =
    List(
      dragHandleCol,
      editControlsCol,
      indexAndTypeCol,
      exposureCol,
      guideStateCol,
      pOffsetCol,
      qOffsetCol,
      wavelengthCol,
      fpuCol,
      gratingCol,
      filterCol,
      readModeCol,
      windowCoverCol,
      gcalCol,
      peakCol,
      snCol
    )

  lazy val ForIgrins2: List[colDef.TypeFor[?]] =
    List(
      dragHandleCol,
      editControlsCol,
      indexAndTypeCol,
      exposureCol,
      fowlerCol,
      guideStateCol,
      pOffsetCol,
      qOffsetCol,
      gcalCol,
      peakCol,
      snCol
    )

  lazy val ForGhost: List[colDef.Type] =
    List[colDef.Type](dragHandleCol,
                      editControlsCol,
                      indexAndTypeCol,
                      guideStateCol,
                      pOffsetCol,
                      qOffsetCol,
                      ghostResolutionCol
    ) ++
      List(ghostBlueGroupCol, ghostRedGroupCol)

  lazy val ForScorpio: List[colDef.Type] =
    List[colDef.Type](
      indexAndTypeCol,
      guideStateCol,
      pOffsetCol,
      qOffsetCol,
      fpuCol
    ) ++ scorpioChannelGroupCols

  lazy val ForGnirs: List[colDef.TypeFor[?]] =
    List(
      dragHandleCol,
      editControlsCol,
      indexAndTypeCol,
      exposureCol,
      coaddsCol,
      guideStateCol,
      pOffsetCol,
      qOffsetCol,
      wavelengthCol,
      fpuCol,
      deckerCol,
      gratingCol,
      filterCol,
      gnirsReadModeCol,
      gnirsWellDepthCol,
      gcalCol,
      peakCol,
      snCol
    )

  def apply(instrument: Instrument): List[colDef.Type] =
    instrument match
      case Instrument.GmosNorth | Instrument.GmosSouth => ForGmos
      case Instrument.Flamingos2                       => ForFlamingos2
      case Instrument.Gnirs                            => ForGnirs
      case Instrument.Igrins2                          => ForIgrins2
      case Instrument.Ghost                            => ForGhost
      case Instrument.Scorpio                          => ForScorpio
      case _                                           => throw new Exception(s"Unimplemented instrument: $instrument")

object SequenceColumns:

  private val decimalArcsecondsPrism: Prism[BigDecimal, Angle] =
    Prism[BigDecimal, Angle](Angle.signedDecimalArcseconds.reverseGet(_).some)(
      Angle.signedDecimalArcseconds.get
    )

  private[sequence] val DecimalArcsecondsValidWedge: InputValidWedge[Angle] =
    InputValidWedge
      .roundedBigDecimal(2.refined)
      .andThen(
        ValidWedge
          .fromPrism(decimalArcsecondsPrism, _ => "Invalid Angle".refined[NonEmpty])
          .toErrorsValidWedge
      )

  private[sequence] val OffsetArcsecondsCodec: InputCodec[Angle] =
    DecimalArcsecondsValidWedge.toCodec.withDecimalMask(2, integerDigits = 5.some)

  val DragHandleColumnId: ColumnId    = ColumnId("dragHandle")
  val EditControlsColumnId: ColumnId  = ColumnId("editControls")
  val IndexAndTypeColumnId: ColumnId  = ColumnId("stepType")
  val ExposureColumnId: ColumnId      = ColumnId("exposure")
  val CoaddsColumnId: ColumnId        = ColumnId("coadds")
  val GuideColumnId: ColumnId         = ColumnId("guide")
  val PColumnId: ColumnId             = ColumnId("p")
  val NodCyclesColumnId: ColumnId     = ColumnId("nodCycles")
  val NodBPColumnId: ColumnId         = ColumnId("nodBP")
  val NodBQColumnId: ColumnId         = ColumnId("nodBQ")
  val QColumnId: ColumnId             = ColumnId("q")
  val WavelengthColumnId: ColumnId    = ColumnId("lambda")
  val FPUColumnId: ColumnId           = ColumnId("fpu")
  val DeckerColumnId: ColumnId        = ColumnId("decker")
  val GratingColumnId: ColumnId       = ColumnId("grating")
  val FilterColumnId: ColumnId        = ColumnId("filter")
  val XBinColumnId: ColumnId          = ColumnId("xbin")
  val YBinColumnId: ColumnId          = ColumnId("ybin")
  val ROIColumnId: ColumnId           = ColumnId("roi")
  val ReadModeColumnId: ColumnId      = ColumnId("readMode")
  val WindowCoverColumnId: ColumnId   = ColumnId("windowCover")
  val GCalColumnId: ColumnId          = ColumnId("gcal")
  val FowlerSamplesColumnId: ColumnId = ColumnId("fowlerSamples")
  val SNColumnId: ColumnId            = ColumnId("sn")
  val PeakColumnId: ColumnId          = ColumnId("peak")

  val GnirsWellDepthColumnId: ColumnId = ColumnId("gnirsWellDepth")

  val GhostResolutionColumnId: ColumnId        = ColumnId("ghostResolution")
  val GhostBlueGroupColumnId: ColumnId         = ColumnId("ghostBlueGroup")
  val GhostRedGroupColumnId: ColumnId          = ColumnId("ghostRedGroup")
  val GhostRedExposureCountColumnId: ColumnId  = ColumnId("ghostRedExposureCount")
  val GhostRedExposureTimeColumnId: ColumnId   = ColumnId("ghostRedExposureTime")
  val GhostRedReadModeColumnId: ColumnId       = ColumnId("ghostRedReadMode")
  val GhostRedBinningColumnId: ColumnId        = ColumnId("ghostRedBinning")
  val GhostBlueExposureCountColumnId: ColumnId = ColumnId("ghostBlueExposureCount")
  val GhostBlueExposureTimeColumnId: ColumnId  = ColumnId("ghostBlueExposureTime")
  val GhostBlueReadModeColumnId: ColumnId      = ColumnId("ghostBlueReadMode")
  val GhostBlueBinningColumnId: ColumnId       = ColumnId("ghostBlueBinning")

  val ScorpioGGroupColumnId: ColumnId         = ColumnId("scorpioGGroup")
  val ScorpioRGroupColumnId: ColumnId         = ColumnId("scorpioRGroup")
  val ScorpioIGroupColumnId: ColumnId         = ColumnId("scorpioIGroup")
  val ScorpioZGroupColumnId: ColumnId         = ColumnId("scorpioZGroup")
  val ScorpioGExposureCountColumnId: ColumnId = ColumnId("scorpioGExposureCount")
  val ScorpioGExposureTimeColumnId: ColumnId  = ColumnId("scorpioGExposureTime")
  val ScorpioRExposureCountColumnId: ColumnId = ColumnId("scorpioRExposureCount")
  val ScorpioRExposureTimeColumnId: ColumnId  = ColumnId("scorpioRExposureTime")
  val ScorpioIExposureCountColumnId: ColumnId = ColumnId("scorpioIExposureCount")
  val ScorpioIExposureTimeColumnId: ColumnId  = ColumnId("scorpioIExposureTime")
  val ScorpioZExposureCountColumnId: ColumnId = ColumnId("scorpioZExposureCount")
  val ScorpioZExposureTimeColumnId: ColumnId  = ColumnId("scorpioZExposureTime")

  // Columns absent from this map show for every profile. Daytime calibrations have no offsets
  // and are the only sequences where the window cover, the GHOST resolution and the GNIRS well
  // depth are set by hand; roles without ITC have no S/N or peak.
  private val ColumnRules: Map[ColumnId, SequenceColumnProfile => Boolean] = Map(
    PColumnId               -> (_.kind === SequenceKind.Science),
    QColumnId               -> (_.kind === SequenceKind.Science),
    NodBPColumnId           -> (_.kind === SequenceKind.Science),
    NodBQColumnId           -> (_.kind === SequenceKind.Science),
    WindowCoverColumnId     -> (_.kind === SequenceKind.Calibration),
    GhostResolutionColumnId -> (_.kind === SequenceKind.Calibration),
    GnirsWellDepthColumnId  -> (_.kind === SequenceKind.Calibration),
    SNColumnId              -> (_.hasItc),
    PeakColumnId            -> (_.hasItc)
  )

  def hiddenColumns(profile: SequenceColumnProfile): Set[ColumnId] =
    ColumnRules.filterNot(_._2(profile)).keySet

  // Hidden when no row has a value, e.g. a sequence made only of biases or darks.
  private val HideWhenEmptyColumns: Map[ColumnId, SequenceRow[?] => Option[Any]] = Map(
    WavelengthColumnId -> (_.wavelength),
    FPUColumnId        -> (_.fpuName),
    GratingColumnId    -> (_.gratingName),
    FilterColumnId     -> (_.filterName)
  )

  // Shown only for nod & shuffle sequences.
  private val NodAndShuffleColumns: Set[ColumnId] =
    Set(NodCyclesColumnId, NodBPColumnId, NodBQColumnId)

  def emptyColumns(rows: List[SequenceRow[?]], isNodAndShuffle: Boolean): Set[ColumnId] =
    val withoutValues: Set[ColumnId] =
      if rows.isEmpty then Set.empty
      else HideWhenEmptyColumns.filter((_, value) => rows.forall(value(_).isEmpty)).keySet
    if isNodAndShuffle then withoutValues else withoutValues ++ NodAndShuffleColumns

  object BaseColumnSizes {
    // Present for editable instruments.
    private val EditColumnSizes: Map[ColumnId, ColumnSize] = Map(
      DragHandleColumnId   -> FixedSize(25.toPx),
      EditControlsColumnId -> FixedSize(75.toPx)
    )

    // Fits the width that the styles reserve for an offset, plus the cell padding.
    private val OffsetColumnSize: ColumnSize = FixedSize(79.toPx)

    // Columns present in every instrument table.
    private val CommonColumnSizes: Map[ColumnId, ColumnSize] = Map(
      IndexAndTypeColumnId -> FixedSize(70.toPx),
      GuideColumnId        -> FixedSize(36.toPx),
      PColumnId            -> OffsetColumnSize,
      QColumnId            -> OffsetColumnSize
    )

    // GMOS, Flamingos2 shared columns
    private val SpectroscopyColumnSizes: Map[ColumnId, ColumnSize] = Map(
      ExposureColumnId   -> Resizable(77.toPx, min = 77.toPx, max = 130.toPx),
      WavelengthColumnId -> Resizable(75.toPx, min = 75.toPx, max = 130.toPx),
      FPUColumnId        -> Resizable(132.toPx, min = 132.toPx),
      GratingColumnId    -> Resizable(120.toPx, min = 120.toPx),
      FilterColumnId     -> Resizable(90.toPx, min = 90.toPx),
      GCalColumnId       -> Resizable(180.toPx, min = 120.toPx, max = 350.toPx),
      SNColumnId         -> Resizable(75.toPx, min = 75.toPx, max = 130.toPx),
      PeakColumnId       -> Resizable(85.toPx, min = 85.toPx, max = 130.toPx)
    )

    val ForGmos: Map[ColumnId, ColumnSize] =
      CommonColumnSizes ++ SpectroscopyColumnSizes ++ Map(
        NodCyclesColumnId -> FixedSize(60.toPx),
        NodBPColumnId     -> OffsetColumnSize,
        NodBQColumnId     -> OffsetColumnSize,
        XBinColumnId      -> FixedSize(60.toPx),
        YBinColumnId      -> FixedSize(60.toPx),
        ROIColumnId       -> Resizable(75.toPx, min = 75.toPx),
        ReadModeColumnId  -> Resizable(85.toPx, min = 75.toPx, max = 130.toPx)
      )

    val ForFlamingos2: Map[ColumnId, ColumnSize] =
      CommonColumnSizes ++ SpectroscopyColumnSizes ++ Map(
        ReadModeColumnId    -> Resizable(75.toPx, min = 75.toPx),
        WindowCoverColumnId -> Resizable(70.toPx, min = 60.toPx)
      )

    val ForIgrins2: Map[ColumnId, ColumnSize] =
      CommonColumnSizes ++ Map(
        ExposureColumnId      -> Resizable(77.toPx, min = 77.toPx),
        FowlerSamplesColumnId -> Resizable(120.toPx, min = 90.toPx),
        GCalColumnId          -> Resizable(180.toPx, min = 120.toPx, max = 350.toPx),
        SNColumnId            -> Resizable(75.toPx, min = 75.toPx),
        PeakColumnId          -> Resizable(85.toPx, min = 85.toPx)
      )

    val ForGnirs: Map[ColumnId, ColumnSize] =
      CommonColumnSizes ++ SpectroscopyColumnSizes ++ Map(
        ExposureColumnId       -> Resizable(77.toPx, min = 77.toPx, max = 130.toPx),
        CoaddsColumnId         -> Resizable(60.toPx, min = 50.toPx, max = 70.toPx),
        FPUColumnId            -> Resizable(130.toPx, min = 130.toPx),
        DeckerColumnId         -> Resizable(120.toPx, min = 100.toPx),
        GratingColumnId        -> Resizable(50.toPx, min = 50.toPx, max = 70.toPx),
        FilterColumnId         -> Resizable(50.toPx, min = 30.toPx, max = 70.toPx),
        ReadModeColumnId       -> Resizable(120.toPx, min = 100.toPx, max = 160.toPx),
        GnirsWellDepthColumnId -> FixedSize(90.toPx),
        GCalColumnId           -> Resizable(180.toPx, min = 120.toPx, max = 350.toPx),
        SNColumnId             -> Resizable(75.toPx, min = 75.toPx, max = 130.toPx)
      )

    val ForGhost: Map[ColumnId, ColumnSize] =
      CommonColumnSizes ++ Map(
        GhostResolutionColumnId        -> FixedSize(90.toPx),
        GhostBlueGroupColumnId         -> Resizable(287.toPx, min = 240.toPx, max = 410.toPx),
        GhostRedGroupColumnId          -> Resizable(287.toPx, min = 240.toPx, max = 410.toPx),
        GhostRedExposureCountColumnId  -> Resizable(50.toPx, min = 40.toPx, max = 70.toPx),
        GhostRedExposureTimeColumnId   -> Resizable(77.toPx, min = 77.toPx, max = 130.toPx),
        GhostRedReadModeColumnId       -> FixedSize(80.toPx),
        GhostRedBinningColumnId        -> FixedSize(80.toPx),
        GhostBlueExposureCountColumnId -> Resizable(50.toPx, min = 40.toPx, max = 70.toPx),
        GhostBlueExposureTimeColumnId  -> Resizable(77.toPx, min = 77.toPx, max = 130.toPx),
        GhostBlueReadModeColumnId      -> FixedSize(80.toPx),
        GhostBlueBinningColumnId       -> FixedSize(80.toPx)
      )

    private def scorpioChannelSizes(
      groupId: ColumnId,
      countId: ColumnId,
      timeId:  ColumnId
    ): Map[ColumnId, ColumnSize] =
      Map(
        // A group's width is the sum of its leaves; a nonzero size here steals width from them.
        groupId -> FixedSize(0.toPx),
        countId -> Resizable(50.toPx, min = 40.toPx),
        timeId  -> Resizable(77.toPx, min = 77.toPx)
      )

    val ForScorpio: Map[ColumnId, ColumnSize] =
      CommonColumnSizes ++ Map(
        FPUColumnId -> Resizable(60.toPx, min = 50.toPx, max = 100.toPx)
      ) ++
        scorpioChannelSizes(ScorpioGGroupColumnId,
                            ScorpioGExposureCountColumnId,
                            ScorpioGExposureTimeColumnId
        ) ++
        scorpioChannelSizes(ScorpioRGroupColumnId,
                            ScorpioRExposureCountColumnId,
                            ScorpioRExposureTimeColumnId
        ) ++
        scorpioChannelSizes(ScorpioIGroupColumnId,
                            ScorpioIExposureCountColumnId,
                            ScorpioIExposureTimeColumnId
        ) ++
        scorpioChannelSizes(ScorpioZGroupColumnId,
                            ScorpioZExposureCountColumnId,
                            ScorpioZExposureTimeColumnId
        )

    def apply(instrument: Instrument): Map[ColumnId, ColumnSize] =
      val instrumentCols =
        instrument match
          case Instrument.GmosNorth | Instrument.GmosSouth => ForGmos
          case Instrument.Flamingos2                       => ForFlamingos2
          case Instrument.Gnirs                            => ForGnirs
          case Instrument.Igrins2                          => ForIgrins2
          case Instrument.Ghost                            => ForGhost
          case Instrument.Scorpio                          => ForScorpio
          case _                                           => throw new Exception(s"Unimplemented instrument: $instrument")
      if instrument.isSequenceEditable then EditColumnSizes ++ instrumentCols else instrumentCols
  }

  // The order in which they are removed by overflow. The ones at the beginning go first.
  // Missing columns are not removed by overflow. (We declare them in reverse order)
  object BaseColumnPriorities {
    val ForGmos: List[ColumnId] = List(
      PColumnId,
      QColumnId,
      NodBPColumnId,
      NodBQColumnId,
      GuideColumnId,
      NodCyclesColumnId,
      ExposureColumnId,
      PeakColumnId,
      SNColumnId,
      ROIColumnId,
      ReadModeColumnId,
      FilterColumnId,
      GratingColumnId,
      FPUColumnId,
      XBinColumnId,
      YBinColumnId,
      GCalColumnId
    ).reverse

    val ForFlamingos2: List[ColumnId] = List(
      PColumnId,
      QColumnId,
      GuideColumnId,
      ExposureColumnId,
      PeakColumnId,
      SNColumnId,
      WindowCoverColumnId,
      FilterColumnId,
      GratingColumnId,
      FPUColumnId,
      GCalColumnId
    ).reverse

    val ForIgrins2: List[ColumnId] = List(
      PColumnId,
      QColumnId,
      GuideColumnId,
      FowlerSamplesColumnId,
      ExposureColumnId,
      PeakColumnId,
      SNColumnId,
      GCalColumnId
    ).reverse

    val ForGhost: List[ColumnId] = List(
      PColumnId,
      QColumnId,
      GuideColumnId
    ).reverse

    val ForScorpio: List[ColumnId] = List(
      PColumnId,
      QColumnId,
      GuideColumnId,
      FPUColumnId
    ).reverse

    // Exposure and Coadds are editable fields for GNIRS, so we keep them undroppable
    val ForGnirs: List[ColumnId] = List(
      PColumnId,
      QColumnId,
      GuideColumnId,
      PeakColumnId,
      SNColumnId,
      FilterColumnId,
      FPUColumnId,
      GCalColumnId
    ).reverse

    // Daytime calibrations are all about the GCal config, so it is never dropped for them.
    def apply(instrument: Instrument, kind: SequenceKind): List[ColumnId] =
      val base = instrument match
        case Instrument.GmosNorth | Instrument.GmosSouth => ForGmos
        case Instrument.Flamingos2                       => ForFlamingos2
        case Instrument.Gnirs                            => ForGnirs
        case Instrument.Igrins2                          => ForIgrins2
        case Instrument.Ghost                            => ForGhost
        case Instrument.Scorpio                          => ForScorpio
        case _                                           => throw new Exception(s"Unimplemented instrument: $instrument")
      kind match
        case SequenceKind.Calibration => base.filterNot(_ == GCalColumnId)
        case SequenceKind.Science     => base
  }

  def headerCell[D, T, R, TM <: SequenceTableMeta[D], CM, TF](
    colId:  ColumnId,
    colDef: ColumnDef.Applied[Expandable[HeaderOrRow[SequenceHeaderContext[D], T]], TM, CM, TF]
  ): colDef.TypeFor[Option[HeaderRow[SequenceHeaderContext[D]]]] =
    colDef(
      colId,
      _.value.left.toOption,
      header = "",
      cell = cell =>
        (cell.value, cell.table.options.meta)
          .mapN: (headerRow, meta) =>
            <.span(
              SequenceStyles.TableHeader,
              SequenceStyles.TableHeaderNested.when(cell.row.depth > 0),
              TagMod(
                SequenceStyles.TableHeaderExpandable,
                // Ignores clicks from header buttons (marked with preventDefault so they still
                // reach the window and dismiss overlay panels) and from a panel's portal.
                ^.onClick ==> { (e: ReactMouseEventFromHtml) =>
                  val isOwnClick: Boolean =
                    !e.defaultPrevented && e.currentTarget.contains(e.target.asInstanceOf[dom.Node])
                  Callback.when(isOwnClick):
                    e.stopPropagationCB >> cell.row.getToggleExpandedHandler()
                },
                <.span(
                  TableStyles.ExpanderChevron,
                  TableStyles.ExpanderChevronOpen.when(cell.row.getIsExpanded())
                )(TableIcons.ChevronRight)
              ).when(cell.row.getCanExpand() && headerRow.collapsible),
              // A static marker in place of the chevron, keeping the content aligned: the row's
              // own icon, or "always open" for a non-collapsible group.
              headerRow.iconOverride
                .orElse:
                  Option.when[VdomNode](cell.row.getCanExpand() && !headerRow.collapsible):
                    TableIcons.Asterisk
                .map(icon => <.span(TableStyles.ExpanderChevron)(icon)),
              <.span(SequenceStyles.TableHeaderContent)(
                headerRow.content(
                  SequenceHeaderContext(
                    meta.editContexts,
                    visitRunButtons(cell.row, cell.table).when(cell.row.getIsExpanded()),
                    meta.datasetQaBulkEdit
                  )
                )
              )
            ),
      enableResizing = false
    )

  // Buttons to expand or collapse the runs of a visit, for header rows whose sub-rows are runs.
  private def visitRunButtons[T, TM, CM, TF](
    row:   Row[T, TM, CM, TF],
    table: Table[T, TM, CM, TF]
  ): TagMod =
    val runRows: List[(Row[T, TM, CM, TF], SequenceType)] =
      row.subRows.flatMap(subRow => VisitRunRowId.sequenceType(subRow.id).tupleLeft(subRow))

    val runs: List[(RowId, SequenceType)] = runRows.map((runRow, runType) => runRow.id -> runType)

    val allRunsCollapsed: Boolean = runRows.forall(!_._1.getIsExpanded())

    def setRuns(sequenceType: Option[SequenceType], expanded: Boolean): Callback =
      table.modExpanded:
        case Expanded.AllRows    => Expanded.AllRows
        case Expanded.Rows(rows) =>
          Expanded.Rows(
            rows ++ runs.collect:
              case (rowId, runType) if sequenceType.forall(_ === runType) => rowId -> expanded
          )

    <.span(SequenceStyles.VisitRunButtons)(
      Button(
        icon = SequenceIcons.Plus,
        label = "Acq",
        onClickE = e => e.preventDefaultCB >> setRuns(SequenceType.Acquisition.some, true)
      ).mini.veryCompact,
      Button(
        icon = SequenceIcons.Plus,
        label = "Sci",
        onClickE = e => e.preventDefaultCB >> setRuns(SequenceType.Science.some, true)
      ).mini.veryCompact,
      Button(
        icon = SequenceIcons.Minus,
        label = "All",
        disabled = allRunsCollapsed,
        onClickE = e => e.preventDefaultCB >> setRuns(none, false)
      ).mini.veryCompact
    ).when(runs.nonEmpty)
