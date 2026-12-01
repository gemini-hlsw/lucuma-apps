// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config

import cats.Eq
import cats.data.NonEmptyList
import cats.data.NonEmptySet
import cats.syntax.all.*
import crystal.react.View
import eu.timepit.refined.cats.given
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.string.NonEmptyString
import explore.Icons
import explore.components.ui.ExploreStyles
import explore.model.DaytimeCalibrationSets
import explore.model.GmosDaytimeSetup
import explore.model.display.given
import explore.model.enums.WavelengthUnits
import explore.model.formats
import explore.model.inputCodecs
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.CalibrationSetType
import lucuma.core.enums.GcalArc
import lucuma.core.enums.GcalContinuum
import lucuma.core.enums.Instrument
import lucuma.core.math.Wavelength
import lucuma.core.model.sequence.StepConfig
import lucuma.core.util.Display
import lucuma.core.util.Enumerated
import lucuma.core.util.TimeSpan
import lucuma.react.common.ReactFnProps
import lucuma.react.floatingui.syntax.*
import lucuma.react.primereact.Button
import lucuma.react.syntax.*
import lucuma.react.table.*
import lucuma.schemas.model.DaytimeCalibrationSet
import lucuma.schemas.model.DaytimeCalibrationSetup
import lucuma.ui.dnd.*
import lucuma.ui.input.InputCodec
import lucuma.ui.input.toCodec
import lucuma.ui.primereact.*
import lucuma.ui.primereact.given
import lucuma.ui.reusability.given
import lucuma.ui.sequence.SequenceIcons
import lucuma.ui.sequence.SequenceStyles
import lucuma.ui.syntax.all.given
import lucuma.ui.table.*
import lucuma.ui.table.hooks.*
import monocle.Lens
import monocle.Optional

import scala.collection.immutable.SortedSet
import scala.scalajs.js.JSConverters.*

/**
 * The Daytime Calibration Sets of a daytime calibration, one editable row per set, styled and
 * reordered like the sequence table.
 */
case class DaytimeCalibrationSetsTable(
  instrument: Instrument,
  setsView:   View[List[DaytimeCalibrationSet]],
  editable:   Boolean,
  isStaff:    Boolean,
  masks:      Option[DaytimeFpuColumn.Masks],
  units:      WavelengthUnits,
  loading:    Boolean = false
) extends ReactFnProps(DaytimeCalibrationSetsTable.component)

object DaytimeCalibrationSetsTable:
  import DaytimeCalibrationSets.*

  private given Reusability[DaytimeCalibrationSet]          = Reusability.byEq
  private given Reusability[Option[DaytimeFpuColumn.Masks]] = Reusability.byEq

  private[config] type Row = (DaytimeCalibrationSet, Int)

  private[config] val ColDef = ColumnDef[Row]

  // Not exposed by the MultiSelect binding; reaches PrimeReact as a raw prop.
  private val SelectAllLabel = VdomAttr("selectAllLabel")

  private val DragHandleColumnId: ColumnId        = ColumnId("dragHandle")
  private val KindColumnId: ColumnId              = ColumnId("kind")
  private val CountColumnId: ColumnId             = ColumnId("count")
  private val ExposureColumnId: ColumnId          = ColumnId("exposure")
  private val WavelengthColumnId: ColumnId        = ColumnId("wavelength")
  private[config] val FpuColumnId: ColumnId       = ColumnId("fpu")
  private[config] val GratingColumnId: ColumnId   = ColumnId("grating")
  private[config] val FilterColumnId: ColumnId    = ColumnId("filter")
  private[config] val ReadModeColumnId: ColumnId  = ColumnId("readMode")
  private val GcalGroupColumnId: ColumnId         = ColumnId("gcal")
  private[config] val RedGroupColumnId: ColumnId  = ColumnId("red")
  private[config] val BlueGroupColumnId: ColumnId = ColumnId("blue")
  private val groupColumnIds: Set[ColumnId]       =
    Set(GcalGroupColumnId, RedGroupColumnId, BlueGroupColumnId)
  private val LampColumnId: ColumnId              = ColumnId("lamp")
  private val GcalFilterColumnId: ColumnId        = ColumnId("gcalFilter")
  private val ShutterColumnId: ColumnId           = ColumnId("shutter")
  private val DeleteColumnId: ColumnId            = ColumnId("delete")

  private val ArcGroups: NonEmptyList[(String, GcalArc => Boolean)] =
    NonEmptyList.one(("Arcs", _ => true))

  private val ExposureSeconds =
    formats.durationS.toCodec.withIntegerMask(allowMinus = false)

  private val DefaultCountLens: Lens[DaytimeCalibrationSet, PosInt] =
    Lens[DaytimeCalibrationSet, PosInt](_.explicitCount.getOrElse(DefaultCount))(n =>
      _.copy(explicitCount = n.some)
    )

  private val DefaultGcalLens: Lens[DaytimeCalibrationSet, StepConfig.Gcal] =
    Lens[DaytimeCalibrationSet, StepConfig.Gcal](s =>
      s.gcal.getOrElse(defaultGcal(s.setup.instrument))
    )(g => _.copy(gcal = g.some))

  private[config] def cellId(colId: ColumnId, idx: Int): NonEmptyString =
    NonEmptyString.unsafeFrom(s"daytime-cal-set-${colId.value}-$idx")

  private[config] def dropdown[A: Enumerated: Display](
    colId:    ColumnId,
    idx:      Int,
    value:    View[A],
    editable: Boolean,
    exclude:  Set[A] = Set.empty[A]
  ): VdomNode =
    EnumDropdownView(
      id = cellId(colId, idx),
      value = value,
      exclude = exclude,
      clazz = SequenceStyles.SequenceDropdown,
      panelClass = SequenceStyles.SequenceDropdownPanel,
      disabled = !editable
    )

  private[config] def optionalDropdown[A: Enumerated: Display](
    colId:       ColumnId,
    idx:         Int,
    value:       View[Option[A]],
    placeholder: String,
    editable:    Boolean,
    showClear:   Boolean = true
  ): VdomNode =
    EnumDropdownOptionalView(
      id = cellId(colId, idx),
      value = value,
      placeholder = placeholder,
      showClear = showClear,
      clazz = SequenceStyles.SequenceDropdown,
      panelClass = SequenceStyles.SequenceDropdownPanel,
      disabled = !editable
    )

  private[config] def rowView(
    setsView: View[List[DaytimeCalibrationSet]],
    idx:      Int
  ): View[DaytimeCalibrationSet] =
    setsView.zoom(_.apply(idx))(f => l => l.updated(idx, f(l(idx))))

  // Rows always carry the instrument's setup; a mismatch would have been refused by the ODB.
  private[config] def setupView[D](
    setsView: View[List[DaytimeCalibrationSet]],
    setup:    Optional[DaytimeCalibrationSetup, D],
    default:  D
  )(idx: Int): View[D] =
    rowView(setsView, idx).zoom(
      DaytimeCalibrationSet.setup.andThen(
        Lens[DaytimeCalibrationSetup, D](s => setup.getOption(s).getOrElse(default))(setup.replace)
      )
    )

  private[config] val always: Row => Boolean       = _ => true
  private[config] val withOptics: Row => Boolean   = r => usesOptics(r._1.kind)
  private[config] val withExposure: Row => Boolean = r => usesExposure(r._1.kind)

  private[config] def cellColumn(id: ColumnId, header: String, size: Int, show: Row => Boolean)(
    content: Row => VdomNode
  ): ColDef.Type =
    ColDef(
      id,
      header = header,
      cell = c => if show(c.row.original) then content(c.row.original) else EmptyVdom
    ).withSize(size.toPx)

  private[config] def dropdownColumn[A: Enumerated: Display](
    id:       ColumnId,
    header:   String,
    size:     Int,
    editable: Boolean,
    show:     Row => Boolean = always
  )(view: Int => View[A]): ColDef.Type =
    cellColumn(id, header, size, show)(r => dropdown(id, r._2, view(r._2), editable))

  private[config] def optionalDropdownColumn[A: Enumerated: Display](
    id:          ColumnId,
    header:      String,
    size:        Int,
    editable:    Boolean,
    placeholder: Row => String,
    showClear:   Row => Boolean = always,
    show:        Row => Boolean = always
  )(view: Int => View[Option[A]]): ColDef.Type =
    cellColumn(id, header, size, show): r =>
      optionalDropdown(id, r._2, view(r._2), placeholder(r), editable, showClear(r))

  private[config] def inputColumn[A: Eq](
    id:       ColumnId,
    header:   String,
    size:     Int,
    editable: Boolean,
    codec:    InputCodec[A],
    show:     Row => Boolean = always
  )(view: Int => View[A]): ColDef.Type =
    cellColumn(id, header, size, show): r =>
      FormInputTextView(
        id = cellId(id, r._2),
        value = view(r._2),
        codec = codec,
        groupClass = SequenceStyles.SequenceInput,
        disabled = !editable
      )

  /**
   * The codec is picked per row, as the exposure limits can depend on the row's setup. A `warning`
   * marks an exposure that is legal but not recommended, and is shown as the field's tooltip.
   */
  private[config] def exposureColumn(
    editable: Boolean,
    codec:    Int => InputCodec[TimeSpan] = _ => ExposureSeconds,
    warning:  TimeSpan => Option[String] = _ => none
  )(view: Int => View[TimeSpan]): ColDef.Type =
    cellColumn(ExposureColumnId, "Exp Time (s)", 70, withExposure): r =>
      val exposure: View[TimeSpan]       = view(r._2)
      val warningMessage: Option[String] = warning(exposure.get)
      FormInputTextView(
        id = cellId(ExposureColumnId, r._2),
        value = exposure,
        codec = codec(r._2),
        groupClass = SequenceStyles.SequenceInput |+|
          ExploreStyles.WarningInput.when_(warningMessage.isDefined),
        tooltip = warningMessage.orUndefined,
        disabled = !editable
      )

  /** A value that is never edited, grayed like the controls around it when the row is locked. */
  private[config] def readOnlyCell(editable: Boolean)(content: VdomNode): VdomNode =
    <.span(LucumaPrimeStyles.Disabled.unless(editable))(content)

  /** Editable when the setup disperses, otherwise its fixed wavelength, read-only. */
  private[config] def wavelengthColumn(units: WavelengthUnits, editable: Boolean)(
    editableView: Int => Option[View[Wavelength]],
    fixed:        Int => Option[Wavelength]
  ): ColDef.Type =
    cellColumn(WavelengthColumnId, s"λ (${units.symbol})", 80, withOptics): r =>
      editableView(r._2).fold(
        fixed(r._2).fold(EmptyVdom)(w =>
          readOnlyCell(editable)(inputCodecs.wavelengthValid(units).reverseGet(w))
        )
      ): wavelength =>
        FormInputTextView(
          id = cellId(WavelengthColumnId, r._2),
          value = wavelength,
          codec = inputCodecs.wavelength(units),
          groupClass = SequenceStyles.SequenceInput,
          disabled = !editable
        )

  /** The columns every instrument shares, around the columns of its own setup. */
  private[config] def columns(
    instrument:   Instrument,
    setsView:     View[List[DaytimeCalibrationSet]],
    editable:     Boolean,
    setupColumns: List[ColDef.Type]
  ): List[ColDef.Type] =
    def gcalView(idx: Int): View[StepConfig.Gcal] = rowView(setsView, idx).zoom(DefaultGcalLens)

    val excludedKinds: Set[CalibrationSetType] =
      Enumerated[CalibrationSetType].all.toSet -- kinds(instrument)

    List(
      ColDef(
        DragHandleColumnId,
        header = "",
        cell =
          _ => <.span(SequenceStyles.DragHandleCell)(SequenceIcons.GripDotsVertical.when(editable)),
        enableResizing = false
      ).withSize(25.toPx),
      ColDef(
        KindColumnId,
        header = "Type",
        cell = c =>
          dropdown(
            KindColumnId,
            c.row.original._2,
            rowView(setsView, c.row.original._2).zoom(_.kind)(f => s => withKind(s, f(s.kind))),
            editable,
            excludedKinds
          )
      ).withSize(120.toPx),
      ColDef(
        CountColumnId,
        header = "Num Exp",
        cell = c =>
          val set = c.row.original._1
          // A smart row's count is the lookup's: shown, not edited. No mapping blocks the sequence.
          if set.kind.isSmart then
            set.count match
              case DaytimeCalibrationSet.Count.Pending     =>
                <.span(Icons.Spinner.withSpin(true))
              case DaytimeCalibrationSet.Count.Missing     =>
                <.span(Icons.ExclamationTriangle.withClass(ExploreStyles.WarningIcon))
                  .withTooltip(
                    "No Smart GCAL mapping for this setup; the sequence cannot be generated"
                  )
              case DaytimeCalibrationSet.Count.Resolved(n) =>
                readOnlyCell(editable)(n.value.toString)
          else
            FormInputTextView(
              id = cellId(CountColumnId, c.row.original._2),
              value = rowView(setsView, c.row.original._2).zoom(DefaultCountLens),
              codec = inputCodecs.CalibrationSetCount,
              groupClass = SequenceStyles.SequenceInput,
              disabled = !editable
            )
      ).withSize(60.toPx)
    ) ++ setupColumns ++ List(
      ColDef.group(
        GcalGroupColumnId,
        header = "GCAL",
        columns = List(
          ColDef(
            LampColumnId,
            header = "Lamp",
            cell = c =>
              val idx: Int = c.row.original._2
              c.row.original._1.kind match
                case CalibrationSetType.Flat =>
                  dropdown(
                    LampColumnId,
                    idx,
                    gcalView(idx).zoom(_.lamp.continuum.getOrElse(DefaultContinuum))(f =>
                      g =>
                        g.copy(lamp =
                          StepConfig.Gcal.Lamp
                            .fromContinuum(f(g.lamp.continuum.getOrElse(DefaultContinuum)))
                        )
                    ),
                    editable,
                    excludedContinua(instrument)
                  )
                case CalibrationSetType.Arc  =>
                  // An arc keeps at least one lamp: clearing the last one is ignored.
                  EnumGroupedMultiSelectView(
                    id = cellId(LampColumnId, idx),
                    value = gcalView(idx).zoom(_.lamp.arcs.foldMap(_.toSortedSet.toList))(f =>
                      g =>
                        val current = g.lamp.arcs.getOrElse(DefaultArcs)
                        NonEmptySet
                          .fromSet(
                            SortedSet.from(f(current.toSortedSet.toList))(using
                              Enumerated[GcalArc].toOrdering
                            )
                          )
                          .fold(g)(as => g.copy(lamp = StepConfig.Gcal.Lamp.fromArcs(as)))
                    ),
                    groupFunctions = ArcGroups,
                    clazz = SequenceStyles.SequenceDropdown,
                    panelClass = SequenceStyles.SequenceDropdownPanel,
                    disabled = !editable
                  ).withMods(SelectAllLabel := "All")
                case _                       => EmptyVdom
          ).withSize(110.toPx),
          ColDef(
            GcalFilterColumnId,
            header = "Filter",
            cell = c =>
              val idx: Int = c.row.original._2
              if usesGcalSetup(c.row.original._1.kind) then
                dropdown(
                  GcalFilterColumnId,
                  idx,
                  gcalView(idx).zoom(StepConfig.Gcal.filter),
                  editable
                )
              else EmptyVdom
          ).withSize(70.toPx),
          ColDef(
            ShutterColumnId,
            header = "IR Shutter",
            cell = c =>
              val idx: Int = c.row.original._2
              if usesGcalSetup(c.row.original._1.kind) then
                dropdown(ShutterColumnId,
                         idx,
                         gcalView(idx).zoom(StepConfig.Gcal.shutter),
                         editable
                )
              else EmptyVdom
          ).withSize(90.toPx)
        )
      ),
      ColDef(
        DeleteColumnId,
        header = "",
        cell = c =>
          val idx: Int = c.row.original._2
          Button(
            icon = Icons.Trash,
            clazz = SequenceStyles.DeleteButton,
            text = true,
            disabled = !editable,
            onClick = setsView.mod(l => l.take(idx) ++ l.drop(idx + 1))
          ).tiny.compact
        ,
        enableResizing = false
      ).withSize(30.toPx)
    )

  private val component =
    ScalaFnComponent[DaytimeCalibrationSetsTable]: props =>
      for
        rows     <- useMemo(props.setsView.get)(_.zipWithIndex)
        // The cells close over the views, so the columns follow every change of the list.
        cols     <- useMemo(
                      (props.instrument,
                       props.setsView.get,
                       props.editable,
                       props.isStaff,
                       props.masks,
                       props.units
                      )
                    ): (instrument, _, editable, isStaff, masks, units) =>
                      instrument match
                        case Instrument.GmosNorth  =>
                          GmosDaytimeCalibrationColumns(
                            GmosDaytimeSetup.north,
                            props.setsView,
                            editable,
                            isStaff,
                            masks,
                            units
                          )
                        case Instrument.GmosSouth  =>
                          GmosDaytimeCalibrationColumns(
                            GmosDaytimeSetup.south,
                            props.setsView,
                            editable,
                            isStaff,
                            masks,
                            units
                          )
                        case Instrument.Flamingos2 =>
                          Flamingos2DaytimeCalibrationColumns(
                            props.setsView,
                            editable,
                            isStaff,
                            masks
                          )
                        case Instrument.Gnirs      =>
                          GnirsDaytimeCalibrationColumns(props.setsView, editable, units)
                        case Instrument.Ghost      =>
                          GhostDaytimeCalibrationColumns(props.setsView, editable)
                        case Instrument.Igrins2    =>
                          Igrins2DaytimeCalibrationColumns(props.setsView, editable)
                        case _                     => Nil
        table    <- useReactTable:
                      TableOptions(
                        cols,
                        rows,
                        enableSorting = false,
                        enableColumnResizing = true,
                        columnResizeMode = ColumnResizeMode.OnChange,
                        getRowId = (row, _, _) => RowId(row._2.toString)
                      )
        tableDnd <- useTableDragAndDrop(
                      table,
                      DragHandleColumnId,
                      getData = _.original._2,
                      canDrag = (_, _) => props.editable,
                      onDrop = (from, target) =>
                        target.fold(Callback.empty): t =>
                          props.setsView.mod(moveInList(from, t.data, t.edge))
                    )
      yield tableDnd.context(
        <.div(
          PrimeTable(
            table,
            compact = Compact.Very,
            hoverableRows = true,
            celled = true,
            tableMod = SequenceStyles.SequenceTable |+| ExploreStyles.DaytimeCalSetTable,
            headerCellMod = _.column.id match
              case id if id == DragHandleColumnId || id == DeleteColumnId =>
                SequenceStyles.HiddenColTableHeader
              case id if groupColumnIds.contains(id)                      =>
                ExploreStyles.DaytimeCalGroupHeader
              case _                                                      => TagMod.empty,
            rowMod = tableDnd.rowMod(),
            cellMod = tableDnd.cellMod: (cell, _) =>
              cell.column.id match
                case id if id == DragHandleColumnId || id == DeleteColumnId =>
                  TagMod(^.paddingLeft := "0", ^.paddingRight := "0")
                case _                                                      => TagMod.empty,
            emptyMessage = <.div(
              ExploreStyles.DaytimeCalMessage,
              if props.loading then "Loading..." else "No calibration sets."
            )
          ),
          Button(
            icon = Icons.ThinPlus,
            severity = Button.Severity.Success,
            text = true,
            label = "calibration set",
            disabled = !props.editable,
            onClick = props.setsView.mod(l => l ++ newRow(l, props.instrument).toList)
          ).tiny.compact
        )
      )
