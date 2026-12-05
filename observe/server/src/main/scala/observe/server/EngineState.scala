// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server

import cats.Endo
import cats.syntax.all.*
import lucuma.core.enums.Instrument
import monocle.Focus
import monocle.Lens
import monocle.Optional
import monocle.syntax.all.*
import observe.model.CurrentConditions
import observe.model.DaytimeQueue
import observe.model.Observation
import observe.model.Observer
import observe.model.Operator
import observe.server.engine.Engine
import observe.server.engine.SequenceState

case class EngineState[F[_]](
  selected:             Selected[F],
  conditions:           CurrentConditions,
  operator:             Option[Operator],
  daytimeQueue:         DaytimeQueue,
  daytimeQueueObserver: Option[Observer],
  daytimeQueueLampsOff: Boolean
) {
  lazy val sequences: Map[Observation.Id, SequenceData[F]] =
    List(
      selected.gmosNorth,
      selected.gmosSouth,
      selected.flamingos2,
      selected.igrins2,
      selected.gnirs,
      selected.ghost,
      selected.scorpio
    ).flattenOption
      .map(x => x.obsId -> x)
      .toMap

  lazy val sequencesByInstrument: Map[Instrument, SequenceData[F]] =
    List(
      selected.gmosNorth,
      selected.gmosSouth,
      selected.flamingos2,
      selected.igrins2,
      selected.gnirs,
      selected.ghost,
      selected.scorpio
    ).flattenOption
      .map(x => x.instrument -> x)
      .toMap
}

object EngineState {
  private def selectedGmosSouth[F[_]]: Lens[EngineState[F], Option[SequenceData[F]]] =
    Focus[EngineState[F]](_.selected.gmosSouth)

  private def selectedGmosNorth[F[_]]: Lens[EngineState[F], Option[SequenceData[F]]] =
    Focus[EngineState[F]](_.selected.gmosNorth)

  private def selectedGhost[F[_]]: Lens[EngineState[F], Option[SequenceData[F]]] =
    Focus[EngineState[F]](_.selected.ghost)

  private def selectedFlamingos2[F[_]]: Lens[EngineState[F], Option[SequenceData[F]]] =
    Focus[EngineState[F]](_.selected.flamingos2)

  private def selectedIgrins2[F[_]]: Lens[EngineState[F], Option[SequenceData[F]]] =
    Focus[EngineState[F]](_.selected.igrins2)

  private def selectedGnirs[F[_]]: Lens[EngineState[F], Option[SequenceData[F]]] =
    Focus[EngineState[F]](_.selected.gnirs)

  private def selectedScorpio[F[_]]: Lens[EngineState[F], Option[SequenceData[F]]] =
    Focus[EngineState[F]](_.selected.scorpio)

  def default[F[_]]: EngineState[F] =
    EngineState[F](
      Selected.none,
      CurrentConditions.Default,
      None,
      DaytimeQueue.Empty,
      none,
      false
    )

  def instrumentLoaded[F[_]](
    instrument: Instrument
  ): Lens[EngineState[F], Option[SequenceData[F]]] = instrument match {
    case Instrument.GmosSouth  => EngineState.selectedGmosSouth
    case Instrument.GmosNorth  => EngineState.selectedGmosNorth
    case Instrument.Ghost      => EngineState.selectedGhost
    case Instrument.Flamingos2 => EngineState.selectedFlamingos2
    case Instrument.Igrins2    => EngineState.selectedIgrins2
    case Instrument.Gnirs      => EngineState.selectedGnirs
    case Instrument.Scorpio    => EngineState.selectedScorpio
    case i                     => sys.error(s"Unexpected instrument $i")
  }

  def atSequence[F[_]](sid: Observation.Id): Optional[EngineState[F], SequenceData[F]] =
    Focus[EngineState[F]](_.selected)
      .andThen(
        Optional[Selected[F], SequenceData[F]] { s =>
          s.gmosNorth
            .find(_.obsId === sid)
            .orElse(s.gmosSouth.find(_.obsId === sid))
            .orElse(s.flamingos2.find(_.obsId === sid))
            .orElse(s.igrins2.find(_.obsId === sid))
            .orElse(s.gnirs.find(_.obsId === sid))
            .orElse(s.ghost.find(_.obsId === sid))
            .orElse(s.scorpio.find(_.obsId === sid))
        } { d => s =>
          if (s.gmosNorth.exists(_.obsId === sid))
            s.focus(_.gmosNorth).replace(d.some)
          else if (s.gmosSouth.exists(_.obsId === sid))
            s.focus(_.gmosSouth).replace(d.some)
          else if (s.flamingos2.exists(_.obsId === sid))
            s.focus(_.flamingos2).replace(d.some)
          else if (s.igrins2.exists(_.obsId === sid))
            s.focus(_.igrins2).replace(d.some)
          else if (s.gnirs.exists(_.obsId === sid))
            s.focus(_.gnirs).replace(d.some)
          else if (s.ghost.exists(_.obsId === sid))
            s.focus(_.ghost).replace(d.some)
          else if (s.scorpio.exists(_.obsId === sid))
            s.focus(_.scorpio).replace(d.some)
          else s
        }
      )

  def gmosNorthSequence[F[_]]: Optional[EngineState[F], SequenceData[F]] =
    Optional[EngineState[F], SequenceData[F]] {
      _.selected.gmosNorth
    } { d => s =>
      s.focus(_.selected.gmosNorth).replace(d.some)
    }

  def gmosSouthSequence[F[_]]: Optional[EngineState[F], SequenceData[F]] =
    Optional[EngineState[F], SequenceData[F]] {
      _.selected.gmosSouth
    } { d => s =>
      s.focus(_.selected.gmosSouth).replace(d.some)
    }

  def flamingos2Sequence[F[_]]: Optional[EngineState[F], SequenceData[F]] =
    Optional[EngineState[F], SequenceData[F]] {
      _.selected.flamingos2
    } { d => s =>
      s.focus(_.selected.flamingos2).replace(d.some)
    }

  def igrins2Sequence[F[_]]: Optional[EngineState[F], SequenceData[F]] =
    Optional[EngineState[F], SequenceData[F]] {
      _.selected.igrins2
    } { d => s =>
      s.focus(_.selected.igrins2).replace(d.some)
    }

  def gnirsSequence[F[_]]: Optional[EngineState[F], SequenceData[F]] =
    Optional[EngineState[F], SequenceData[F]] {
      _.selected.gnirs
    } { d => s =>
      s.focus(_.selected.gnirs).replace(d.some)
    }

  def ghostSequence[F[_]]: Optional[EngineState[F], SequenceData[F]] =
    Optional[EngineState[F], SequenceData[F]] {
      _.selected.ghost
    } { d => s =>
      s.focus(_.selected.ghost).replace(d.some)
    }

  def scorpioSequence[F[_]]: Optional[EngineState[F], SequenceData[F]] =
    Optional[EngineState[F], SequenceData[F]] {
      _.selected.scorpio
    } { d => s =>
      s.focus(_.selected.scorpio).replace(d.some)
    }

  def sequenceDataAt[F[_]](obsId: Observation.Id): Optional[EngineState[F], SequenceData[F]] =
    Optional[EngineState[F], SequenceData[F]](s =>
      s.selected.gmosSouth
        .filter(_.obsId === obsId)
        .orElse(s.selected.gmosNorth.filter(_.obsId === obsId))
        .orElse(s.selected.flamingos2.filter(_.obsId === obsId))
        .orElse(s.selected.igrins2.filter(_.obsId === obsId))
        .orElse(s.selected.gnirs.filter(_.obsId === obsId))
        .orElse(s.selected.ghost.filter(_.obsId === obsId))
        .orElse(s.selected.scorpio.filter(_.obsId === obsId))
    )(sd =>
      es =>
        if (es.selected.gmosSouth.exists(_.obsId === obsId))
          es.copy(selected = es.selected.copy(gmosSouth = sd.some))
        else if (es.selected.gmosNorth.exists(_.obsId === obsId))
          es.copy(selected = es.selected.copy(gmosNorth = sd.some))
        else if (es.selected.flamingos2.exists(_.obsId === obsId))
          es.copy(selected = es.selected.copy(flamingos2 = sd.some))
        else if (es.selected.igrins2.exists(_.obsId === obsId))
          es.copy(selected = es.selected.copy(igrins2 = sd.some))
        else if (es.selected.gnirs.exists(_.obsId === obsId))
          es.copy(selected = es.selected.copy(gnirs = sd.some))
        else if (es.selected.ghost.exists(_.obsId === obsId))
          es.copy(selected = es.selected.copy(ghost = sd.some))
        else if (es.selected.scorpio.exists(_.obsId === obsId))
          es.copy(selected = es.selected.copy(scorpio = sd.some))
        else es
    )

  def sequenceStateAt[F[_]](
    obsId: Observation.Id
  ): Optional[EngineState[F], SequenceState[F]] =
    sequenceDataAt(obsId).andThen(SequenceData.seq)

  def engineState[F[_]]: Engine.State[F, EngineState[F]] =
    (obsId: Observation.Id) => EngineState.sequenceStateAt(obsId)

  extension [F[_]](f: Endo[EngineState[F]])
    def withEvent(ev: SeqEvent): EngineState[F] => (EngineState[F], SeqEvent) = f >>> { (_, ev) }

  def daytimeQueue[F[_]]: Lens[EngineState[F], DaytimeQueue] =
    Focus[EngineState[F]](_.daytimeQueue)

  /** Observer who requested Run Queue; the queue starts its observations on their behalf. */
  def daytimeQueueObserver[F[_]]: Lens[EngineState[F], Option[Observer]] =
    Focus[EngineState[F]](_.daytimeQueueObserver)

  /** True while the queue's command to turn the GCAL lamps off runs: GCAL is busy meanwhile. */
  def daytimeQueueLampsOff[F[_]]: Lens[EngineState[F], Boolean] =
    Focus[EngineState[F]](_.daytimeQueueLampsOff)

  def selected[F[_]]: Lens[EngineState[F], Selected[F]] = Focus[EngineState[F]](_.selected)

  def conditions[F[_]]: Lens[EngineState[F], CurrentConditions] =
    Focus[EngineState[F]](_.conditions)

  def operator[F[_]]: Lens[EngineState[F], Option[Operator]] = Focus[EngineState[F]](_.operator)
}
