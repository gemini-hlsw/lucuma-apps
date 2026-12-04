// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.model.config

import cats.Eq
import cats.derived.*
import lucuma.core.util.NewType
import observe.model.config.SubsystemControlModes
import org.http4s.Uri

import scala.concurrent.duration.FiniteDuration

object GpiUriSettings extends NewType[Uri]
type GpiUriSettings = GpiUriSettings.Type

object GhostUriSettings extends NewType[Uri]
type GhostUriSettings = GhostUriSettings.Type

object Igrins2UriSettings extends NewType[Uri]
type Igrins2UriSettings = Igrins2UriSettings.Type

object ScorpioUriSettings extends NewType[Uri]
type ScorpioUriSettings = ScorpioUriSettings.Type

/**
 * Configuration of the Observe Engine
 * @param odbHttp
 *   HTTP endpoint of the odb server
 * @param odbWs
 *   WebSocket endpoint of the odb server
 * @param navigateHttp
 *   HTTP GraphQL endpoint of the navigate server, used to configure the telescope for each step
 * @param dhsServer
 *   Location of the dhs server proxy
 * @param subsystemControlModes
 *   Control of the subsystems
 * @param odbNotifications
 *   Indicates if we notify the odb of sequence events
 * @param instForceError
 *   Used for testing to simulate errors
 * @param failAt
 *   At what step to fail if we simulate errors
 * @param odbQueuePollingInterval
 *   frequency to check the odb queue
 * @param gpiUrl
 *   URL for the GPI GMP
 * @param gpiGds
 *   URL for GPI's GDS
 * @param ghostUrl
 *   URL for GHOST GMP
 * @param ghostGds
 *   URL for GHOST's GDS
 * @param igrins2Url
 *   URL for IGRINS-2 GMP
 * @param igrins2Gds
 *   URL for IGRINS-2 GDS
 * @param scorpioUrl
 *   URL for Scorpio GMP
 * @param scorpioGds
 *   URL for Scorpio GDS
 * @param tops
 *   Used to select the top component for epics subsystems
 * @param epicsCaAddrList
 *   List of IPs for the epics subsystem
 * @param readRetries
 *   Number of retries when reading a channel
 * @param ioTimeout
 *   Timeout to listen for EPICS events
 * @param dhsTimeout
 *   Timeout for DHS operations
 */
case class ObserveEngineConfiguration(
  odbHttp:                 Uri,
  odbWs:                   Uri,
  navigateHttp:            Uri,
  dhsServer:               Uri,
  subsystemControlModes:   SubsystemControlModes,
  odbNotifications:        Boolean,
  instForceError:          Boolean,
  failAt:                  Int,
  odbQueuePollingInterval: FiniteDuration,
  gpiUrl:                  GpiUriSettings,
  gpiGDS:                  GpiUriSettings,
  ghostUrl:                GhostUriSettings,
  ghostGds:                GhostUriSettings,
  igrins2Url:              Igrins2UriSettings,
  igrins2Gds:              Igrins2UriSettings,
  scorpioUrl:              ScorpioUriSettings,
  scorpioGds:              ScorpioUriSettings,
  tops:                    String,
  epicsCaAddrList:         Option[String],
  readRetries:             Int,
  ioTimeout:               FiniteDuration,
  dhsTimeout:              FiniteDuration,
  dhsMaxSize:              Int
) derives Eq
