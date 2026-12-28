# Explore — Observation Planning

Explore is the web application astronomers use to plan Gemini observations: stating what
they need from an observation and choosing an instrument configuration that satisfies it.

## Language

### Requirements and configuration

**Science Requirements**:
What an observation needs from the telescope, stated independently of any instrument —
wavelength, resolution, focal plane, exposure time mode. Persisted per observation.
_Avoid_: constraints (that is a separate concept: sky conditions)

**Observing Mode**:
The concrete instrument setup an observation will actually execute with.
_Avoid_: configuration (ambiguous — see Configuration)

**Configuration**:
A candidate instrument setup offered to the user, before it has been accepted onto the
observation. Becomes an Observing Mode only when accepted.

**Available Configurations**:
The table of Configurations matching the current Science Requirements. Its row set is
served by the ODB and narrowed by the Requirements, not chosen by hand.
_Avoid_: modes table, spectroscopy table

**Exposure Rule**:
An instrument limit on a single exposure time. An error rule makes the time illegal, a
warning rule only discourages it. Checked the same way by the Observing Mode editor, Available
Configurations and the ODB.
_Avoid_: exposure limit, minimum exposure (a rule can also be a maximum)

### Focal plane

**Focal Plane**:
The arrangement of apertures an instrument presents to the sky: Single Slit, Multiple
Slits, or IFU. A Science Requirement — stating one is a claim about what the observation
needs, and it doubles as the down-select for Available Configurations.
_Avoid_: FPU (see below), slit type

**FPU**:
Focal Plane Unit — the specific physical mask or aperture assembly on an instrument. An
FPU has a Focal Plane; the two are not interchangeable. Used as the Available
Configurations column heading.

**Focal Plane Angle**:
A minimum slit length an observation requires, in arcseconds. A separate Science
Requirement from Focal Plane, despite sharing the form row.

**MOS Mask**:
A fabricated plate carrying many slits, used by a Multiple Slits observation in place of a
builtin FPU. Uploaded as an attachment, and normally absent until well after the Observing
Mode is created — an unbound mask is the ordinary state, not an error.
_Avoid_: custom mask (that is the Observing Mode field holding the binding plus the slit
width), plate

**Mask Binding**:
The link from an Observing Mode to the MOS Mask its observation is taken through. It is
authoritative and part of the instrument's dynamic config, so it reaches every sequence
step — binding a mask is an instrument change, not bookkeeping. Distinct from tagging the
same attachment onto the observation, which is cosmetic and additive only.
_Avoid_: mask assignment, attachment link

**Custom Slit Width**:
The slit width of a MOS Mask, chosen from a per-instrument enum. Stated by hand while the
mask is unbound; once a mask is bound the plate defines it, so the stored value is shown as
read-only information rather than edited. It is the value last stated by hand, not read back
from the plate.

### Pointing

**Base Position**:
The point on the sky an observation is pointed at, and the origin every offset is measured
from. It always exists: unless overridden it is the centre of the science targets.
_Avoid_: centre, pointing origin

**Explicit Base**:
A Base Position stated by the user, overriding the computed one. Clearing it does not
remove the Base Position — it returns it to the computed value.
_Avoid_: custom base, manual base

**Slot**:
A named position an observation fills in its field. Instrument apertures are Slots (GHOST's
two IFU arms), and so is the Base Position. A Slot holds either a science target or a Sky
Position.
_Avoid_: arm, aperture (an aperture is a Slot, but the Base Position is not an aperture)

**Sky Position**:
A Slot deliberately pointed at blank sky instead of a target, so the observation samples
background through the same optics. Today only GHOST offers one.
_Avoid_: sky target, blank field

### Archive duplication

**Archive Duplication Search**:
The check the ODB runs against the Gemini Observatory Archive for one observation, asking what
the archive already holds around its pointing. Explore triggers it and reads its stored result;
nothing runs it automatically.
_Avoid_: query (that is one of the archive calls the ODB fans a single Search out into), archive
check

**Archive Match**:
One archived *file* a Search matched, described by the archive's own record of it. A single past
observation contributes several Archive Matches, and that is not deduplicated.
_Avoid_: duplicate (that is a copied observation, see Duplicate), hit, result

**Search Area**:
The centre and radius a Search covered: coordinates for a sidereal pointing, a target name for a
non-sidereal one, with a radius derived from the observation's field of view. Stored with the
result, so it describes the pointing the result was gathered at rather than the observation as it
now stands.
_Avoid_: search region, field

**Match Count**:
How many Archive Matches a Search found, counted per file to stay consistent with the PIT. A
floor rather than an exact figure when the Search saturated the archive's 500-record cap.
_Avoid_: number of duplicates, hits

### Program status

**Active Period**:
The date interval during which a program's observations may be scheduled, shown as Start and
End on the Program Details tile. Defaulted from the Call for Proposals when there is one.
_Avoid_: active (bare — collides with the Active status), observing window (an
observation-level concept)

**Program Status**:
A program's effective status: the Explicit Status when one is declared, otherwise the Default
Status. One of Active, Inactive, Complete or Incomplete. Read-only in Explore — it is derived,
never written. Complete does not mean the program used all its allocated time.
_Avoid_: program state, activation, proposal status (a separate concept: where a proposal
sits in the submission workflow)

**Default Status**:
The derived layer of Program Status: Active while today falls within the Active Period,
Inactive outside it. Never Complete or Incomplete, and changes on its own as dates pass.
_Avoid_: computed status, isActive (removed from the API; read the effective status instead)

**Explicit Status**:
A staff-declared status masking the Default Status. Any status may be declared, Active
included, which forces a program active outside its Active Period. The only writable part of
Program Status. Clearing it returns the program to its Default Status.
_Avoid_: status override, manual status

### Targets of Opportunity

**ToO Activation**:
What an observation may do to others: None, Rapid or Interrupting. Declared on the observation
(edited on its Details tile and its badge), never derived from its asterism, and not part of the
scheduling group. An observation is a Target of Opportunity exactly when its activation is above
None. Rapid and Interrupting fix the Scheduling Mode at Uninterruptible; lowering the activation
back to None leaves the mode alone.
_Avoid_: ToO type, Standard (removed; such an observation is simply None)

**Scheduling Mode**:
What the Scheduler may do to an observation: Unconstrained, No Splitting or Uninterruptible,
each keeping the restrictions below it. Part of the observation's CCC, and so approved with it.
_Avoid_: execution requirement, splittable (both replaced by this)

**ToO Activation Ceiling**:
The most disruptive ToO Activation a program's observations may declare. A program property,
set or cleared only by staff on the Program tab; none means No Restrictions. Acceptance sets one
if the program has none.
_Avoid_: proposal ceiling (it no longer lives on the proposal)

**Opportunity Target**:
A placeholder target carrying the region of sky an awaited object may appear in, and no
coordinates. When the alert arrives it is swapped out of the asterism for a real sidereal or
nonsidereal target; it is never resolved in place.
_Avoid_: resolved ToO, unresolved ToO

### Configuration approval

**CCC**:
The Coordinates, Configuration and Constraints of an observation, taken together as the thing
staff approve: where it points, the instrument setup it uses, the sky conditions it needs and
its Scheduling Mode. Observations with the same CCC share one approval.
_Avoid_: configuration on its own (that is a candidate instrument setup, see Configuration)

**Configuration Request**:
A program's request for staff approval of one CCC, with a justification. It is Requested,
Approved, Denied or Withdrawn, and an approved one covers every observation whose CCC it
subsumes. An approved Scheduling Mode covers itself and every looser one.
_Avoid_: CCC request, approval request

### Tile layout

**Row Span**:
A tile's height in the grid, expressed in the layout's fixed row unit (`h` on the stored
layout item), not pixels.

**Stored Height**:
A Row Span persisted in user preferences from a past drag or the default layout. The
ordinary case: fixed until the user resizes the tile again.
_Avoid_: saved height, default height (a Stored Height starts as the default and is
overwritten by the user's own resizes)

**Auto-Height Tile**:
A tile whose Row Span is continuously derived from its content instead of a Stored Height.
Opted into per tile; cannot be resized vertically, since a manual resize would be
overwritten by the next measurement.

**Derived Height**:
The Row Span an Auto-Height Tile currently has, computed from its Natural Content Height.
Never comes from user preferences; a Stored Height for an Auto-Height Tile is dead data.

**Natural Content Height**:
How tall a tile's content and title bar actually are, unconstrained by the space the grid
has given the tile. What gets measured to compute a Derived Height.
_Avoid_: content height (ambiguous with the clipped, grid-constrained height)

### Observation identity

**Observation Id**:
The observation's internal database identifier, rendered `o-1a2b`. Always present, stable
for the life of the observation, and meaningless outside the system.

**Observation Reference**:
The observation's human-facing label, rendered `G-2026A-0123-Q-0001`. Optional: it exists
only once the program itself has a reference, so an observation in an unaccepted proposal
has none. This is the string a PI quotes in correspondence.
_Avoid_: observation name (that is the user-supplied free-text title)

**Display Label**:
The rule for naming an observation in the interface: its Observation Reference when it has
one, its Observation Id otherwise. Never both.

### Duplicating observations

**Duplicate**:
A new observation made from an existing one, in the same program. The ODB calls this a
clone; that word stays inside the API.
_Avoid_: clone, copy (in the interface)

**Materialized Sequence**:
An acquisition or science sequence the ODB has stored for an observation, because it was
executed or edited, rather than one generated on demand from the observation's configuration.
_Avoid_: saved sequence, frozen sequence

**Sequence Copy**:
What a Duplicate takes from its source's Materialized Sequences: nothing (generate new),
only the steps that have not started, or every step. Only a question when the source has a
Materialized Sequence.
_Avoid_: clone mode, sequence mode

### Estimated duration

**Estimated Duration**:
What an observation is predicted to take, broken down by what the time is spent on. An
estimate, not a charge: it is recomputed as the observation changes and says nothing about
time already used.
_Avoid_: planned time (that is the program-level figure), execution duration

**Remaining Estimate**:
The Estimated Duration once execution has started: it shrinks as steps are executed, so it
predicts only what is left to do. Before execution it equals the whole estimate.

**Original Estimate**:
The Estimated Duration as it stood when the first observe visit began, frozen from then on.
It does not exist before execution starts, and it is what the actual time is compared with
afterwards.
_Avoid_: original planned time, planned time

**Science Sequence** (as a duration):
The time the science sequence itself takes, including the flats and arcs taken within it.
It is not science exposures alone, and the ODB offers no split between the two.
_Avoid_: Science (the unqualified word reads as exposures only, which is wrong by the
on-sky calibrations)

**Setup** (as a duration):
Full setup time — slew, configuration and target acquisition — multiplied by the number of
setups an observation is expected to need. The estimate charges full setup every time, even
though a re-acquisition is cheaper, so the ODB's separate re-acquisition figure never
reaches the total.
_Avoid_: acquisition (setup already contains it; a separate acquisition figure would
double-count)

**Total** (as a duration):
Science Sequence plus Setup. It is the observation's own execution time and excludes
calibrations scheduled as separate observations, Tellurics above all, so it is not yet the
whole cost of getting the data.
_Avoid_: full duration, total programme time

### Time charges

**Visit**:
One continuous stint of executing an observation at the telescope. An observation may have
many, and each is billed on its own.

**Night Time**:
The part of a Visit that falls between evening and morning nautical twilight. It is the only
time the program can be billed for.

**Daylight Discount**:
The part of a Visit outside nautical twilight. It is never charged, so it is left out of
what a PI is shown about charges rather than listed as a deduction.

**Time Charge**:
What the program is billed for a Visit: its Night Time less any other discounts, adjusted by
staff corrections. It counts program time only, not the time the observatory absorbs.
_Avoid_: time change, used time

### Dataset files

**File Number**:
The running number in a dataset's filename, counted per site and night (the `0001` in
`S20270501S0001.fits`). The "Files" range of a Visit is a range of File Numbers.
_Avoid_: index (that is a dataset's position within its step), file id, sequence number

**File Suffix**:
The optional extra number after the File Number (the `_001` in `S20270501S0001_001.fits`),
present when an instrument writes several files for one step. Each suffixed file is its own
dataset, and the number carries no meaning beyond telling those files apart.
_Avoid_: channel, exposure number, extension (that is the `.fits`)

### Telluric calibrations

**Telluric Type**:
The kind of standard star a science observation asks its tellurics to use: Hot, A0V, G2V
or None. None means the ODB generates no tellurics at all.
_Avoid_: Solar (the ODB's name for G2V), telluric star

**Unobserved Telluric**:
A telluric that has no visit yet. It follows its science observation's Telluric Type, and
the ODB may replace it whenever the tellurics the next visit needs change.
_Avoid_: pending telluric

**Spent Telluric**:
A telluric that has a visit. It stays in its group and keeps the Telluric Type it was
observed with, which can differ from its science observation's, and it no longer counts
toward what the next visit needs.
_Avoid_: executed telluric, completed telluric

**Derived Exposure Time Mode**:
A telluric's exposure time mode as the ODB computes it from its science observation:
twice the science S/N. The ODB rewrites it on every recalculation unless an Exposure Time
Mode Override is set.
_Avoid_: default ETM, automatic ETM

**Exposure Time Mode Override**:
An exposure time mode the user sets on an Unobserved Telluric in place of the Derived
Exposure Time Mode. It holds until the user resets it, the science observation changes
observing mode or stops observing that wavelength, or the telluric is replaced.
_Avoid_: custom ETM, telluric customization

# Telescope Offset Configuration

How Gemini instruments specify where the telescope points at each step of a
sequence, relative to a base position. The long-slit instruments (GNIRS, F2,
IGRINS-2) are being unified onto one shared model for this.

## Language

**Telescope Config**:
A single sequence step's pointing instruction: a spatial Offset plus a guide
state (whether the guider runs at that step).
_Avoid_: offset, position

**Spatial Offset**:
A telescope displacement in arcsec, with a tracking component (p) and a
slit-aligned component (q).
_Avoid_: position, coordinate

**Offset Shape** (offsetsType):
The structural form of a nod pattern — either *along the slit* (offsets stay on
the slit, q only) or *to the sky* (offsets leave the slit for blank sky, full
p/q). This is the discriminator carried by a slit telescope-config set.
_Avoid_: mode, type

**Nod**:
A deliberate telescope move between exposures of a science target, used to
sample background and cancel detector systematics.

**Nod Along Slit**:
A nod that stays within the slit aperture (q-only offsets). Guide stays on.

**Nod To Sky**:
A nod that leaves the slit to sample blank sky (large p/q offsets, guide off at
the sky positions).

**Block** (SCORPIO):
One pass through the Telescope Configs of a SCORPIO long slit observation,
typically four steps in an ABBA nod pattern. The Repeats setting says how many
blocks the sequence holds. One block is one atom.
_Avoid_: cycle, set, repetition

**Preset**:
A named, ready-made nod pattern (a full set of telescope configs) offered as a
one-click starting point in the UI. A preset is **not stored** — selecting one
writes the resolved telescope configs; the chosen name is never round-tripped.
For GNIRS and F2 imaging a preset is an offset pattern instead, and selecting one
also turns on round-up.
_Avoid_: template, mode

**Telluric**:
A preset (and a calibration target role) for observing a standard star to
correct atmospheric absorption. F2's default nod pattern.

### Imaging offset patterns

These terms are defined in lucuma-core and used here unchanged.

**Offset Generator**:
What says where the telescope positions of an imaging observation are: nowhere but the
Base Position, an explicit list, or positions computed from a shape (random, spiral,
uniform, fixed grid). It gives positions only, and starts again from the first when they
run out.
_Avoid_: generator (alone), offsets (the positions, not what produces them), sky generator

**Offset Segment**:
A number of positions taken from one Offset Generator, either as object or as sky, guided
or not. By default the object is guided and the sky is not.
_Avoid_: segment (alone, outside the UI), sky count, step

**All Segment**:
An Offset Segment with no count: it takes as many object positions as the filter's
exposures need. Only an object segment may be one, and it is then the pattern's only object
segment.
_Avoid_: unlimited segment, remainder

**Offset Pattern**:
The Offset Generators of an imaging observation together with the ordered Offset Segments
that draw from them. Without an All Segment it repeats in Offset Cycles; with one it runs
a single time.
_Avoid_: offsets, dither pattern, sky bracket (one particular pattern: sky, object, sky)

**Offset Cycle**:
One pass over every Offset Segment of an Offset Pattern. Cycles repeat until each filter
has its object exposures. Sky exposures do not count towards what a filter requires.
_Avoid_: iteration, repeat

**Round-Up**:
Finishing every Offset Cycle and every position once started, even though that takes more
object exposures than the filter requires. Off by default.
_Avoid_: complete cycles, padding

### AEON / Multi-Facility Proposals

**AEON Multi-Facility Proposal**:
A Gemini proposal (Queue, Classical, or Large Program) whose project also requests
time at non-Gemini facilities. Membership is the presence of the proposal's
`aeonMultiFacility` object rather than a boolean, so the AEON Required Instruments
have nowhere to live unless the proposal is in the program. Explore models this as
`Option[AeonMultiFacility]`, so leaving the program and clearing the set are the
same edit.
_Avoid_: AEON proposal (AEON is the network, not the proposal), MF proposal,
multi-facility flag.

**AEON Required Instrument**:
An instrument an AEON Multi-Facility Proposal declares indispensable: the project is
infeasible without its requested Gemini time. Scheduling information only. Expressed
as a set — an instrument is required by being in the set, and every other instrument
is not required, which is the default. Site is never stated; it follows from the
instrument.
_Avoid_: required configuration ("configuration" means something else in the ODB),
required time flag.

**AEON Eligible Instrument**:
An instrument Explore will let a PI mark required: the program has a non-calibration
observation using it whose workflow state is Defined or higher. Stricter than the
ODB's own backing-observation rule, which accepts any active observation. See
`docs/adr/0008-aeon-required-instruments-track-defined-observations.md`.
_Avoid_: backing observation (that names the ODB's looser rule, not this one).

### Proposal summaries

**Proposal Summary**:
The PDF the ODB renders from a proposal, one per partner the proposal applies to, each in
that partner's layout. Stored on the program as a Summary attachment and listed in the "PDF Summary" tile of
the proposal tab. Submission produces the final set; before submission the investigators may
ask for a fresh set.
_Avoid_: generated PDF, attachment (when this specific one is meant)

**Partner Split**:
The share of time a proposal requests from one partner. A split of zero percent is a partner
the proposal does _not_ request time from: the splits editor seeds every partner of the Call
for Proposals at zero, so dropping a partner leaves its split behind at zero rather than
removing it. Anything reading the splits to answer "which partners does this proposal have"
must ignore the zeroes.
_Avoid_: partner allocation (that is the awarded time, decided later)

**Regenerate** (a Proposal Summary):
Asking the ODB for a fresh set of Proposal Summaries before submission. Strictly on request,
never automatic. Not possible after submission: the submitted set is final.
_Avoid_: generate (the first request is also a Regenerate), refresh, rebuild

# Observe — Sequence Execution

Observe is the web application observers use at the telescope to execute the sequence of
an observation.

## Language

### Calibrations

**Smart GCAL Step**:
A placeholder step in a sequence that names a kind of calibration (Arc, Flat, Day
Baseline, Night Baseline) rather than a lamp setup. The ODB resolves it into one or more
GCAL steps for the instrument configuration of the step it is matched against.
_Avoid_: smart cal, auto cal

**Arc**, **Flat**:
Smart GCAL kinds taken during the night next to the science data they calibrate.

**Day Baseline**, **Night Baseline**:
Smart GCAL kinds that stand on their own: baseline calibrations taken for the instrument
configuration, during the day or the night respectively, not tied to a particular science
exposure.
_Avoid_: basecal, baseline cal

**Insert Calibration**:
The observer's act of adding the GCAL steps for a Smart GCAL kind to the science sequence
of a loaded observation, next in line after the step being or last executed, with that
step's instrument configuration. It makes the sequence Customized.
_Avoid_: add cal, insert step

**Customized Sequence**:
A sequence that has been edited by hand after the ODB generated it. The ODB stops
regenerating it from the Observing Mode. Inserting a calibration is one way a sequence
becomes Customized; there is no way to undo an insertion from Observe.
_Avoid_: edited sequence, manual sequence

**Daytime Calibration**:
A staff-created calibration observation with no target, guide star, ITC or acquisition,
whose Observing Mode is a Gemini instrument plus an ordered list of Daytime Calibration
Sets. Created as GMOS North; the instrument may be switched to any instrument that supports
Daytime Calibration Sets.
_Avoid_: day cal (the step-level observe class), daytime obs.

**Daytime Pinhole**:
A system-generated calibration observation taken for one GNIRS science observation. It
carries a copy of the science observation's GNIRS mode, has no target and uses no ITC,
and lives in the science observation's per-observation calibration group. Nobody can edit
it. Not a Daytime Calibration (staff hand-made, its own mode).
_Avoid_: pinhole observation, daytime calibration (the staff-made observation).

**Daytime Flat**:
A system-generated calibration observation taken for one Flamingos-2 imaging science
observation. It carries a copy of the science observation's Flamingos-2 imaging mode, has
no target and uses no ITC, and lives in the science observation's per-observation
calibration group. Its sequence is one daytime flat per distinct science filter. Nobody
can edit it. It behaves like a Daytime Pinhole. Not a Daytime Calibration.
_Avoid_: imaging flat (the step kind, not the observation), daytime calibration (the
staff-made observation).

**Daytime Calibration Set**:
One ordered row of a Daytime Calibration: a kind (Bias, Dark, Flat, Arc or Daytime
Observe), an exposure count, a GCAL lamp setup for Flats and Arcs, and one Instrument
Setup. The ODB turns each row into one atom of identical day-cal steps. Rows are editable
only until the sequence is Materialized; afterwards they are frozen.
_Avoid_: configuration (reserved for a candidate instrument setup), configuration set,
calibration set (alone: the night-time estimating unit), template, generator.

**Instrument Setup**:
The single instrument state a Daytime Calibration Set is taken in: exposure time, readout,
binning, ROI and, for kinds that use the optics, FPU, disperser, central wavelength and
filter. A Bias has no exposure time; a Bias or Dark has no optics.
_Avoid_: dynamic config (the storage shape), base config.

**Materialized Sequence**:
A sequence the ODB has stored rather than generated on demand: after the first visit or a
hand edit (a Customized Sequence). A Daytime Calibration with a Materialized Sequence no
longer takes its steps from its Daytime Calibration Sets.
_Avoid_: stored sequence, frozen sequence.
