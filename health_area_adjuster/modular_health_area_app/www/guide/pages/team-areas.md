# Team Areas

This works the same way as [Health Areas](health-areas), but one level down — you're dividing a single, already-submitted health area into team-level territories, one per outreach team, each covering **~800 children**.

**Team areas are mapped one health area at a time.** Each health area gets its own separate team map, worked on and submitted independently — if a district has four health areas, you go through the full process below four times, once per health area, not once for the whole district.

## Getting to a health area's team map

From the [Introduction](dashboard) tab, click the **Team Areas** button on the district's row. Since a district can have several health areas, you're first asked which one to work on:

![The "choose a health area" modal listing Belet Weyne's four health areas, each with an Open button](images/team-areas-choose-health-area.png)
<p class="img-caption">One health area = one team map. Pick which one you're working on.</p>

Clicking **Open** on a health area brings up the same kind of version picker used on the [Introduction](dashboard) tab — **Continue with published** if a team map already exists for that health area, a dropdown of prior drafts, or **Start blank**. Before the map opens, you're shown a confirmation step for the population estimate and team count (see below), then **Continue** takes you into the map itself.

## How team allocation works

Team areas are generated the same way health areas are — by propagating outward across terrain and travel conditions (roads, rivers, slope, land cover) from a set of seed points, not by straight-line distance. The difference is where the seeds come from and what they're trying to balance:

- **Health areas** propagate outward from each SIA coordination site.
- **Team areas** propagate outward from seed points placed using the health area's own population distribution, so that once each team's area has grown outward from its seed, every team ends up with a roughly *even population load* — not just an even share of land.

Before generating, you confirm or adjust the population estimate and team count that this split is based on:

![The "Team planning for Hawa Tako Health Center" dialog, showing a WorldPop estimate of 3,917, an editable Population estimate field, Recommended teams of 5 (calculated as ceil(3,917 ÷ 800)), and an editable Number of teams field](images/team-areas-planning-confirm.png)
<p class="img-caption">Recommended teams = ceil(population estimate ÷ 800 target per team). Both fields are editable before generating.</p>

- **Population to use (under-5)** — pre-filled with the health area's Target Population: its Field Target U5 if one was entered, otherwise Scaled WorldPop U5 (or WorldPop U5 if the district has no In-Scope Field U5). Editable if you have a better figure for this session.
- **Number of teams** — pre-filled with the recommended count, but editable directly — this is what actually controls how many team areas get generated, regardless of what's recommended.

## Painting and renaming

Same tools as [Health Areas](health-areas). Select a team from the table on the right, paint cells onto it with the brush, then refine.

<div class="mechanics-box">
<span class="mechanics-label">Mapping mechanics</span>
<p>Select a team from the table, size the brush, and drag on the map to paint a rough shape. Then use the Smoothness/Stiffness sliders, Clean Up Boundaries, or drag individual vertices to refine it. See <a href="mapping-mechanics">Mapping Mechanics</a> for the full walkthrough, with screenshots of both steps.</p>
</div>

![The Team Areas map for Hiran Regional Hospital, with Team 1, Team 2, and Team 3 already painted, Team 3 selected and highlighted yellow, and the Legend & Population table showing each team's WorldPop U5 population](images/team-areas-painting.png)
<p class="img-caption">Selecting a team's row (Team 3, highlighted) shows its painted area on the map — same interaction as health area painting.</p>

**Numbers and names** — team areas are called Team area 1, Team area 2 and so on, numbered so that each one is next to the one before where the map allows it. Click a name in the table to change it. Typing just a number is enough: 5 means Team area 5. If that number is already used, the two team areas swap. After changing the map, click **Renumber Team Areas** to number them again; team areas you gave a name of their own keep it.

![The same team map with "Team 3" renamed to "Shabelle PHU Team" — the renamed team's row is highlighted yellow in the table and its area is still shown yellow on the map](images/team-areas-renamed.png)
<p class="img-caption">Team 3 renamed to "Shabelle PHU Team" — renaming doesn't change which cells belong to the team, just its label.</p>

**Show WorldPop U5 Population** and **Boundaries only** work the same as on other tabs — useful together to see population density under the team boundaries without the fill color obscuring it. **Save** and **Save Refinements** work exactly as they do for health areas — confirming your work without submitting yet.

## Submitting and setting as published

**Submit Team Areas** saves the team-area boundaries for all teams worked on so far to the database.

The **Team Population Targets** dialog then lets you enter a **Field Target U5** for any team. A team without one shows its WorldPop share of the health area's Target Population. A team's Field Target U5 replaces that team's figure only — it doesn't change the health area's own Target Population or any other team's, so team figures don't have to add up to the health area's total. Leave a team blank to keep its estimate.

You can reopen this dialog at any time — including on a team map that's already published — from **Edit team Field Target U5s** in the **Population figures** box above the team table. Saving it only changes population figures, never the team boundaries, and doesn't create a new version.

After that, you're asked whether to publish this version as the health area's active team map:

![The "Team areas submitted" dialog asking "Set this submission as Hiran Regional Hospital's published team map?" with Not now and Set as published buttons](images/team-areas-set-as-current.png)
<p class="img-caption">Submitting saves the draft either way — Set as published is what actually publishes it.</p>

- **Set as published** — publishes this version as the health area's active team map. This is also what triggers the 🔒 **locked** indicator on the [Introduction](dashboard) tab, since a published team map locks its parent health-area boundary against being swapped for a different version.
- **Not now** — the submission is still saved as a draft you (or someone else) can pick up later from the version picker, but it doesn't become the active team map yet.

Each health area has its own independent team-area version history, separate from every other health area in the district.

## Drawing from where teams went

The team planning window also offers the tracks of earlier campaigns, if the district boundary hasn't changed and the number of team areas is the number of teams that worked in the health area. Each team area keeps its team's number from that campaign. Where several teams worked in the same places and none clearly led, the app says so, and travel and population may give a better starting map. **Draw Again** opens the window again; the new team areas replace the ones on screen, with their names and Field Target U5.
