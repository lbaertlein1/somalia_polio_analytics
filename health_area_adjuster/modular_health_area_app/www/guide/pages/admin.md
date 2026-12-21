# Admin

Admin functions are for setting up users, campaigns, and data sources — most day-to-day mapping work doesn't need this tab.

![The Admin Panel with the Users table (admin and Luke accounts), the Campaigns table (Practice Campaign and Aug SNID 2026, both Active), and the top of the District progress table showing districts with their Health Areas and Team Areas counts](images/admin-panel-overview.png)
<p class="img-caption">The three main tables on the Admin Panel: Users, Campaigns, and District progress.</p>

## Users

Add, edit, or delete users. Each user has a username, display name, role (**user** or **admin**), and password. Users aren't scoped to specific districts — any authenticated user can work on any district. The built-in `admin` account can't be deleted.

## Campaigns

Create new campaigns (name + optional description) and toggle each one **Active**/**Inactive** from the campaign table. **Edit** changes a campaign's name, start date and description. **Manage districts** is where each campaign's districts and their scope are configured — see below.

### Manage districts

![The Manage districts modal for a campaign, showing the Campaign extent URL field at the top, and a scrollable list of districts grouped by region, each with a checkbox and Full district / Partial (paint scope) radio buttons](images/admin-manage-districts-modal.png)
<p class="img-caption">Every district in the country is listed here — check the ones assigned to this campaign, and set each one Full or Partial.</p>

The **Campaign extent URL** field is the outer boundary for this campaign as a whole — an admin sets it once per campaign, as a URL to a feature service, and it defines the outer bound of scope for every district in that campaign that's set to Partial.

Every district goes through the [Campaign Scope](campaign-scope) stage, between Landmarks and Facilities — that's where the in-scope boundary is painted and the district's **In-Scope Field U5** (the field under-5 figure for the in-scope area) can be entered. This setting only decides where that stage starts:

- **Full district** — Campaign Scope starts with the whole district In Scope. If nothing needs excluding, the user can submit it as it is.
- **Partial (paint scope)** — Campaign Scope starts from the campaign extent URL above, clipped to this district, where available, or the whole blank district otherwise — from there it's the campaign team that paints in/out the actual in-scope boundary by hand.

### Team areas on or off

Each campaign either includes team areas or doesn't. New campaigns leave them out unless **Include team areas** is ticked when the campaign is created, and the **Turn team areas on/off** button in the campaign table changes it later.

When team areas are off, they are hidden from the campaign's pages, maps and exports, and a district is complete once its health areas are published. Health areas can be published again at any time. Existing team maps are kept. If team areas are turned back on, any team map whose health areas have been republished since is unpublished and kept as a draft.

### Carry forward

When you assign a district to a campaign for the first time, if that district has a published health/team area map in some *other* campaign, you'll be offered the option to carry that work forward — bringing in the most recent published health area map (and any published team area maps) and marking them published in the new campaign too. Districts with nothing to carry forward from just start blank.

## District progress

A table of every district in the selected campaign with its current status. **Click a row** to open the District Review modal for that district.

![The Belet Weyne District Review modal, showing a boundary preview map colored by health area, a Population & team targets table, and a Health area versions table with two rows — one Published (Unshare/Archive) and one not (Publish/Archive)](images/admin-district-review-modal.png)
<p class="img-caption">This is where an admin sees every version anyone has worked on for a district, and controls which one is actually published.</p>

The modal shows:

- A boundary preview map of the published health-area version.
- Population and team targets for that version, per health area: **WorldPop U5**, **Scaled WorldPop U5** (only when the district has an In-Scope Field U5), **Field Target U5**, Recommended Teams, and Field Requested Teams. See the [Glossary](reference) for what each population figure means.
- Full health-area version history, one row per version, with:
  - **Owner** — who created that version.
  - **Published** — whether this is the version currently published and live in the tool.
  - **Publish** — publishes this version instead, replacing whichever one was published. Only shown on versions that aren't already published.
  - **Unshare** — un-publishes the published version, taking it back out of "published" status without deleting it. This is the action needed before a different health-area version can be published for a district whose team areas are locked (see the 🔒 locked indicator on [Introduction](dashboard)) — unsharing first, then publishing the new version, avoids orphaning team-area work built on the old boundary.
  - **Archive** — retires a version so it's no longer offered in the version picker, without deleting its data outright.
- Full team-area version history, broken out by health area, with the same Owner/Published/Publish/Unshare/Archive controls.

In short: any user can draft and submit a version, but it's the admin, from here, who decides which submitted version actually counts as the district's official, published one.

## Generation settings

![The Generation settings table, showing target_pop_per_health_area (4000.00, "Target under-5 population per health area") and target_pop_per_team (800.00, "Target under-5 population per team area"), and the Data source URLs section below it with Subdivisions, Settlement extents, and IDP settlements source URL fields](images/admin-generation-settings.png)
<p class="img-caption">These two settings are what the Recommended Teams / Recommended Sites calculations on other tabs are based on.</p>

An editable table of campaign-wide settings that drive the recommended-count calculations seen elsewhere in the tool — **target_pop_per_health_area** (used on [Facilities](facilities)'s Recommended sites figure and [Health Areas](health-areas)'s Recommended Teams) and **target_pop_per_team** (used on [Team Areas](team-areas)'s Recommended teams). Edit values directly in the table, then **Save changes**.

## Data source URLs

Global default URLs for external data feeds:

- **Subdivisions source URL**
- **Settlement extents source URL** — WHO-defined built-up-area extents shown as context on maps; this never affects scope, propagation, or population figures.
- **IDP settlements source URL**

Health-facility (ODK/Kobo) endpoints are configured outside the tool (in the server's `.env` file), not here. The **campaign extent URL** is *not* set globally — it's configured per campaign, in each campaign's own Manage Districts modal (see above).

## Access

If you don't see an Admin tab, you don't have admin access — reach out to whoever manages the tool for your team if you need something changed here.
