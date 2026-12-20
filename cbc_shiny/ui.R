library(shiny)
library(shinythemes)
library(shinydashboard)
library(plotly)

# load dataset
df <- readRDS("sb_cbc_df.rds")
df_effort <- readRDS("df_effort.rds")
tot_count_by_year <- readRDS("tot_count_by_year.rds")
tot_sp <- readRDS("tot_sp_df.rds")

# Each tab's value is its name in the URL, e.g. "?tab=effort" (see server.R).
# Changing one breaks existing links to that tab.
#
# The UI is a function so that the page can open with the tab and species in the
# URL already selected. Without one, or with an unknown one, it opens on the
# first tab with an empty Species box.
ui <- function(request) {
query <- parseQueryString(request$QUERY_STRING)

navbarPage("Santa Barbara CBC", id = "tab", selected = query$tab, theme = shinytheme("flatly"),
                 tags$head(includeHTML("google-analytics.Rhtml")),
                 
                 tabPanel(title = "Count by species", value = "count-by-species",
                          sidebarLayout(      
                            # Define the sidebar with one input
                            sidebarPanel(
                              # The empty choice comes first, so that without a species in the URL
                              # the placeholder shows that the box takes typing
                              selectizeInput("species", "Species:",
                                             choices = c("", unique(df$common_name)),
                                             selected = query$species,
                                             options = list(
                                               placeholder = "Start typing a species name..."
                                             ))
                            ),
                            
                            # Create a spot for the barplot
                            mainPanel(
                              plotlyOutput("trendline"),
                              # Shown only for species with adjusted numbers
                              uiOutput("species_note")
                            )
                          )
                 ),
                 
                 tabPanel("Effort", value = "effort",
                          plotlyOutput("effort")),
                 
                 tabPanel("Total species", value = "total-species",
                          plotlyOutput("tot_sp"),
                          # Short version of "Totals" under "Data processing"; keep the two in step
                          tags$p(tags$strong("Note: "),
                                 "These totals count species only, leaving out slashes and spuhs (such as 'jaeger sp.'). Audubon's own totals appear to also count a slash or spuh when none of the species it covers was recorded that year, so the two can differ by a few species (never by more than 3 in 1990 to 2024, the years with an Audubon total to compare with). See the Data processing tab for details.",
                                 style = "margin-top: 15px; color: #555555;")),
                 
                 tabPanel("Total # individuals", value = "total-individuals",
                          plotlyOutput("tot_count"),
                          # Short version of "Totals" under "Data processing"; keep the two in step
                          tags$p(tags$strong("Note: "),
                                 "These totals include every individual reported, including slashes, spuhs and hybrids. They come from the raw data, so the corrections made to individual species do not affect them. The one exception is 2020, which uses the local count compiler's figures for Orange-crowned Warbler and White-crowned Sparrow in place of Audubon's. See the Data processing tab for details.",
                                 style = "margin-top: 15px; color: #555555;")),
                 
                 tabPanel("Data processing", value = "data-processing",
                          # The rules behind the species notes. The notes under the two totals
                         # graphs are short versions of "Totals" here; keep them in step.
                         HTML("<div style = 'max-width: 900px;'>
<p>Data from National Audubon Society (<a href = 'https://netapp.audubon.org/CBCObservation/Historical/ResultsByCount.aspx'>here</a>). Web app by Linus Blomqvist (code <a href = 'https://github.com/linusblomqvist/cbc_shiny'>here</a>).</p>
<p>The numbers in this app are Audubon's, adjusted as described below. Every species affected has a note under its graph with the details. Many notes draw on Paul Lehman's <a href = 'http://sbcobirding.com/lehmanbosbc.html'><i>Birds of Santa Barbara County</i></a> and link to his account of that species. The book can also be read in <a href = 'https://linusblomqvist.shinyapps.io/bosbc/' target = '_blank'>this web app</a>.</p>

<h4>Years and names</h4>
<ul>
<li>Years refer to the start of the count season, so 2025 is the 2025-26 count.</li>
<li>Species names and order follow the ABA Checklist (version 8.18). Older names have been updated: 'Cattle Egret' in the raw data is shown as 'Western Cattle-Egret,' and 'House Wren' as 'Northern House Wren.'</li>
<li>Species never reported with a count above zero have been left out.</li>
</ul>

<h4>Subspecies</h4>
<p>Subspecies are included in their species: Northern Flicker (Red-shafted) is part of Northern Flicker. Four groups are shown as their own series instead, and are not included in their species: Northern Flicker (Yellow-shafted), Dark-eyed Junco (Slate-colored), Dark-eyed Junco (Gray-headed) and Green-winged Teal (Eurasian).</p>

<h4>Birds not identified to species</h4>
<p>A slash, such as 'Western/Clark's Grebe,' is a bird that was one of two or more species. A spuh, such as 'jaeger sp.,' is a bird identified only to a group.</p>
<ul>
<li>Where only one of the species is expected here in winter, the birds are counted as that species: 'jay sp.' is California Scrub-Jay, 'Glossy/White-faced Ibis' is White-faced Ibis, and 'Short-billed/Long-billed Dowitcher' is Long-billed Dowitcher.</li>
<li>A few are shown as their own series, such as 'Western/Clark's Grebe,' 'Rufous/Allen's Hummingbird' (which includes 'Selasphorus sp.') and 'jaeger sp.'</li>
<li>All others, such as 'scoter sp.,' and all hybrids are left out of the species graphs. They are still part of the total number of individuals.</li>
</ul>

<h4>Species that have been split</h4>
<p>Before a split, birds of two or more of today's species were reported under one name. How those earlier birds are shown depends on which species they could have been.</p>
<table class = 'table table-bordered'>
<thead><tr><th>Before the split, the other species was...</th><th>The earlier birds are...</th><th>Example</th></tr></thead>
<tbody>
<tr><td>absent or very rare here</td><td>counted as the species that occurs</td><td>Pacific Wren (split from Winter Wren in 2010), Canada Goose (from Cackling Goose in 2004), Oak Titmouse (from Juniper Titmouse in 1997)</td></tr>
<tr><td>also possible here</td><td>shown as a slash</td><td>'Western/Clark's Grebe' through 1984</td></tr>
</tbody>
</table>
<p>A species is blank, not zero, in the years when it could not be reported separately. A zero means none were reported.</p>

<h4>Doubtful records</h4>
<p>Outliers and suspicious records have been checked against Lehman's <i>Birds of Santa Barbara County</i>.</p>
<table class = 'table table-bordered'>
<thead><tr><th>Situation</th><th>What the app does</th><th>Counted in total species?</th><th>Example</th></tr></thead>
<tbody>
<tr><td>Lehman calls the count an error, but the species was certainly present</td><td>The count is blank</td><td>Yes</td><td>California Thrasher, 1979</td></tr>
<tr><td>Lehman does not accept the report, and the bird's presence is in doubt</td><td>The count is blank</td><td>No</td><td>Common Tern in winter</td></tr>
<tr><td>Lehman only hints at doubt</td><td>Shown as reported</td><td>Yes</td><td>European Starling, 1964</td></tr>
<tr><td>Birds were reported as the wrong species</td><td>Counted as the likely species</td><td>As that species</td><td>450 'Common Ravens' in 1967, counted as American Crow; 'Short-billed Dowitchers' in 1961 to 1981, counted as Long-billed Dowitcher</td></tr>
<tr><td>A better figure is known</td><td>The figure is replaced</td><td>Yes</td><td>Orange-crowned Warbler, 2020, from the local compiler</td></tr>
</tbody>
</table>

<h4>Totals</h4>
<p><b>Total species</b> counts species only. Slashes, spuhs and the four subspecies groups are not counted, even in years when a slash is the only form in which the birds appear. Audubon's own totals appear to also count a slash or spuh when none of the species it covers was recorded that year, so the two can differ: never by more than 3 in 1990 to 2024, the years with an Audubon total to compare with.</p>
<p><b>Total # individuals</b> is every bird reported, taken from Audubon's data before any of the adjustments above. It includes the slashes, spuhs and hybrids left out of the species graphs, and counts that are blank in the graphs. The one exception is 2020, where the compiler's figures for Orange-crowned Warbler and White-crowned Sparrow are used, which adds 1,968 birds.</p>

<h4>The 2025 count</h4>
<p>The 2025 numbers come from the local count compiler's submission to Audubon, not from Audubon's data, and may change slightly after Audubon's review. The count had very poor weather, with strong winds and heavy rain, so many numbers are unusually low. Effort for 2025 is not yet available. Five Swinhoe's White-eyes on the compiler's list have been left out, as Audubon did with those reported in 2023.</p>
</div>"))
)
}
