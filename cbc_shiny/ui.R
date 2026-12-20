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
                          # Short version of the last point under "Data processing"; keep the two in step
                          tags$p(tags$strong("Note: "),
                                 "These totals count species only, leaving out slashes and spuhs (such as 'jaeger sp.'). Audubon's own totals appear to also count a slash or spuh when none of the species it covers was recorded that year, so the two can differ by a few species (never by more than 3 in 1990 to 2024, the years with an Audubon total to compare with). See the Data processing tab for details.",
                                 style = "margin-top: 15px; color: #555555;")),
                 
                 tabPanel("Total # individuals", value = "total-individuals",
                          plotlyOutput("tot_count"),
                          # Short version of the last point under "Data processing"; keep the two in step
                          tags$p(tags$strong("Note: "),
                                 "These totals include every individual reported, including slashes, spuhs and hybrids. They come from the raw data, so the corrections made to individual species do not affect them. The one exception is 2020, which uses the local count compiler's figures for Orange-crowned Warbler and White-crowned Sparrow in place of Audubon's. See the Data processing tab for details.",
                                 style = "margin-top: 15px; color: #555555;")),
                 
                 tabPanel("Data processing", value = "data-processing",
                          HTML("<p>Data from National Audubon Society (<a href = https://netapp.audubon.org/CBCObservation/Historical/ResultsByCount.aspx>here</a>). Web app by Linus Blomqvist (code <a href = https://github.com/linusblomqvist/cbc_shiny>here</a>).<br><br>
                         The raw data have been adjusted in several ways. Species affected by a specific adjustment have a note under their graph.<br>
<ul>
<li>Years refer to the start of the count season, so 2025 is the 2025-26 count. The 2025 numbers come from the local count compiler's submission to Audubon, not from Audubon's data, and may change slightly after Audubon's review. The 2025 count had very poor weather, with strong winds and heavy rain, so many counts are unusually low. Effort for 2025 is not yet available. Five Swinhoe's White-eyes on the compiler's list have been left out, as Audubon did with those reported in 2023.</li>
<li>Species names and order follow the ABA Checklist (version 8.18). Species have been renamed following taxonomic changes, so what is referred to as 'Cattle Egret' in the raw data has been renamed 'Western Cattle-Egret.' In similar fashion, 'Pacific-slope/Cordilleran Flycatcher (Western Flycatcher)' has been merged with 'Pacific-slope Flycatcher' into the current 'Western Flycatcher.'</li>
<li>Subspecies (or subspecies groups) have been merged with the species. For example, Northern Flicker (Red-shafted) has been folded into Northern Flicker. Four groups are shown separately instead and not included in their species: Northern Flicker (Yellow-shafted), Dark-eyed Junco (Slate-colored), Dark-eyed Junco (Gray-headed) and Green-winged Teal (Eurasian).</li>
<li>Spuhs and slashes that refer to a single species in this area have been folded into that species. For example, 'jay sp.' refers to Western (now California) Scrub-Jay in the years before 1996, and 'towhee sp.' to California Towhee before 1989. Similarly, 'Plain Titmouse' has been folded into Oak Titmouse, 'Rufous-sided Towhee' into Spotted Towhee, and 'Glossy/White-faced Ibis' into White-faced Ibis.</li>
<li>Some slashes and spuhs are shown as their own series, such as 'Western/Clark's Grebe,' 'Rufous/Allen's Hummingbird' and 'jaeger sp.' Birds reported as 'Selasphorus sp.' are included in 'Rufous/Allen's Hummingbird.' All other spuhs (such as 'scoter sp.'), slashes and hybrids have been removed.</li>
<li>Species never reported with a count above zero have been removed.</li>
<li>Some corrections have been made. In some cases, there are obvious errors: in 1967, 230 Yellow-shafted Northern Flickers were reported and no other flickers, so they have been counted as Northern Flicker; likewise, the 450 Common Ravens reported that year (and no American Crows) have been counted as American Crow, and the 19 Glaucous Gulls (and no Glaucous-winged Gulls) as Glaucous-winged Gull. Two 2020 counts (Orange-crowned Warbler and White-crowned Sparrow) have been replaced with figures from the local count compiler, which differ from those in the Audubon data.</li>
<li>For other outliers and suspicious records, I have cross-checked with Paul Lehman's <a href = 'http://sbcobirding.com/lehmanbosbc.html'>Birds of Santa Barbara County</a>, and replaced records that he considers in error, or winter reports that he does not accept, with NA. Where he only hints at doubt, the count is shown as reported. In both cases the species has a note under its graph. Manx Shearwater, reported only in 1977, 1978, 1979 and 1981, has been counted as Black-vented Shearwater: the two were one species until the early 1980s, and Manx is extremely rare here. Short-billed Dowitchers were, according to Lehman, 'erroneously but regularly reported' on Santa Barbara counts, so all Short-billed Dowitcher records have been combined into 'Short-billed/Long-billed Dowitcher.'</li>
<li>Some species were counted together before they were split. Western and Clark's Grebe were one species, 'Western Grebe,' until 1985: records up to 1984 are shown as 'Western/Clark's Grebe.' Yellow-bellied, Red-naped and Red-breasted Sapsucker were one species, 'Yellow-bellied Sapsucker,' until the early 1980s: those records are shown as 'Yellow-bellied/Red-naped/Red-breasted Sapsucker' for 1961 to 1981 and, once Red-breasted had been split off, as 'Yellow-bellied/Red-naped Sapsucker' for 1982 to 1984. Birds reported as Xantus's Murrelet, which was split in 2012, are shown as 'Scripps's/Guadalupe Murrelet,' and those reported as Lesser Golden-Plover, split in 1993, as 'American/Pacific Golden-Plover.' Pacific and Winter Wren were one species until 2010, and those birds are shown as Pacific Wren, except for one photographed Winter Wren in 2008. Canada and Cackling Goose were one species until 2004, and those birds are shown as Canada Goose, since Cackling Goose was very rare here before the late 1990s. Cassin's and Plumbeous Vireo were part of Solitary Vireo until 1997; four birds reported only as Solitary Vireo are not shown. The species themselves are shown as NA in the years when they could not be reported separately.</li>
<li>'Total species' counts species only, leaving out the slashes, spuhs and subspecies groups shown separately. This differs from Audubon's own species totals, which appear to also count a slash or spuh when none of the species it covers was recorded that year (for example, 'jaeger sp.' in a year with no jaeger identified to species), so the totals here can differ from Audubon's by a few species (never by more than 3 in 1990 to 2024, the years with an Audubon total to compare with). A regularly occurring species whose count was replaced with NA because the number, not the bird's presence, is in doubt (such as California Thrasher in 1979) is still counted as present; its note says so. 'Total # individuals' includes every individual reported, including spuhs, slashes and hybrids. It comes from the raw data and is not affected by the corrections, with one exception: the 2020 total uses the compiler's figures for Orange-crowned Warbler and White-crowned Sparrow mentioned above, which adds 1,968 birds to Audubon's total for that year.</li>
</ul><p>"))
)
}
