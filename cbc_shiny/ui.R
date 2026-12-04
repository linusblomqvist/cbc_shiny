library(shiny)
library(shinythemes)
library(shinydashboard)
library(plotly)

# load dataset
df <- readRDS("sb_cbc_df.rds")
df_effort <- readRDS("df_effort.rds")
tot_count_by_year <- readRDS("tot_count_by_year.rds")
tot_sp <- readRDS("tot_sp_df.rds")

ui <- navbarPage("Santa Barbara CBC", theme = shinytheme("flatly"),
                 tags$head(includeHTML("google-analytics.Rhtml")),
                 
                 tabPanel(title = "Count by species",
                          sidebarLayout(      
                            # Define the sidebar with one input
                            sidebarPanel(
                              # Starts empty so the placeholder shows that the box takes typing
                              selectizeInput("species", "Species:",
                                             choices = unique(df$common_name),
                                             options = list(
                                               placeholder = "Start typing a species name...",
                                               onInitialize = I('function() { this.setValue(""); }')
                                             ))
                            ),
                            
                            # Create a spot for the barplot
                            mainPanel(
                              plotlyOutput("trendline")
                            )
                          )
                 ),
                 
                 tabPanel("Effort",
                          plotlyOutput("effort")),
                 
                 tabPanel("Total species",
                          plotlyOutput("tot_sp")),
                 
                 tabPanel("Total # individuals",
                          plotlyOutput("tot_count")),
                 
                 tabPanel("Data processing",
                          HTML("<p>Data from National Audubon Society (<a href = https://netapp.audubon.org/CBCObservation/Historical/ResultsByCount.aspx>here</a>). Web app by Linus Blomqvist (code <a href = https://github.com/linusblomqvist/cbc_shiny>here</a>).<br><br>
                         The raw data have been adjusted in several ways:<br>
<ul>
<li>Species names and order follow the ABA Checklist (version 8.18). Species have been renamed following taxonomic changes, so what is referred to as 'Cattle Egret' in the raw data has been renamed 'Western Cattle-Egret.' In similar fashion, 'Pacific-slope/Cordilleran Flycatcher (Western Flycatcher)' has been merged with 'Pacific-slope Flycatcher' into the current 'Western Flycatcher.'</li>
<li>Subspecies (or subspecies groups) have been merged with the species. For example, Northern Flicker (Red-shafted) has been folded into Northern Flicker. Four groups are shown separately instead and not included in their species: Northern Flicker (Yellow-shafted), Dark-eyed Junco (Slate-colored), Dark-eyed Junco (Gray-headed) and Green-winged Teal (Eurasian).</li>
<li>Spuhs and slashes that refer to a single species in this area have been folded into that species. For example, 'jay sp.' refers to Western (now California) Scrub-Jay in the years before 1996, and 'towhee sp.' to California Towhee before 1989. Similarly, 'Plain Titmouse' has been folded into Oak Titmouse, 'Rufous-sided Towhee' into Spotted Towhee, and 'Glossy/White-faced Ibis' into White-faced Ibis.</li>
<li>Some slashes and spuhs are shown as their own series, such as 'Western/Clark's Grebe,' 'Rufous/Allen's Hummingbird' and 'jaeger sp.' All other spuhs (such as 'scoter sp.'), slashes and hybrids have been removed.</li>
<li>Species never reported with a count above zero have been removed.</li>
<li>Some corrections have been made. In some cases, there are obvious errors: in 1967, 230 Yellow-shafted Northern Flickers were reported and no other flickers, so they have been counted as Northern Flicker; likewise, the 450 Common Ravens reported that year (and no American Crows) have been counted as American Crow. Two 2020 counts (Orange-crowned Warbler and White-crowned Sparrow) have been replaced with figures from the local count compiler, which differ from those in the Audubon data. Cackling Goose is shown as NA before 2004, when it was split from Canada Goose.</li>
<li>For other outliers and suspicious records, I have cross-checked with Paul Lehman's <a href = 'http://sbcobirding.com/lehmanbosbc.html'>Birds of Santa Barbara County</a>, and replaced some records deemed incorrect in this publication with NA. Manx Shearwater has been removed, as Lehman lists no confirmed December records. In some cases where misidentification was deemed likely by Lehman, I have replaced the species with slashes: all Short-billed Dowitcher records have been combined into 'Short-billed/Long-billed Dowitcher,' and Yellow-bellied Sapsucker records from 1961 to 1985 have been moved to 'Yellow-bellied/Red-naped Sapsucker.'</li>
<li>'Total species' counts species only, leaving out the slashes, spuhs and subspecies groups shown separately. 'Total # individuals' includes every individual reported, including spuhs, slashes and hybrids, and is not affected by the corrections.</li>
</ul><p>"))
)
