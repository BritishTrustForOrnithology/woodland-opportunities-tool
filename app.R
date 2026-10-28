# Woodland Opportunities: user interface and server.
# Packages, data, theme and helper functions are in R/, which Shiny loads
# before this file.

# ----------------------------
# 6. UI
# ----------------------------

results_jump_bar <- function(target_id, heading, detail) {
  tags$a(
    href = paste0("#", target_id),
    class = "results-jump-bar",
    onclick = paste0(
      "var target=document.getElementById('", target_id, "');",
      "if(target){target.scrollIntoView({behavior:'smooth',block:'start'});",
      "target.querySelectorAll('.accordion-button.collapsed').forEach(",
      "function(button){button.click();});}",
      "return false;"
    ),
    tags$span(
      class = "results-jump-copy",
      tags$strong(heading),
      tags$span(detail)
    ),
    tags$span(class = "results-jump-arrow", HTML("&darr;"))
  )
}

results_table_button <- function(target_id) {
  tags$a(
    href = paste0("#", target_id),
    class = "btn btn-secondary w-100 results-table-button",
    onclick = paste0(
      "var target=document.getElementById('", target_id, "');",
      "if(target){target.scrollIntoView({behavior:'smooth',block:'start'});",
      "target.querySelectorAll('.accordion-button.collapsed').forEach(",
      "function(button){button.click();});}",
      "return false;"
    ),
    tags$span("See results table"),
    tags$span(class = "results-table-button-arrow", HTML("&darr;"))
  )
}

limitations_paragraphs <- function() {
  tagList(
    tags$p(
      "These predictions are estimates and are subject to uncertainty. This ",
      "uncertainty reflects limitations in the data and statistical models, as ",
      "well as factors affecting bird populations that are not included. The ",
      "maps and downloaded results do not show the uncertainty around individual ",
      "predictions, so small differences between places or scenarios may not ",
      "represent meaningful ecological differences."
    ),
    tags$p(
      "The predictions are based on statistical relationships between current ",
      "species distributions and climate, habitat, land cover and topography. ",
      "They show how abundance could change if the scenario assumptions were ",
      "applied, but do not demonstrate that woodland creation would cause ",
      "the predicted response."
    ),
    tags$p(
      "The models do not include every factor that could affect bird ",
      "populations. These include predation, competition, disturbance, whether ",
      "species can colonise new habitat, and changing conditions along migration ",
      "routes or in wintering areas."
    ),
    tags$p(
      "Some future-climate predictions are for combinations of temperature ",
      "and rainfall that are not currently experienced in Britain. These are ",
      "extrapolations and may be less reliable. The climate novelty map on the ",
      "Uncertainty tab shows where this applies."
    ),
    tags$p(
      "Additionally, this tool does not assess whether woodland creation or ",
      "tree planting is suitable or practical in a particular location."
    )
  )
}

wader_comparison_limitations_paragraphs <- function() {
  tagList(
    tags$p(
      "The woodland bird and wader maps are separate modelling exercises. ",
      "They show different measures, so their colours and class numbers should ",
      "not be considered directly comparable."
    ),
    tags$p(
      "Areas where high values overlap indicate places where potential benefits ",
      "for woodland birds and the current importance of land for breeding waders ",
      "may need to be considered together. They do not show that woodland ",
      "creation would benefit woodland birds or harm waders at a particular site."
    ),
    tags$p(
      "The wader maps show current modelled relative density. They do not predict ",
      "how waders would respond to woodland creation or climate change. Both sets ",
      "of maps are estimates and do not show uncertainty around individual ",
      "locations. These broad mapped patterns may conceal important local ",
      "variation, i.e. there may be areas of high wader density that are not shown ",
      "on these maps."
    ),
    tags$p(
      "These maps also do not include other ecological constraints, such as ",
      "protected habitats, other protected species or other site-specific factors."
    )
  )
}

custom_area_limitations_paragraphs <- function() {
  tagList(
    tags$p(
      "Custom-area boundaries may not match exact site, ownership or ",
      "administrative boundaries."
    ),
    tags$p(
      "These predictions are mapped at 2 × 2 km tetrad resolution, so results ",
      "for areas containing only a few tetrads may therefore be strongly ",
      "influenced by individual cells. These prediction summaries can conceal ",
      "important variation within the area and do not identify where in a ",
      "tetrad particular values occur."
    ),
    tags$p(
      "Information on site designations, protected species and other ecological ",
      "or land-use constraints are not included in this tool, and the tool does ",
      "not provide information on whether woodland creation or tree planting is ",
      "suitable at a site."
    )
  )
}

woodland_index_explanation <- function() {
  tagList(
    tags$p(
      "An index combines the predicted responses of several species into one ",
      "measure; it is not a count of birds. The grouped indices summarise ",
      "predictions for several species. Before ",
      "the species are combined, each is scaled against its own typical high ",
      "baseline abundance. Every species is then given equal weight, so the ",
      "most abundant species does not dominate the index."
    ),
    tags$ul(
      tags$li(
        tags$strong("Declining woodland bird index: "),
        "all nine focal species — Bullfinch, Spotted Flycatcher, Redstart, ",
        "Mistle Thrush, Song Thrush, Wood Warbler, Willow Warbler, Garden ",
        "Warbler and Tree Pipit."
      ),
      tags$li(
        tags$strong("Shrub-favouring bird index: "),
        "Bullfinch, Willow Warbler, Garden Warbler and Tree Pipit."
      ),
      tags$li(
        tags$strong("Mature woodland bird index: "),
        "Spotted Flycatcher, Redstart, Mistle Thrush, Song Thrush and Wood ",
        "Warbler."
      )
    )
  )
}

wader_index_explanation <- function() {
  tagList(
    tags$p(
      tags$strong("Curlew index: "),
      "source class values are averaged across the available 1 km squares ",
      "in each 2 km tetrad, then assigned to the nearest class from 1 to 5."
    ),
    tags$p(
      tags$strong("Farmland wader index: "),
      "the source values for Curlew, Redshank, Oystercatcher, Snipe and ",
      "Lapwing are given equal weight, averaged and assigned to the nearest ",
      "class from 1 to 5."
    ),
    tags$p(
      tags$strong("All-wader index: "),
      "the source values for all ten species are given equal weight, averaged ",
      "and assigned to the nearest class from 1 to 5. The species are Curlew, ",
      "Lapwing, Redshank, Snipe, Oystercatcher, Golden Plover, Dunlin, Ringed ",
      "Plover, Common Sandpiper and Greenshank."
    ),
    tags$p(
      "For all three wader indices, 1 = Very low, 2 = Low, 3 = Moderate, ",
      "4 = High and 5 = Very high."
    )
  )
}

map_guidance_accordion <- function(
  title = "About this map",
  ...,
  include_woodland_indices = TRUE,
  include_wader_indices = FALSE,
  include_limitations = TRUE,
  limitations_content = limitations_paragraphs()
) {
  accordion(
    class = "map-guidance-accordion",
    open = FALSE,
    multiple = TRUE,
    accordion_panel(
      title,
      tags$div(class = "tab-intro", ...)
    ),
    if (isTRUE(include_woodland_indices)) {
      accordion_panel(
        "About the woodland bird indices",
        tags$div(
          class = "tab-intro",
          woodland_index_explanation()
        )
      )
    },
    if (isTRUE(include_wader_indices)) {
      accordion_panel(
        "About the wader indices",
        tags$div(
          class = "tab-intro",
          wader_index_explanation()
        )
      )
    },
    if (isTRUE(include_limitations)) {
      accordion_panel(
        "Limitations",
        tags$div(
          class = "prediction-caveat",
          role = "note",
          limitations_content
        )
      )
    }
  )
}

download_warning_body <- function() {
  limitations_paragraphs()
}

ui <- fluidPage(
  theme = app_theme,
  app_css,
  nav_order_script,

  tags$div(class = "top-strip"),
  tags$header(
    class = "site-header",
    bto_app_title
  ),

  tags$main(
    class = "page-content",
    tags$div(
      class = "woodland-tabs",
      navset_tab(
        id = "woodland_tabs",

  nav_panel(
    "About",
    layout_columns(
      card(
        card_body(
          accordion(
            class = "about-accordion",
            open = "Summary",
            multiple = TRUE,
            accordion_panel(
              "Summary",
              tags$p(
                tags$strong("The question it answers: "),
                "if woodland or tree cover were increased in an area, how might ",
                "declining woodland birds respond, now and under future climate ",
                "conditions?"
              ),
              tags$p(
                tags$em("Woodland Opportunities"),
                " supports early-stage exploration of the potential consequences ",
                "of woodland creation and tree planting. It provides predictions of ",
                "how nine declining woodland ",
                "bird species could respond to woodland expansion and, for six of ",
                "these species, increased tree cover outside woodland. The climate ",
                "and woodland-expansion predictions can also be viewed as three ",
                "grouped indices. Users can explore how these predicted ",
                "responses vary among places, woodland types, stages of development ",
                "and climate periods."
              ),
              tags$p(
                "Users can view maps and extract predictions for predefined areas ",
                "or areas they draw themselves. The tool does not show where land ",
                "is suitable for planting or recommend planting in a particular ",
                "place. Results should be considered alongside local ecological ",
                "knowledge and information about protected habitats, peat, soils, ",
                "land ownership and other environmental and social constraints."
              ),
              tags$p(
                tags$strong("Example uses: "),
                "compare how different woodland types affect the birds (",
                tags$em("View scenarios"), "); get results for a local ",
                "authority or an area you draw (", tags$em("Select an area"),
                "); check how far to trust the predictions (",
                tags$em("Uncertainty"), "). The ", tags$em("Case studies"),
                " tab works through two examples."
              ),
              tags$p(
                tags$strong("Code and data: "),
                tags$a(
                  href = "https://github.com/davidjarrett4/woodland-opportunities",
                  target = "_blank", rel = "noopener",
                  "github.com/davidjarrett4/woodland-opportunities"
                ), "."
              )
            ),
            accordion_panel(
              "How it works",
              tags$p(
                "The tool predicts how nine declining woodland bird species could ",
                "respond to different climate and woodland-expansion scenarios. ",
                "Trees outside woodland scenarios are shown for the six species ",
                "whose selected models included trees outside woodland. For each ",
                "scenario, maps show the predicted ",
                "change in bird abundance compared with the baseline for the same ",
                "climate period."
              ),
              tags$p(
                "The scenarios do not predict where woodland will actually be ",
                "created or what type of woodland will be planted. Instead, each ",
                "scenario applies the same rules across all eligible areas in Great ",
                "Britain, or across England for trees outside woodland. This allows ",
                "users to examine the modelled effects within places of interest."
              ),
              tags$p(
                tags$strong("View scenarios"), " has maps for the whole of Great ",
                "Britain, or England for trees outside woodland: ",
                tags$em("Climate baselines"), " (the predicted effect of future ",
                "climate without additional woodland or tree cover), ",
                tags$em("Woodland expansion"), ", ",
                tags$em("Trees outside woodland (England)"), " and ",
                tags$em("Wader comparison"), ". ",
                tags$strong("Select an area"), " gives predictions for an ",
                "area you draw (", tags$em("Custom area"), ") or for a local ",
                "authority or other strategic area (",
                tags$em("Strategic nature areas"), "), and the results can be ",
                "downloaded. Each scenario is described where it is used."
              ),
              tags$p(
                tags$strong("Uncertainty"), " shows where future-climate ",
                "predictions are least reliable and how well each species' model ",
                "predicts in new regions; each map is also labelled with the ",
                "species' model reliability rating. ",
                tags$strong("Case studies"), " gives two worked examples of what ",
                "the tool can show."
              )
            ),
            accordion_panel(
              "Woodland bird indices",
              woodland_index_explanation()
            ),
            accordion_panel(
              "Limitations",
              tags$div(
                class = "prediction-caveat",
                role = "note",
                limitations_paragraphs()
              )
            )
          )
        )
      ),
      col_widths = 12
    ),
    layout_columns(
      card(
        card_header(tags$strong("Project partners")),
        card_body(
          tags$div(
            class = "partner-logos",
            partner_logo(
              "British Trust for Ornithology", "https://www.bto.org", "bto.png",
              label = TRUE
            ),
            partner_logo(
              "University of Cambridge", "https://www.cam.ac.uk", "cambridge.svg"
            ),
            partner_logo(
              "Forestry Commission",
              "https://www.gov.uk/government/organisations/forestry-commission",
              "forestry-commission.jpg"
            ),
            partner_logo("RSPB", "https://www.rspb.org.uk", "rspb.svg")
          ),
          tags$p(
            "The project was funded by the ",
            tags$a(
              href = paste0(
                "https://www.cambridgeconservation.org/projects/",
                "where-will-new-woodlands-yield-the-greatest-benefits-for-",
                "bird-conservation/"
              ),
              target = "_blank", rel = "noopener",
              "Cambridge Conservation Initiative"
            ),
            "."
          ),
          tags$p(
            "Contact: ",
            tags$a(
              href = "mailto:david.jarrett@bto.org",
              "david.jarrett@bto.org"
            )
          )
        )
      ),
      col_widths = 12
    )
  ),

  nav_panel(
    "View scenarios",
    navset_pill(
      id = "view_scenarios_tabs",
      nav_panel(
        "Climate baselines",
        map_guidance_accordion(
          title = "About these predictions",
          tags$p(
            "This tab shows the predicted effect of climate on the distributions of ",
            "the nine focal species and three grouped indices between 2021–2040 and ",
            "2061–2080, assuming habitat ",
            "remains unchanged. The maps show predicted abundance in each period and ",
            "the change between them. These are the climate baselines used in the ",
            "'Woodland expansion' and 'Trees outside woodland' scenarios."
          ),
          tags$p(
            "The two abundance maps use the same colour scale for the selected ",
            "species or index. On the change map, red shows a predicted increase and blue ",
            "shows a predicted decrease. Change is shown relative to a typical high ",
            "abundance for that species. All change maps use a scale from −50% to ",
            "+50%. For example, +20% means the predicted increase equals 20% of the ",
            "abundance of a typically high-abundance tetrad; it is the change ",
            "compared with that reference value, and a 20% rise in the local ",
            "population would be a different quantity."
          ),
          tags$p(
            "Where future-climate predictions are less reliable is shown on the ",
            tags$em("Uncertainty"), " tab."
          )
        ),
        layout_columns(
          card(
            class = "scenario-builder-card",
            height = 720,
            card_body(
              selectInput(
                "climate_comparison_species",
                "Species or index",
                choices = climate_species_choices_named,
                selected = "BF"
              ),
              selectInput(
                "climate_baseline_map_type",
                "Map",
                choices = c(
                  "Current climate" = "current",
                  "2061–2080 climate" = "future_2061_2080",
                  "Relative change" = "relative_change"
                ),
                selected = "current"
              ),
              sliderInput(
                "climate_comparison_opacity",
                "Layer opacity",
                min = 0.2,
                max = 1,
                value = 0.65,
                step = 0.05
              ),
              actionButton(
                "run_climate_comparison",
                "Show map",
                class = "btn-primary w-100"
              ),
              uiOutput("climate_reliability_note")
            )
          ),
          card(
            height = 720,
            leafletOutput("climate_comparison_map", height = 718)
          ),
          class = "scenario-layout",
          col_widths = c(3, 9)
        ),
        results_jump_bar(
          "climate_results_section",
          "Results available below",
          "View the summary for the selected species."
        ),
        tags$div(
          id = "climate_results_section",
          accordion(
            open = FALSE,
            accordion_panel(
              "Results",
              tableOutput("climate_comparison_summary_table")
            )
          )
        )
      ),
      nav_panel(
        "Woodland expansion",
        map_guidance_accordion(
          title = "About these scenarios",
          tags$p(
            "These scenarios show how the predicted abundance of nine declining ",
            "woodland bird species, or three grouped indices, could change under ",
            "four hypothetical types of woodland expansion."
          ),
          tags$p(
            "Each scenario adds up to 40 hectares of woodland to every eligible 2 × 2 ",
            "km tetrad in Britain, equivalent to 10% of its area. Less woodland is ",
            "added where there is insufficient eligible land. Woodland is not added ",
            "above 600 metres or on mapped bog."
          ),
          tags$p(
            "Within eligible tetrads, the model allocates new woodland by reducing ",
            "the mapped area of arable land, grassland, heather and heather grassland. ",
            "This is a modelling assumption that is necessary to consistently produce ",
            "comparable scenarios, not a recommendation that these habitats should be ",
            "converted to woodland. Urban, suburban, wetland and other non-convertible ",
            "habitats are excluded from the scenarios."
          ),
          tags$ul(
            tags$li(
              tags$strong("Broadleaved expansion: "),
              "adds broadleaved woodland."
            ),
            tags$li(
              tags$strong("Conifer expansion: "),
              "adds conifer woodland."
            ),
            tags$li(
              tags$strong("Low-canopy young woodland: "),
              "adds young, low-canopy broadleaved woodland to represent the early ",
              "stages of woodland establishment and the retention of shrubby habitat."
            ),
            tags$li(
              tags$strong("Structurally complex woodland: "),
              "adds woodland with characteristics associated with ancient woodland. ",
              "This represents possible longer-term benefits. It does not assume that ",
              "newly created woodland immediately becomes ancient woodland."
            )
          ),
          tags$p(
            "These scenarios help users compare predicted bird responses among ",
            "locations. They do not show where woodland creation is suitable or ",
            "recommend where woodland should be created."
          ),
          tags$p(
            "The map shows predicted change from the baseline for the same climate ",
            "period. Change is shown relative to a typical high abundance for the ",
            "selected species or index. Red shows an increase and blue shows a decrease. All ",
            "maps use a scale from −50% to +50%. For example, +20% means the ",
            "predicted increase equals 20% of the abundance of a typically ",
            "high-abundance tetrad. The model reliability note under ",
            "the controls shows how well each species' model predicts in new regions."
          )
        ),
        layout_columns(
          card(
            class = "scenario-builder-card",
            height = 820,
            card_body(
            selectInput(
              "management_species",
              "Species or index",
              choices = management_species_choices_named,
              selected = "BF"
            ),
            selectInput(
              "management_climate",
              "Climate",
              choices = management_climate_choices_named,
              selected = "current"
            ),
            selectInput(
              "management_scenario",
              "Scenario",
              choices = management_map_scenario_choices_named,
              selected = "broadleaved_expansion"
            ),
            actionButton(
              "run_management_scenario",
              "Show scenario",
              class = "btn-primary w-100"
            ),
            results_table_button("management_results_section"),
            uiOutput("management_reliability_note"),
            sliderInput(
              "management_opacity",
              "Layer opacity",
              min = 0.2,
              max = 1,
              value = 0.65,
              step = 0.05
            )
            )
          ),
          card(
            height = 820,
            leafletOutput(
              "management_map",
              height = 818
            )
          ),
          class = "scenario-layout",
          col_widths = c(3, 9)
        ),
        tags$div(
          id = "management_results_section",
          accordion(
            open = FALSE,
            accordion_panel(
              "Results table",
              tableOutput("management_summary_table")
            )
          )
        )
      ),
      nav_panel(
        "Trees outside woodland (England)",
        map_guidance_accordion(
          title = "About these scenarios",
          tags$p(
            "Trees outside woodland include small groups, hedgerows and scattered ",
            "or isolated trees outside areas of woodland. These scenarios are shown ",
            "for the six focal species whose selected models included trees outside ",
            "woodland: Bullfinch, Redstart, Mistle Thrush, Song Thrush, Willow ",
            "Warbler and Tree Pipit."
          ),
          tags$p(
            "Each map shows the predicted change from the baseline under the same ",
            "climate period."
          ),
          tags$ul(
            tags$li(
              tags$strong("Widespread expansion: "),
              "increases tree canopy cover outside woodland by 5 percentage points ",
              "in every 2 × 2 km tetrad in England (20 hectares in a complete ",
              "tetrad), up to a maximum of 100% cover."
            ),
            tags$li(
              tags$strong("Expansion in least-wooded tetrads: "),
              "in the third of English tetrads with the least existing woodland, ",
              "raises tree canopy cover outside woodland to 5% wherever it is ",
              "currently below 5%."
            )
          ),
          tags$p(
            "The trees outside woodland scenarios do not use the same elevation, ",
            "mapped-bog or convertible land-cover restrictions as the woodland ",
            "expansion scenarios."
          ),
          tags$p(
            "The map shows predicted change from the baseline for the same climate ",
            "period. Change is shown relative to a typical high abundance for the ",
            "selected species or index. Red shows an increase and blue shows a decrease. All ",
            "maps use a scale from −50% to +50%. For example, +20% means the ",
            "predicted increase equals 20% of the abundance of a typically ",
            "high-abundance tetrad."
          ),
          tags$p(
            "These are hypothetical modelling scenarios. They do not identify where ",
            "tree planting is suitable or recommend where additional trees should ",
            "be planted."
          ),
          include_woodland_indices = FALSE
        ),
        layout_columns(
          card(
            class = "scenario-builder-card",
            height = 800,
            card_body(
            selectInput(
              "tow_species",
              "Species",
              choices = tow_species_choices_named,
              selected = "BF"
            ),
            selectInput(
              "tow_climate",
              "Climate",
              choices = tow_map_climate_choices_named,
              selected = "current"
            ),
            selectInput(
              "tow_scenario",
              "Scenario",
              choices = tow_map_intervention_choices_named,
              selected = "uniform_plus_5pct"
            ),
            actionButton(
              "run_tow_scenario",
              "Show scenario",
              class = "btn-primary w-100"
            ),
            results_table_button("tow_results_section"),
            uiOutput("tow_reliability_note"),
            sliderInput(
              "tow_opacity",
              "Layer opacity",
              min = 0.2,
              max = 1,
              value = 0.65,
              step = 0.05
            )
            )
          ),
          card(
            height = 800,
            leafletOutput("tow_map", height = 798)
          ),
          class = "scenario-layout",
          col_widths = c(3, 9)
        ),
        tags$div(
          id = "tow_results_section",
          accordion(
            open = FALSE,
            accordion_panel(
              "Results table",
              tableOutput("tow_summary_table")
            )
          )
        )
      ),
      nav_panel(
        "Wader comparison",
        map_guidance_accordion(
          title = "About this comparison",
          tags$p(
            "This tab compares current-climate baseline and scenario predictions ",
            "for three grouped woodland bird indices with the BTO breeding-wader ",
            "zonal maps in Calladine et al. (2022). It can ",
            "help identify where predicted benefits for woodland birds overlap with ",
            "areas of greater importance for Curlew and other breeding waders."
          ),
          tags$p(
            "The wader maps classify modelled relative density for Curlew, a ",
            "five-species farmland-wader index and a ten-species all-wader index ",
            "from very low to very high. They do not predict how waders would ",
            "respond to woodland creation or climate change. The species included ",
            "in each index are listed in the 'About the wader indices' panel."
          ),
          tags$p(
            "No future-climate predictions are included because equivalent future ",
            "projections do not exist for the wader zonal maps."
          ),
          tags$p(
            "Select a map for each panel. The map views are linked by default, so ",
            "panning or zooming one map also moves the other."
          ),
          tags$p(
            "Calladine, J., Border, J., O’Connell, P. & Wilson, M. (2022). ",
            tags$em(
              "Modelling important areas for breeding waders as a tool to target ",
              "conservation and minimise conflicts with land use change."
            ),
            " ",
            tags$em("Journal for Nature Conservation"),
            ", 70, 126267. ",
            tags$a(
              href = "https://doi.org/10.1016/j.jnc.2022.126267",
              target = "_blank",
              rel = "noopener noreferrer",
              "View publication"
            )
          ),
          include_wader_indices = TRUE,
          limitations_content = wader_comparison_limitations_paragraphs()
        ),
        card(
          class = "mb-3 comparison-controls-card",
          card_body(
            layout_columns(
              selectizeInput(
                "wader_comparison_left_layer",
                "Left map",
                choices = comparison_map_choices,
                selected = "wader::curlew_index",
                options = list(
                  placeholder = "Start typing an index or scenario name",
                  openOnFocus = FALSE,
                  closeAfterSelect = TRUE,
                  maxOptions = 200
                )
              ),
              selectizeInput(
                "wader_comparison_right_layer",
                "Right map",
                choices = comparison_map_choices,
                selected = paste(
                  "woodland_index",
                  "declining_woodland_bird_index",
                  "baseline",
                  sep = "::"
                ),
                options = list(
                  placeholder = "Start typing an index or scenario name",
                  openOnFocus = FALSE,
                  closeAfterSelect = TRUE,
                  maxOptions = 200
                )
              ),
              checkboxInput(
                "wader_comparison_link_maps",
                "Keep map views linked",
                value = TRUE
              ),
              col_widths = c(5, 5, 2)
            )
          )
        ),
        layout_columns(
          card(
            card_header(textOutput("wader_comparison_left_heading", inline = TRUE)),
            leafletOutput("wader_comparison_left_map", height = 720)
          ),
          card(
            card_header(textOutput("wader_comparison_right_heading", inline = TRUE)),
            leafletOutput("wader_comparison_right_map", height = 720)
          ),
          col_widths = c(6, 6)
        )
      )
    )
  ),

  nav_panel(
    "Select an area",
    navset_pill(
      id = "area_results_tabs",
      nav_panel(
        "Custom area",
        map_guidance_accordion(
          title = "About custom areas",
          tags$p(
            "This page is for land managers, project teams and planners who want ",
            "results for a place they define themselves, such as an estate, ",
            "catchment, landscape partnership area or project boundary."
          ),
          tags$p(
            tags$strong("What to use the results for. "),
            "Use them to compare options for your area: which woodland type is ",
            "predicted to favour which species, how responses differ under the ",
            "2061–2080 climate, and how your area compares with others you save. ",
            "For example, a larger predicted response to low-canopy young woodland ",
            "than to conifer woodland suggests that open, shrubby woodland stages ",
            "suit the focal species better, which can inform the choice of ",
            "woodland type or how long early stages are maintained in a plan."
          ),
          tags$p(
            "Draw an area on the map, give it a name and save it. You can save ",
            "several areas, then select the species, ",
            "climate periods and scenarios for which you want predictions. ",
            "Results are calculated and displayed separately for each saved area ",
            "and can be downloaded."
          ),
          tags$p(
            "Woodland bird results show the baseline abundance index and predicted ",
            "change across each area. Wader results show the percentage of mapped ",
            "land within each wader class. These are summaries for the whole area ",
            "and do not show variation within it."
          ),
          tags$p(
            "These results do not assess whether woodland creation or tree planting ",
            "is suitable. Site designations, protected species and other ecological ",
            "or land-use constraints may make planting unsuitable in some or all of ",
            "a saved area."
          ),
          tags$p(
            "Trees outside woodland predictions are available only within England. ",
            "Saved areas and results are deleted when the app session ends."
          ),
          limitations_content = custom_area_limitations_paragraphs()
        ),
        card(
          class = "mb-3 saved-areas-card",
          card_header("Saved areas"),
          card_body(uiOutput("aoi_status"))
        ),
        layout_columns(
          card(
            class = "scenario-builder-card",
            height = 760,
            card_body(
            actionButton(
              "start_aoi_drawing",
              "Draw area",
              class = "btn-primary w-100",
              onclick = paste0(
                "var tool=document.querySelector(",
                "'#aoi_map .leaflet-draw-draw-polygon');",
                "if(tool){tool.click();}"
              )
            ),
            tags$p(
              class = "aoi-draw-help",
              "Close the polygon to name and save it."
            ),
            selectInput(
              "aoi_scenario_type",
              "Scenario type",
              choices = c(
                "Woodland expansion" = "woodland",
                "Trees outside woodland" = "tow"
              ),
              selected = "woodland"
            ),
            conditionalPanel(
              condition = "input.aoi_scenario_type == 'woodland'",
              selectizeInput(
                "aoi_species",
                "Species or indices",
                choices = management_species_choices_named,
                selected = "BF",
                multiple = TRUE
              ),
              checkboxGroupInput(
                "aoi_climates",
                "Climate periods",
                choices = management_climate_choices_named,
                selected = management_climate_order
              ),
              selectizeInput(
                "aoi_scenarios",
                "Scenarios",
                choices = management_scenario_choices_named,
                selected = "broadleaved_expansion",
                multiple = TRUE
              )
            ),
            conditionalPanel(
              condition = "input.aoi_scenario_type == 'tow'",
              selectizeInput(
                "aoi_tow_species",
                "Species",
                choices = tow_species_choices_named,
                selected = "WW",
                multiple = TRUE
              ),
              checkboxGroupInput(
                "aoi_tow_climates",
                "Climate periods",
                choices = tow_map_climate_choices_named,
                selected = "current"
              ),
              selectizeInput(
                "aoi_tow_interventions",
                "Trees outside woodland scenarios",
                choices = tow_area_intervention_choices_named,
                selected = "uniform_plus_5pct",
                multiple = TRUE
              ),
              tags$p(
                class = "form-text",
                "Trees outside woodland predictions are available for England only."
              )
            ),
            actionButton(
              "calculate_aoi",
              "Generate predictions",
              class = "btn-primary w-100",
              onclick = paste0(
                "this.disabled=true;",
                "this.setAttribute('aria-busy','true');"
              )
            ),
            actionButton(
              "request_download_aoi_results",
              "Download results",
              class = "btn-download w-100"
            )
            )
          ),
          card(
            height = 760,
            leafletOutput("aoi_map", height = 758)
          ),
          class = "scenario-layout",
          col_widths = c(3, 9)
        ),
        results_jump_bar(
          "aoi_results_section",
          "Results for your saved areas appear below",
          "Generate predictions, then view or download the results table."
        ),
        tags$div(
          id = "aoi_results_section",
          accordion(
            open = FALSE,
            multiple = TRUE,
            accordion_panel(
              "Results table",
              tags$h4(textOutput("aoi_results_heading", inline = TRUE)),
              tableOutput("aoi_results_table")
            ),
            accordion_panel(
              "Wader index classes",
              tags$p(
                "Percentage of the mapped area within each wader class, shown ",
                "separately for every saved area."
              ),
              plotOutput("aoi_wader_class_plot", height = 310),
              tableOutput("aoi_wader_class_table")
            )
          )
        )
      ),
      nav_panel(
        "Strategic nature areas",
        map_guidance_accordion(
          title = "About strategic nature areas",
          tags$p(
            "This page is for people working at regional or strategic scales. It ",
            "provides results for predefined areas used in nature planning: Local ",
            "Nature Recovery Strategy areas in England, Area Statement areas in ",
            "Wales and local authority areas in Scotland."
          ),
          tags$p(
            "Select an area from the list or by clicking it on the map. Then choose ",
            "the species, climate periods and scenarios for which you want ",
            "predictions. Results for the selected area can be viewed and downloaded."
          ),
          tags$p(
            "Woodland bird results show the baseline abundance index and predicted ",
            "change across the selected area. Wader results show the percentage of ",
            "mapped land within each wader class. These are summaries for the whole ",
            "area and do not show variation within it."
          )
        ),
        layout_columns(
          card(
            class = "scenario-builder-card",
            height = 720,
            card_body(
            selectInput(
              "strategic_area_area",
              "Area",
              choices = area_choices_named,
              selected = as.character(area_choices_tbl$.lnrs_id[[1]])
            ),
            selectInput(
              "strategic_area_type",
              "Scenario type",
              choices = c(
                "Woodland expansion scenarios" = "woodland",
                "Trees outside woodland scenarios" = "tow"
              ),
              selected = "woodland"
            ),
            conditionalPanel(
              condition = "input.strategic_area_type == 'woodland'",
              selectizeInput(
                "strategic_area_species",
                "Species or indices",
                choices = management_species_choices_named,
                selected = "BF",
                multiple = TRUE
              ),
              checkboxGroupInput(
                "strategic_area_climates",
                "Climate periods",
                choices = management_climate_choices_named,
                selected = management_climate_order
              ),
              selectizeInput(
                "strategic_area_scenarios",
                "Scenarios",
                choices = management_scenario_choices_named,
                selected = "broadleaved_expansion",
                multiple = TRUE
              )
            ),
            conditionalPanel(
              condition = "input.strategic_area_type == 'tow'",
              selectizeInput(
                "strategic_area_tow_species",
                "Species",
                choices = tow_species_choices_named,
                selected = "BF",
                multiple = TRUE
              ),
              checkboxGroupInput(
                "strategic_area_tow_climates",
                "Climate periods",
                choices = tow_map_climate_choices_named,
                selected = "current"
              ),
              selectizeInput(
                "strategic_area_tow_interventions",
                "Trees outside woodland scenarios",
                choices = tow_area_intervention_choices_named,
                selected = "uniform_plus_5pct",
                multiple = TRUE
              )
            ),
            actionButton(
              "calculate_strategic_area",
              "Generate predictions",
              class = "btn-primary w-100",
              onclick = paste0(
                "this.disabled=true;",
                "this.setAttribute('aria-busy','true');"
              )
            )
            )
          ),
          card(
            height = 720,
            leafletOutput("lnrs_map", height = 718)
          ),
          class = "scenario-layout",
          col_widths = c(3, 9)
        ),
        results_jump_bar(
          "strategic_results_section",
          "Results and downloads available below",
          "Generate predictions, then view the bird results and wader-class summary."
        ),
        tags$div(
          id = "strategic_results_section",
          accordion(
            open = FALSE,
            multiple = TRUE,
            accordion_panel(
              "Predictions for selected strategic area",
              uiOutput("selected_area_summary_header"),
              tableOutput("strategic_area_results_table"),
              actionButton(
                "request_download_lnrs_summary",
                "Download results",
                class = "btn-download"
              )
            ),
            accordion_panel(
              "Wader index classes",
              tags$p(
                "Percentage of the mapped area within the selected strategic nature ",
                "area in each wader class."
              ),
              plotOutput("strategic_wader_class_plot", height = 310),
              tableOutput("strategic_wader_class_table")
            )
          )
        )
      )
    )
  ),

  nav_panel(
    "Uncertainty",
    map_guidance_accordion(
      title = "About the uncertainty information",
      tags$p(
        "Predictions from this tool are estimates. This tab brings together ",
        "the two pieces of information that show how far to trust them: where ",
        "the future climate is outside the conditions the models were fitted ",
        "to, and how well each species' model predicts in places it has not ",
        "seen."
      ),
      tags$p(
        tags$strong("Climate novelty. "),
        "This map applies to all species. For each tetrad it counts how many ",
        "tetrads in 2021–2040 have a similar March–July temperature and ",
        "rainfall to that tetrad's projected 2061–2080 climate (within 0.25 °C ",
        "and 25 mm). Dark red means no tetrad has a similar climate today, so ",
        "the models are predicting outside the climates they were fitted to ",
        "and future-climate results there are less reliable. Green means the ",
        "future climate is already common. About 12% of tetrads have no ",
        "analogue. The map considers climate only."
      ),
      tags$p(
        tags$strong("Model diagnostics. "),
        "Each species model was tested by spatial cross-validation: the model ",
        "was refitted without one block of land (50 × 50 km) and used to ",
        "predict that block. The diagnostics table summarises how well each model ",
        "predicts in places it has not seen."
      ),
      include_woodland_indices = FALSE,
      include_limitations = FALSE
    ),
    layout_columns(
      card(
        card_header(tags$strong("Climate novelty in 2061–2080 (all species)")),
        leafletOutput("uncertainty_novelty_map", height = 640)
      ),
      card(
        card_header(tags$strong("Model diagnostics")),
        card_body(
          tableOutput("uncertainty_diagnostics_table"),
          tags$p(
            class = "form-text",
            "Model performance from pooled out-of-fold predictions under ",
            "spatial cross-validation. CV R² is the out-of-sample variance ",
            "explained; Spearman ρ is the correspondence between observed and ",
            "predicted spatial rankings; the reliability rating is based on ",
            "Spearman ρ: higher (≥ 0.50), moderate (0.35–0.49) or lower ",
            "(< 0.35). The grouped woodland bird indices are rated mixed ",
            "because they combine species with different ratings."
          )
        )
      ),
      col_widths = c(6, 6)
    )
  ),

  nav_panel(
    "Case studies",
    tags$p(
      class = "tab-intro",
      "Two worked examples of the questions the tool can answer and the ",
      "tabs and settings to use. The figures quoted are read directly from ",
      "the tool's data. They are central estimates for hypothetical ",
      "scenarios, so use them to compare places and options rather than as ",
      "forecasts."
    ),
    navset_pill(
      id = "case_study_tabs",

      nav_panel(
        "Willow Warbler",
        layout_columns(
          card(
            card_header(tags$strong("The question")),
            card_body(
              tags$p(
                "Willow Warbler has declined in southern England while ",
                "increasing in Scotland, a contrast linked more strongly to ",
                "breeding-ground temperature than to habitat change (Martay ",
                "et al., 2023). It favours young, shrubby, open-canopy ",
                "woodland rather than tall, closed woodland (Bellamy et al., ",
                "2009)."
              ),
              tags$p(
                tags$strong(
                  "Could creating shrub-stage woodland offset the predicted ",
                  "climate decline in the south, and how does that compare ",
                  "with other woodland types?"
                )
              )
            )
          ),
          card(
            card_header(tags$strong("How to explore it in the tool")),
            card_body(
              tags$ol(
                tags$li(
                  "On ", tags$strong("View scenarios"), " then ",
                  tags$strong("Climate baselines"), ", choose Willow ",
                  "Warbler and compare the current and 2061–2080 maps, ",
                  "then the relative change map. Red marks predicted ",
                  "increases and blue decreases."
                ),
                tags$li(
                  "On ", tags$strong("View scenarios"), " then ",
                  tags$strong("Woodland expansion"), ", keep Willow ",
                  "Warbler and the 2061–2080 climate, then step through ",
                  "the four scenarios. Compare ",
                  tags$em("Low-canopy young woodland"), " (shrub stage) ",
                  "with ", tags$em("Structurally complex woodland"),
                  " (ancient-type)."
                ),
                tags$li(
                  "Open ", tags$strong("Select an area"), " then ",
                  tags$strong("Custom area"), " and draw one area in ",
                  "the south and one in the north. Select both climate ",
                  "periods and the scenarios, then generate predictions to ",
                  "compare them side by side."
                ),
                tags$li(
                  "Check the ", tags$strong("Limitations"), " panel before ",
                  "drawing conclusions. Willow Warbler is the best-performing ",
                  "species in the spatial validation, but the maps are still ",
                  "exploratory."
                )
              )
            )
          ),
          col_widths = c(6, 6)
        ),
        card(
          card_header(tags$strong("What the tool shows")),
          card_body(
            tags$p(
              tags$strong("The scenarios. "),
              "Each woodland scenario adds up to 40 ha of one woodland type, ",
              "equal to 10% of a 2 × 2 km tetrad, to every eligible tetrad in ",
              "Britain (less where there is not enough eligible land; ",
              "tetrads above 600 m or with mapped bog are excluded). ",
              tags$em("Shrub-stage"), " woodland is the ",
              tags$em("Low-canopy young woodland"), " scenario and ",
              tags$em("ancient-type"), " woodland is the ",
              tags$em("Structurally complex woodland"), " scenario."
            ),
            tags$ul(
              tags$li(
                tags$strong("Opposite climate trends north and south. "),
                "With no new woodland, the 2061–2080 climate is predicted to ",
                "reduce Willow Warbler abundance in southern England and ",
                "increase it in northern Scotland, compared with 2021–2040 ",
                "(chart below)."
              ),
              tags$li(
                tags$strong("Shrub-stage woodland is the strongest option. "),
                "Under 2061–2080 climate, adding 40 ha of low-canopy young ",
                "woodland (10% of a tetrad) to every eligible tetrad raises ",
                "predicted abundance far more than adding the same area of ",
                "structurally complex (ancient-type) woodland, in every band ",
                "of northing (chart below)."
              ),
              tags$li(
                tags$strong(
                  "Young woodland could roughly offset the southern decline. "
                ),
                "Taking the climate effect and the added woodland together, ",
                "predicted abundance in southern England in 2061–2080 ends up ",
                "close to today's baseline if 40 ha of young woodland is ",
                "added to every eligible tetrad, but stays far below it if ",
                "the 40 ha is ancient-type woodland. In northern Scotland, ",
                "the added young woodland increases abundance on top of the ",
                "climate-driven gain (chart below)."
              )
            ),
            tags$h5("Predicted Willow Warbler abundance by band of northing"),
            plotOutput("cs_ww_plot", height = "460px"),
            tags$p(
              class = "form-text",
              tags$strong("How to read the chart. "),
              "Bars show predicted Willow Warbler abundance, summed across ",
              "all tetrads in each band of northing, as a percentage of the ",
              "current GB total, so each band's grey bar shows how much of ",
              "the population it holds. Labels above the bars give the change ",
              "against the same band's 2021–2040 baseline (first bar): the ",
              "climate effect alone (dark grey bar) and the net effect of the ",
              "climate and 40 ha of woodland added to every eligible tetrad ",
              "(green bars). Percentage changes are proportions of each band's ",
              "own baseline, so the largest percentage gains are in bands that ",
              "start with the least abundance; the bars show the absolute ",
              "amounts. Woodland is added only to eligible tetrads, whose ",
              "number is shown under each band."
            )
          )
        )
      ),

      nav_panel(
        "Woodland expansion in Scotland",
        layout_columns(
          card(
            card_header(tags$strong("The question")),
            card_body(
              tags$p(
                "Where in Scotland would woodland creation give the largest ",
                "predicted benefit for woodland birds: the wetter west or the ",
                "drier east? The answer differs for ancient-type woodland, ",
                "which suits mature-woodland species, and shrub-stage ",
                "woodland, which suits shrub-favouring species. And how do ",
                "the best places overlap with areas that matter for breeding ",
                "waders, such as Curlew?"
              ),
              tags$p(
                "Here 'west' and 'east' are the Scottish land west and east of ",
                "the 300 km easting line of the British National Grid. 'High ",
                "wader class' means class 4 or 5 (High or Very high) in the ",
                "breeding-wader maps (Calladine et al., 2022)."
              )
            )
          ),
          card(
            card_header(tags$strong("How to explore it in the tool")),
            card_body(
              tags$ol(
                tags$li(
                  "On ", tags$strong("View scenarios"), " then ",
                  tags$strong("Woodland expansion"), ", map the ",
                  "Mature woodland bird index under ",
                  tags$em("Structurally complex woodland"), " (the ",
                  "ancient-type scenario), then the Shrub-favouring bird ",
                  "index under ", tags$em("Low-canopy young woodland"),
                  " (the shrub-stage scenario). Zoom to Scotland and compare ",
                  "the west and east."
                ),
                tags$li(
                  "On ", tags$strong("View scenarios"), " then ",
                  tags$strong("Wader comparison"), ", set one map to ",
                  "the Curlew index and the other to a woodland bird index ",
                  "scenario. Look for places where strong woodland-bird ",
                  "benefits coincide with High or Very high wader classes."
                ),
                tags$li(
                  "On ", tags$strong("Select an area"), " then ",
                  tags$strong("Strategic nature areas"), ", select ",
                  "Scottish local authorities of interest and generate ",
                  "predictions. The wader-class chart shows the share of each ",
                  "area in each class."
                ),
                tags$li(
                  "For a project area that does not match a local authority, ",
                  "draw it on ", tags$strong("Select an area"), " then ",
                  tags$strong("Custom area"), " and download ",
                  "the results."
                )
              )
            )
          ),
          col_widths = c(6, 6)
        ),
        card(
          card_header(tags$strong("What the tool shows")),
          card_body(
            tags$ul(
              tags$li(
                tags$strong("Ancient-type and shrub-stage woodland favour ",
                            "different areas. "),
                "Adding up to 40 ha of structurally complex (ancient-type) ",
                "woodland to every eligible tetrad raises the Mature woodland ",
                "bird index most in the example western areas. Adding the ",
                "same area of low-canopy young (shrub-stage) woodland raises ",
                "the Shrub-favouring bird index much more in the example ",
                "eastern areas (chart below)."
              ),
              tags$li(
                tags$strong(
                  "The east overlaps more with wader priority areas. "
                ),
                "The example eastern areas have a larger share of tetrads in ",
                "the high Curlew classes than the western areas, which have ",
                "almost none (chart below). Gains for woodland birds in the ",
                "east therefore need checking against wader maps."
              ),
              tags$li(
                tags$strong("A large-scale strategy could combine both. "),
                "Shrub-stage woodland may have less impact on breeding waders ",
                "than mature woodland, so shrub-favouring birds and waders could ",
                "co-exist in the east, while mature woodland birds are favoured ",
                "in the west. In the west, check the climate novelty map on the ",
                "Uncertainty tab: about a third of Argyll and Bute has a ",
                "2061–2080 climate with no current analogue, so predictions ",
                "there are less reliable."
              ),
              tags$li(
                tags$strong("Target areas can be compared. "),
                "The chart shows, for example strategic nature areas (local ",
                "authorities) in the west and east, the gain under each ",
                "scenario and how much of the area is in the high Curlew ",
                "classes. For other areas use the Select an area tab."
              )
            ),
            tags$p(
              class = "form-text",
              tags$strong("Gain: "),
              "the percentage change in the bird index summed over every ",
              "tetrad in the area, compared with the baseline for the same ",
              "area under current climate, when up to 40 ha of the woodland ",
              "type is added to every eligible tetrad. It reflects both the ",
              "size of the gain and how much of the area is eligible. ",
              tags$strong("Ancient-type"), " is the Mature woodland bird ",
              "index under structurally complex woodland and ",
              tags$strong("shrub-stage"), " is the Shrub-favouring bird ",
              "index under low-canopy young woodland, both under current ",
              "climate. ", tags$strong("High Curlew class: "),
              "share of tetrads in class 4 or 5."
            ),
            tags$h5(
              "Ancient-type woodland gains most in the west; shrub-stage ",
              "woodland gains most in the east, where there is more Curlew ",
              "priority land"
            ),
            plotOutput("cs_sc_plot", height = "460px")
          )
        )
      )
    ),
    accordion(
      class = "map-guidance-accordion",
      open = FALSE,
      accordion_panel(
        "Limitations",
        tags$div(
          class = "prediction-caveat",
          role = "note",
          limitations_paragraphs(),
          wader_comparison_limitations_paragraphs()
        )
      )
    )
  )
      )
    )
  )
)

# ----------------------------
# 7. Server
# ----------------------------

server <- function(input, output, session) {

  selected_lnrs_id <- reactiveVal(as.integer(area_choices_tbl$.lnrs_id[[1]]))
  aoi_wader_class_summary <- reactiveVal(NULL)
  strategic_wader_class_summary <- reactiveVal(NULL)
  aoi_novelty_summary <- reactiveVal(NULL)
  strategic_novelty_summary <- reactiveVal(NULL)
  strategic_area_results_numeric <- reactiveVal(NULL)

  # ----------------------------
  # Case studies
  # ----------------------------

  output$uncertainty_novelty_map <- renderLeaflet({
    layer <- make_climate_novelty_layer()
    leaflet(
      options = leafletOptions(
        minZoom = 5,
        maxZoom = 12,
        zoomSnap = 1,
        preferCanvas = TRUE,
        maxBounds = list(
          list(uk_bounds$ymin, uk_bounds$xmin),
          list(uk_bounds$ymax, uk_bounds$xmax)
        ),
        maxBoundsViscosity = 1.0
      )
    ) |>
      add_app_basemaps(default = "OpenStreetMap") |>
      addRasterImage(
        layer$raster,
        colors = layer$palette,
        opacity = 0.8,
        project = FALSE,
        group = "Climate novelty"
      ) |>
      add_climate_baseline_legend(layer, opacity = 0.9) |>
      addLayersControl(
        baseGroups = app_basemap_groups,
        overlayGroups = "Climate novelty",
        options = layersControlOptions(collapsed = TRUE)
      )
  })

  output$uncertainty_diagnostics_table <- renderTable({
    model_diagnostics_display()
  }, align = "l", striped = TRUE, spacing = "s",
  sanitize.text.function = identity)

  output$cs_ww_plot <- renderPlot({
    cs_ww_context_plot(
      case_study_data$ww_context, case_study_data$ww_eligible,
      case_study_data$ww_table
    )
  }, res = 96)

  output$cs_sc_plot <- renderPlot({
    cs_scotland_plot(case_study_data)
  }, res = 96)

  # ----------------------------
  # Linked wader and woodland bird index comparison maps
  # ----------------------------

  build_wader_comparison_map <- function(layer_id, map_id) {
    layer <- resolve_comparison_layer(layer_id)

    comparison_map <- leaflet(
      options = leafletOptions(
        minZoom = 5,
        maxZoom = 13,
        zoomSnap = 1,
        preferCanvas = TRUE,
        maxBounds = list(
          list(uk_bounds$ymin, uk_bounds$xmin),
          list(uk_bounds$ymax, uk_bounds$xmax)
        ),
        maxBoundsViscosity = 1.0
      )
      ) |>
      add_app_basemaps(default = "OpenStreetMap") |>
      addRasterImage(
        layer$raster,
        colors = layer$palette,
        opacity = 0.8,
        project = FALSE,
        group = layer$display_label
      ) |>
      add_climate_baseline_legend(layer, opacity = 0.9) |>
      addLayersControl(
        baseGroups = app_basemap_groups,
        overlayGroups = layer$display_label,
        options = layersControlOptions(collapsed = TRUE)
      )

    centre <- isolate(input[[paste0(map_id, "_center")]])
    zoom <- isolate(input[[paste0(map_id, "_zoom")]])

    has_saved_view <-
      !is.null(centre) &&
      !is.null(zoom) &&
      all(c("lat", "lng") %in% names(centre)) &&
      all(is.finite(c(
        as.numeric(centre$lat),
        as.numeric(centre$lng),
        as.numeric(zoom)
      )))

    if (has_saved_view) {
      return(
        comparison_map |>
          setView(
            lng = as.numeric(centre$lng),
            lat = as.numeric(centre$lat),
            zoom = as.numeric(zoom)
          )
      )
    }

    comparison_map |>
      fitBounds(
        lng1 = uk_bounds$xmin,
        lat1 = uk_bounds$ymin,
        lng2 = uk_bounds$xmax,
        lat2 = uk_bounds$ymax
      )
  }

  output$wader_comparison_left_heading <- renderText({
    req(input$wader_comparison_left_layer)
    comparison_map_label(input$wader_comparison_left_layer)
  })

  output$wader_comparison_right_heading <- renderText({
    req(input$wader_comparison_right_layer)
    comparison_map_label(input$wader_comparison_right_layer)
  })

  output$wader_comparison_left_map <- renderLeaflet({
    req(input$wader_comparison_left_layer)
    build_wader_comparison_map(
      input$wader_comparison_left_layer,
      "wader_comparison_left_map"
    )
  })

  output$wader_comparison_right_map <- renderLeaflet({
    req(input$wader_comparison_right_layer)
    build_wader_comparison_map(
      input$wader_comparison_right_layer,
      "wader_comparison_right_map"
    )
  })

  comparison_maps_syncing <- reactiveVal(FALSE)

  synchronise_comparison_map <- function(source_id, destination_id) {
    centre <- input[[paste0(source_id, "_center")]]
    zoom <- input[[paste0(source_id, "_zoom")]]

    if (
      is.null(centre) || is.null(zoom) ||
        !all(c("lat", "lng") %in% names(centre))
    ) {
      return(invisible(NULL))
    }

    comparison_maps_syncing(TRUE)

    leafletProxy(destination_id, session = session) |>
      setView(
        lng = centre$lng,
        lat = centre$lat,
        zoom = zoom
      )

    later::later(
      function() comparison_maps_syncing(FALSE),
      delay = 0.25
    )

    invisible(NULL)
  }

  observeEvent(
    list(
      input$wader_comparison_left_map_center,
      input$wader_comparison_left_map_zoom
    ),
    {
      if (
        isTRUE(input$wader_comparison_link_maps) &&
          !isTRUE(comparison_maps_syncing())
      ) {
        synchronise_comparison_map(
          "wader_comparison_left_map",
          "wader_comparison_right_map"
        )
      }
    },
    ignoreInit = TRUE
  )

  observeEvent(
    list(
      input$wader_comparison_right_map_center,
      input$wader_comparison_right_map_zoom
    ),
    {
      if (
        isTRUE(input$wader_comparison_link_maps) &&
          !isTRUE(comparison_maps_syncing())
      ) {
        synchronise_comparison_map(
          "wader_comparison_right_map",
          "wader_comparison_left_map"
        )
      }
    },
    ignoreInit = TRUE
  )

  highlight_selected_strategic_area <- function(area_id) {
    area_id <- as.integer(area_id)
    force(area_id)

    selected_area <- lnrs_sf[
      lnrs_sf$.lnrs_id == area_id,
      ,
      drop = FALSE
    ]

    if (nrow(selected_area) != 1) {
      return(invisible(NULL))
    }

    leafletProxy("lnrs_map", session) |>
      clearGroup("Selected strategic area") |>
      addPolygons(
        data = selected_area,
        fillColor = "#f4ca2f",
        fillOpacity = 0.18,
        color = "#f4ca2f",
        weight = 5,
        opacity = 1,
        group = "Selected strategic area",
        options = pathOptions(interactive = FALSE)
      )

    invisible(NULL)
  }

  observeEvent(list(input$woodland_tabs, input$area_results_tabs), {
    if (
      !identical(input$woodland_tabs, "Select an area") ||
        !identical(input$area_results_tabs, "Strategic nature areas")
    ) {
      return()
    }

    session$sendCustomMessage(
      "refresh_leaflet",
      list(
        id = "lnrs_map",
        readyInput = "lnrs_map_ready"
      )
    )
  }, ignoreInit = TRUE)

  observeEvent(input$lnrs_map_ready, {
    area_id <- selected_lnrs_id()
    if (!is.null(area_id) && !is.na(area_id)) {
      highlight_selected_strategic_area(area_id)
    }
  }, ignoreInit = TRUE)

  observeEvent(input$lnrs_map_shape_click, {
    clicked <- input$lnrs_map_shape_click

    if (!is.null(clicked$id)) {
      selected_lnrs_id(as.integer(clicked$id))
      updateSelectInput(
        session,
        "strategic_area_area",
        selected = as.character(clicked$id)
      )
    }
  })

  observeEvent(input$strategic_area_area, {
    req(input$strategic_area_area)
    area_id <- as.integer(input$strategic_area_area)
    selected_lnrs_id(area_id)
    strategic_area_results_numeric(NULL)
    strategic_wader_class_summary(NULL)
    highlight_selected_strategic_area(area_id)
  }, ignoreInit = FALSE)

  # ----------------------------
  # Woodland-scenario map
  # ----------------------------

  selected_management_summary <- reactiveVal(NULL)
  selected_climate_comparison_summary <- reactiveVal(NULL)

  store_climate_comparison_summary <- function(layer) {
    selected_climate_comparison_summary(list(
      species_name = layer$species_name,
      current_mean = layer$current_mean,
      future_mean = layer$future_mean,
      n_tetrads = layer$n_tetrads
    ))
  }

  output$climate_comparison_map <- renderLeaflet({
    initial_species <- "BF"

    lyr <- make_climate_baseline_layer(initial_species, "current")
    store_climate_comparison_summary(lyr)

    climate_map <- leaflet(
      options = leafletOptions(
        minZoom = 5,
        maxZoom = 12,
        zoomSnap = 1,
        preferCanvas = TRUE,
        maxBounds = list(
          list(uk_bounds$ymin, uk_bounds$xmin),
          list(uk_bounds$ymax, uk_bounds$xmax)
        ),
        maxBoundsViscosity = 1.0
      )
    ) |>
      add_app_basemaps(default = "Satellite") |>
      addRasterImage(
        lyr$raster,
        colors = lyr$palette,
        layerId = "climate_comparison_raster",
        opacity = 0.65,
        project = FALSE,
        group = "Prediction",
        maxBytes = 30 * 1024 * 1024
      )

    climate_map <- add_climate_baseline_legend(
      climate_map,
      lyr,
      0.65
    )

    climate_map |>
      addLayersControl(
        baseGroups = app_basemap_groups,
        overlayGroups = "Prediction",
        options = layersControlOptions(collapsed = FALSE)
      ) |>
      fitBounds(
        lng1 = uk_bounds$xmin,
        lat1 = uk_bounds$ymin,
        lng2 = uk_bounds$xmax,
        lat2 = uk_bounds$ymax
      )
  })

  display_climate_layer <- function(lyr, keep_abundance_summary = TRUE) {
    if (isTRUE(keep_abundance_summary)) {
      store_climate_comparison_summary(lyr)
    } else {
      selected_climate_comparison_summary(NULL)
    }

    climate_proxy <- leafletProxy("climate_comparison_map", session) |>
      clearGroup("Prediction") |>
      clearControls() |>
      addRasterImage(
        lyr$raster,
        colors = lyr$palette,
        layerId = "climate_comparison_raster",
        opacity = input$climate_comparison_opacity,
        project = FALSE,
        group = "Prediction",
        maxBytes = 30 * 1024 * 1024
      )

    climate_proxy <- add_climate_baseline_legend(
      climate_proxy,
      lyr,
      input$climate_comparison_opacity
    ) |>
      add_reliability_badge(lyr$reliability_code)

    climate_proxy |>
      addLayersControl(
        baseGroups = app_basemap_groups,
        overlayGroups = "Prediction",
        options = layersControlOptions(collapsed = FALSE)
      )
  }

  observeEvent(input$run_climate_comparison, {
    req(
      input$climate_comparison_species,
      input$climate_baseline_map_type,
      input$climate_comparison_opacity
    )

    lyr <- make_climate_baseline_layer(
      input$climate_comparison_species,
      input$climate_baseline_map_type
    )
    display_climate_layer(lyr)
  }, ignoreInit = TRUE)

  output$climate_reliability_note <- renderUI({
    req(input$climate_comparison_species)
    model_reliability_note(input$climate_comparison_species)
  })

  output$climate_comparison_summary_table <- renderTable({
    x <- selected_climate_comparison_summary()
    req(x)

    ordinary_percent_change <- if (
      is.finite(x$current_mean) && x$current_mean > 0
    ) {
      100 * (x$future_mean - x$current_mean) / x$current_mean
    } else {
      NA_real_
    }

    signed_value <- function(value, suffix = "") {
      if (!is.finite(value)) {
        return("Not available")
      }

      paste0(
        if (value > 0) "+" else "",
        formatC(value, format = "f", digits = 2, big.mark = ","),
        suffix
      )
    }

    data.frame(
      Measure = c(
        "Species or index",
        "Tetrads with predictions",
        "Predicted change between climate periods"
      ),
      Value = c(
        x$species_name,
        formatC(x$n_tetrads, format = "f", digits = 0, big.mark = ","),
        signed_value(ordinary_percent_change, "%")
      ),
      check.names = FALSE
    )
  }, striped = TRUE, bordered = FALSE, spacing = "s")

  output$management_map <- renderLeaflet({
    initial_species <- "BF"

    lyr <- make_management_prediction_layer(
      species_code = initial_species,
      climate_period = "current",
      scenario = "broadleaved_expansion"
    )

    selected_management_summary(lyr$summary)

    leaflet(
      options = leafletOptions(
        minZoom = 5,
        maxZoom = 12,
        zoomSnap = 1,
        preferCanvas = TRUE,
        maxBounds = list(
          list(uk_bounds$ymin, uk_bounds$xmin),
          list(uk_bounds$ymax, uk_bounds$xmax)
        ),
        maxBoundsViscosity = 1.0
      )
    ) |>
      add_app_basemaps(default = "Satellite") |>
      addRasterImage(
        lyr$raster,
        colors = lyr$palette,
        layerId = "management_prediction_raster",
        opacity = 0.65,
        project = FALSE,
        group = "Prediction",
        maxBytes = 30 * 1024 * 1024
      ) |>
      addLegend(
        position = "bottomright",
        pal = lyr$palette,
        values = c(-lyr$display_limit, lyr$display_limit),
        title = absolute_change_legend_title(lyr$summary$species_name[[1]]),
        opacity = 0.65
      ) |>
      add_reliability_badge("BF") |>
      addLayersControl(
        baseGroups = app_basemap_groups,
        overlayGroups = "Prediction",
        options = layersControlOptions(
          collapsed = FALSE
        )
      ) |>
      fitBounds(
        lng1 = uk_bounds$xmin,
        lat1 = uk_bounds$ymin,
        lng2 = uk_bounds$xmax,
        lat2 = uk_bounds$ymax
      )
  })

  observeEvent(input$run_management_scenario, {
    req(
      input$management_species,
      input$management_climate,
      input$management_scenario,
      input$management_opacity
    )

    lyr <- make_management_prediction_layer(
      species_code = input$management_species,
      climate_period = input$management_climate,
      scenario = input$management_scenario
    )

    selected_management_summary(lyr$summary)

    message(
      "Updating management map: species=",
      input$management_species,
      "; climate=",
      input$management_climate,
      "; scenario=",
      input$management_scenario,
      "; mean prediction=",
      round(lyr$summary$mean_prediction[[1]], 5)
    )

    species_label <- lyr$summary$species_name[[1]]
    legend_title <- absolute_change_legend_title(species_label)

    leafletProxy("management_map", session) |>
      clearGroup("Prediction") |>
      clearControls() |>
      addRasterImage(
        lyr$raster,
        colors = lyr$palette,
        layerId = "management_prediction_raster",
        opacity = input$management_opacity,
        project = FALSE,
        group = "Prediction",
        maxBytes = 30 * 1024 * 1024
      ) |>
      addLegend(
        position = "bottomright",
        pal = lyr$palette,
        values = c(-lyr$display_limit, lyr$display_limit),
        title = legend_title,
        opacity = input$management_opacity
      ) |>
      add_reliability_badge(input$management_species) |>
      addLayersControl(
        baseGroups = app_basemap_groups,
        overlayGroups = "Prediction",
        options = layersControlOptions(
          collapsed = FALSE
        )
      )
  }, ignoreInit = TRUE)

  output$management_reliability_note <- renderUI({
    req(input$management_species)
    model_reliability_note(input$management_species)
  })

  output$management_summary_table <- renderTable({
    summary_row <- selected_management_summary()
    req(summary_row)

    percent_change <- summary_row$percent_change_in_total[[1]]
    percent_change_display <- if (
      is.finite(percent_change) &&
        abs(percent_change) < 0.005
    ) {
      0
    } else {
      percent_change
    }

    data.frame(
      Measure = c(
        "Species or index",
        "Climate",
        "Scenario",
        "Tetrads with predictions",
        "Baseline abundance index",
        "Predicted change from baseline"
      ),
      Value = c(
        summary_row$species_name[[1]],
        summary_row$climate_label[[1]],
        summary_row$scenario_label[[1]],
        format(
          summary_row$n_tetrads[[1]],
          big.mark = ",",
          scientific = FALSE
        ),
        if (is.finite(summary_row$mean_baseline_prediction[[1]])) {
          formatC(
            summary_row$mean_baseline_prediction[[1]],
            format = "f",
            digits = 3,
            big.mark = ","
          )
        } else {
          "Not available"
        },
        if (is.finite(percent_change_display)) {
          paste0(
            ifelse(percent_change_display > 0, "+", ""),
            formatC(
              percent_change_display,
              format = "f",
              digits = 2,
              big.mark = ","
            ),
            "%"
          )
        } else {
          "Not available"
        }
      ),
      check.names = FALSE
    )
  },
  striped = TRUE,
  bordered = FALSE,
  spacing = "s"
  )

  # ----------------------------
  # User-drawn area of interest
  # ----------------------------

  pending_aoi_feature <- reactiveVal(NULL)
  saved_aoi_areas <- reactiveVal(list())
  next_aoi_id <- reactiveVal(0L)
  aoi_results_numeric <- reactiveVal(NULL)

  show_aoi_name_dialog <- function() {
    if (is.null(pending_aoi_feature())) {
      showNotification(
        "Draw an area on the map first.",
        type = "warning"
      )
      return(invisible(NULL))
    }

    showModal(
      modalDialog(
        title = "Name this area",
        tags$p(
          "Give the area a name so it can be identified in the results and ",
          "downloaded data."
        ),
        textInput(
          "aoi_name",
          "Area name",
          value = "",
          placeholder = "For example, Upper Dale"
        ),
        easyClose = FALSE,
        footer = tagList(
          modalButton("Back to map"),
          actionButton(
            "save_aoi",
            "Save area",
            class = "btn-primary"
          )
        )
      )
    )

    session$sendCustomMessage("focus_aoi_name", list())
    invisible(NULL)
  }

  saved_areas_sf <- reactive({
    areas <- saved_aoi_areas()
    if (length(areas) == 0) return(NULL)

    dplyr::bind_rows(lapply(areas, function(area) {
      area$polygon |>
        mutate(
          .aoi_id = area$id,
          .aoi_name = area$name
        )
    }))
  })

  combined_saved_aoi_polygon <- reactive({
    areas <- saved_aoi_areas()
    if (length(areas) == 0) return(NULL)

    combined <- sf::st_union(do.call(c, lapply(areas, function(x) {
      sf::st_geometry(sf::st_transform(x$polygon, 27700))
    })))

    sf::st_sf(
      area_name = "All saved areas",
      geometry = combined
    ) |>
      sf::st_transform(4326)
  })

  report_aoi_areas <- reactive({
    areas <- saved_aoi_areas()
    if (length(areas) == 0) return(list())

    lapply(areas, function(area) {
      list(
        id = area$id,
        name = area$name,
        polygon = area$polygon,
        area_km2 = as.numeric(sf::st_area(
          sf::st_transform(area$polygon, 27700)
        )) / 1000000
      )
    })
  })

  redraw_saved_aoi_areas <- function() {
    map_proxy <- leafletProxy("aoi_map", session) |>
      clearGroup("Drawn area") |>
      clearGroup("Saved areas")

    map_data <- saved_areas_sf()
    if (!is.null(map_data) && nrow(map_data) > 0) {
      map_proxy |>
        addPolygons(
          data = map_data,
          group = "Saved areas",
          layerId = ~.aoi_id,
          color = "#ffffff",
          weight = 3,
          opacity = 1,
          fillColor = "#D04A35",
          fillOpacity = 0.28,
          label = ~.aoi_name
        )
    }
  }

  output$aoi_map <- renderLeaflet({
    leaflet(
      options = leafletOptions(
        minZoom = 5,
        maxZoom = 18
      )
    ) |>
      add_app_basemaps(default = "Satellite") |>
      leaflet.extras::addDrawToolbar(
        targetGroup = "Drawn area",
        polylineOptions = FALSE,
        markerOptions = FALSE,
        circleOptions = FALSE,
        circleMarkerOptions = FALSE,
        rectangleOptions = FALSE,
        polygonOptions = drawPolygonOptions(
          showArea = TRUE,
          metric = TRUE
        ),
        editOptions = editToolbarOptions(
          selectedPathOptions = selectedPathOptions()
        ),
        singleFeature = TRUE
      ) |>
      addLayersControl(
        baseGroups = app_basemap_groups,
        options = layersControlOptions(collapsed = TRUE)
      ) |>
      fitBounds(
        lng1 = uk_bounds$xmin,
        lat1 = uk_bounds$ymin,
        lng2 = uk_bounds$xmax,
        lat2 = uk_bounds$ymax
      )
  })

  observeEvent(input$aoi_map_draw_new_feature, {
    pending_aoi_feature(input$aoi_map_draw_new_feature)
    show_aoi_name_dialog()
  })

  observeEvent(input$aoi_map_draw_edited_features, {
    edited <- input$aoi_map_draw_edited_features

    if (
      !is.null(edited$features) &&
        length(edited$features) > 0
    ) {
      pending_aoi_feature(edited$features[[1]])
    }
  })

  observeEvent(input$save_aoi, {
    feature <- pending_aoi_feature()

    if (is.null(feature)) {
      showNotification(
        "Draw an area before saving it.",
        type = "warning"
      )
      return()
    }

    prepared_polygon <- tryCatch(
      prepare_user_polygon(
        draw_feature_to_sf(feature)
      ),
      error = function(error) {
        showNotification(
          conditionMessage(error),
          type = "error",
          duration = 8
        )
        NULL
      }
    )

    if (is.null(prepared_polygon)) {
      return()
    }

    if (is.null(input$aoi_name) || trimws(input$aoi_name) == "") {
      showNotification(
        "Give the area a name before saving it.",
        type = "warning"
      )
      session$sendCustomMessage("focus_aoi_name", list())
      return()
    }

    area_name <- trimws(input$aoi_name)
    existing_names <- vapply(
      saved_aoi_areas(),
      function(area) area$name,
      character(1)
    )

    if (tolower(area_name) %in% tolower(existing_names)) {
      showNotification(
        "Use a different name for each saved area.",
        type = "warning"
      )
      session$sendCustomMessage("focus_aoi_name", list())
      return()
    }

    proposed_areas <- c(
      saved_aoi_areas(),
      list(list(
        id = paste0("aoi_", next_aoi_id() + 1L),
        name = area_name,
        polygon = prepared_polygon$polygon
      ))
    )

    proposed_union <- sf::st_union(do.call(c, lapply(proposed_areas, function(x) {
      sf::st_geometry(sf::st_transform(x$polygon, 27700))
    })))
    proposed_area_km2 <- as.numeric(sf::st_area(proposed_union)) / 1000000

    if (proposed_area_km2 > max_user_polygon_area_km2) {
      showNotification(
        paste0(
          "The combined saved area would be ",
          formatC(proposed_area_km2, format = "f", digits = 1, big.mark = ","),
          " km². The session limit is ", max_user_polygon_area_km2,
          " km²; delete an area or draw a smaller area."
        ),
        type = "error",
        duration = 10
      )
      return()
    }

    next_aoi_id(next_aoi_id() + 1L)
    saved_aoi_areas(proposed_areas)
    pending_aoi_feature(NULL)
    aoi_results_numeric(NULL)
    aoi_wader_class_summary(NULL)
    redraw_saved_aoi_areas()
    updateTextInput(
      session,
      "aoi_name",
      value = ""
    )
    removeModal()

    showNotification(
      paste0("‘", area_name, "’ added to the saved-area list."),
      type = "message"
    )
  })

  observeEvent(input$delete_aoi_id, {
    delete_id <- as.character(input$delete_aoi_id)
    retained <- Filter(
      function(area) !identical(area$id, delete_id),
      saved_aoi_areas()
    )
    saved_aoi_areas(retained)
    aoi_results_numeric(NULL)
    aoi_wader_class_summary(NULL)
    redraw_saved_aoi_areas()
    showNotification("Saved area deleted.", type = "message")
  }, ignoreInit = TRUE)

  output$aoi_status <- renderUI({
    areas <- saved_aoi_areas()

    if (length(areas) == 0) {
      return(tags$p("No areas have been saved."))
    }

    area_items <- lapply(areas, function(area) {
      area_km2 <- as.numeric(
        sf::st_area(sf::st_transform(area$polygon, 27700))
      ) / 1000000

      tags$div(
        class = "saved-aoi-item",
        style = paste(
          "display:flex; align-items:center; justify-content:space-between;",
          "gap:8px; padding:5px 0; border-bottom:1px solid #e2e2e2;"
        ),
        tags$span(
          tags$strong(area$name),
          " — ",
          formatC(area_km2, format = "f", digits = 2, big.mark = ","),
          " km²"
        ),
        tags$button(
          type = "button",
          class = "btn btn-sm btn-link text-danger saved-aoi-delete",
          style = "font-size:22px; line-height:1; padding:0 6px; text-decoration:none;",
          title = "Delete",
          `aria-label` = paste0("Delete ", area$name),
          onclick = sprintf(
            "Shiny.setInputValue('delete_aoi_id','%s',{priority:'event'});",
            gsub("'", "\\\\'", area$id)
          ),
          HTML("&times;")
        )
      )
    })

    tagList(
      tags$p(tags$strong(paste0(length(areas), " saved area", if (length(areas) == 1) "" else "s"))),
      tags$div(class = "saved-aoi-list", area_items)
    )
  })

  output$aoi_results_heading <- renderText({
    n_areas <- length(saved_aoi_areas())
    if (n_areas == 0) return("Predictions for saved areas")
    paste0("Predictions for ", n_areas, " saved area", if (n_areas == 1) "" else "s")
  })

  observeEvent(input$calculate_aoi, {
    calculation_started_at <- Sys.time()
    setTimeLimit(
      cpu = Inf,
      elapsed = calculation_timeout_seconds,
      transient = TRUE
    )
    on.exit(
      {
        setTimeLimit(cpu = Inf, elapsed = Inf, transient = FALSE)
        set_prediction_button_disabled(
          session,
          "calculate_aoi",
          FALSE
        )
        message(
          "User-area calculation finished after ",
          round(
            as.numeric(
              difftime(
                Sys.time(),
                calculation_started_at,
                units = "secs"
              )
            ),
            2
          ),
          " seconds."
        )
      },
      add = TRUE
    )

    areas <- report_aoi_areas()

    if (length(areas) == 0) {
      showNotification(
        "Draw and add at least one area before calculating predictions.",
        type = "warning"
      )
      return()
    }

    aoi_selections <- if (identical(input$aoi_scenario_type, "tow")) {
      list(
        input$aoi_tow_species,
        input$aoi_tow_climates,
        input$aoi_tow_interventions
      )
    } else {
      list(input$aoi_species, input$aoi_climates, input$aoi_scenarios)
    }

    if (!prediction_selections_complete(aoi_selections)) {
      return()
    }

    # Clear earlier results so a failed or empty run cannot leave them on show.
    aoi_results_numeric(NULL)

    wader_classes <- tryCatch(
      purrr::map_dfr(areas, function(area) {
        extract_wader_class_summary(area$polygon) |>
          mutate(
            area_id = area$id,
            area_name = area$name,
            .before = 1
          )
      }),
      error = function(error) {
        message("Wader-index extraction failed: ", conditionMessage(error))
        showNotification(
          paste0(
            "The wader summary could not be calculated for this area. ",
            "Please try a different area, or reload the app and try again."
          ),
          type = "error",
          duration = 10
        )
        NULL
      }
    )

    if (is.null(wader_classes)) {
      return()
    }
    aoi_wader_class_summary(wader_classes)

    aoi_novelty_summary(tryCatch(
      purrr::map_dfr(areas, function(area) {
        extract_climate_novelty_summary(area$polygon) |>
          mutate(area_name = area$name, .before = 1)
      }),
      error = function(error) {
        message("Climate-novelty summary failed: ", conditionMessage(error))
        NULL
      }
    ))

    if (identical(input$aoi_scenario_type, "tow")) {
      combinations <- tidyr::crossing(
        species = as.character(input$aoi_tow_species),
        climate_id = as.character(input$aoi_tow_climates),
        intervention_id = as.character(input$aoi_tow_interventions)
      ) |>
        mutate(
          scenario_id = tow_map_scenario_id(
            climate_id,
            intervention_id
          )
        )

      if (nrow(combinations) > max_prediction_combinations) {
        showNotification(
          paste0(
            "Please select no more than ",
            max_prediction_combinations,
            " species × climate × scenario combinations."
          ),
          type = "warning",
          duration = 8
        )
        return()
      }

      message(
        "User-area TOW calculation started: areas=",
        length(areas),
        "; combinations=",
        nrow(combinations)
      )

      results <- tryCatch(
        {
          scenario_lookup <- combinations |>
            left_join(
              tow_raster_lookup |>
                select(
                  species,
                  species_name,
                  scenario_id,
                  scenario_label
                ),
              by = c("species", "scenario_id")
            )

          scenario_stats <- withProgress(
            message = "Calculating trees outside woodland predictions",
            value = 0,
            {
              total_steps <- length(areas) * nrow(combinations)

              purrr::map_dfr(areas, function(area) {
                polygon_3857_vect <- terra::vect(
                  sf::st_transform(area$polygon, 3857)
                )

                purrr::pmap_dfr(
                  combinations |>
                    select(species, scenario_id),
                  function(species, scenario_id) {
                    raster_pair <- tow_raster_pair(species, scenario_id)
                    stats <- extract_prepared_scenario_stats(
                      raster_pair$baseline_raster_path,
                      raster_pair$absolute_change_raster_path,
                      polygon_3857_vect,
                      exact = TRUE
                    )

                    shiny::incProgress(1 / total_steps)

                    bind_cols(
                      tibble(
                        area_id = area$id,
                        area_name = area$name,
                        area_km2 = area$area_km2,
                        species = species,
                        scenario_id = scenario_id
                      ),
                      stats
                    )
                  }
                )
              })
            }
          )

          combinations |>
            left_join(
              scenario_lookup |>
                select(
                  species,
                  species_name,
                  scenario_id,
                  scenario_label
                ),
              by = c("species", "scenario_id")
            ) |>
            left_join(
              scenario_stats,
              by = c("species", "scenario_id")
            ) |>
            mutate(
              scenario_type = "Trees outside woodland",
              climate_label = tow_map_climate_label(scenario_id),
              scenario_label = tow_map_intervention_label(scenario_id),
              absolute_mean_change =
                scenario_mean - baseline_mean,
              percent_mean_change = if_else(
                is.finite(baseline_mean) & baseline_mean > 0,
                100 * absolute_mean_change / baseline_mean,
                NA_real_
              ),
              scenario_order_index = match(
                intervention_id,
                tow_area_intervention_order
              )
            ) |>
            arrange(
              area_name,
              species_name,
              climate_id,
              scenario_order_index
            ) |>
            select(
              area_id,
              area_name,
              area_km2,
              scenario_type,
              species,
              species_name,
              climate_id,
              climate_label,
              scenario_id,
              scenario_label,
              n_intersecting_cells,
              baseline_mean,
              scenario_mean,
              absolute_mean_change,
              percent_mean_change,
              baseline_weighted_sum,
              scenario_weighted_sum
            )
        },
        error = function(error) {
          showNotification(
            calculation_error_message(
              error,
              "Trees Outside Woodland comparison"
            ),
            type = "error",
            duration = 12
          )
          NULL
        }
      )

      if (!is.null(results)) {
        if (
          nrow(results) == 0 ||
            all(is.na(results$scenario_mean))
        ) {
          showNotification(
            paste(
              "No Trees Outside Woodland predictions intersect the saved areas.",
              "These scenarios are available for England only."
            ),
            type = "warning",
            duration = 10
          )
        } else {
          aoi_results_numeric(results)
          session$sendCustomMessage(
            "scroll_to_results",
            list(id = "aoi_results_section")
          )
        }
      }

      return()
    }

    combinations <- tidyr::crossing(
      species = as.character(input$aoi_species),
      climate_id = as.character(input$aoi_climates),
      scenario_id = as.character(input$aoi_scenarios)
    )

    if (nrow(combinations) > max_prediction_combinations) {
      showNotification(
        paste0(
          "Please select no more than ",
          max_prediction_combinations,
          " species × climate × scenario combinations at a time."
        ),
        type = "warning",
        duration = 8
      )
      return()
    }

    message(
      "User-area woodland calculation started: areas=",
      length(areas),
      "; combinations=",
      nrow(combinations)
    )

    results <- tryCatch(
      {
        scenario_lookup <- combinations |>
          left_join(
            management_raster_lookup |>
              select(
                species,
                species_name,
                climate_id,
                climate_label,
                scenario_id,
                scenario_label
              ),
            by = c("species", "climate_id", "scenario_id")
          )

        scenario_stats <- withProgress(
          message = "Calculating predictions for saved areas",
          value = 0,
          {
            total_steps <- length(areas) * nrow(combinations)

            purrr::map_dfr(areas, function(area) {
              polygon_3857_vect <- terra::vect(
                sf::st_transform(area$polygon, 3857)
              )

              purrr::pmap_dfr(
                combinations,
                function(
                  species,
                  climate_id,
                  scenario_id
                ) {
                  raster_pair <- management_raster_pair(
                    species,
                    climate_id,
                    scenario_id
                  )
                  stats <- extract_prepared_scenario_stats(
                    raster_pair$baseline_raster_path,
                    raster_pair$absolute_change_raster_path,
                    polygon_3857_vect,
                    exact = TRUE
                  )

                  shiny::incProgress(1 / total_steps)

                  answer <- bind_cols(
                    tibble(
                      area_id = area$id,
                      area_name = area$name,
                      area_km2 = area$area_km2,
                      species = species,
                      climate_id = climate_id,
                      scenario_id = scenario_id
                    ),
                    stats
                  )

                  rm(stats)
                  gc(full = FALSE)
                  answer
                }
              )
            })
          }
        )

        combinations |>
          left_join(
            scenario_lookup |>
              select(
                species,
                species_name,
                climate_id,
                climate_label,
                scenario_id,
                scenario_label
              ),
            by = c("species", "climate_id", "scenario_id")
          ) |>
          left_join(
            scenario_stats,
            by = c("species", "climate_id", "scenario_id")
          ) |>
          mutate(
            scenario_type = "Woodland expansion",
            absolute_mean_change =
              scenario_mean - baseline_mean,
            percent_mean_change = if_else(
              is.finite(baseline_mean) & baseline_mean > 0,
              100 * absolute_mean_change / baseline_mean,
              NA_real_
            ),
            climate_order_index = match(
              climate_id,
              management_climate_order
            ),
            scenario_order_index = match(
              scenario_id,
              management_scenario_order
            ),
            species_order = match(species, woodland_index_species_order)
          ) |>
          arrange(
            area_name,
            is.na(species_order),
            species_order,
            species_name,
            climate_order_index,
            scenario_order_index
          ) |>
          select(
            area_id,
            area_name,
            area_km2,
            scenario_type,
            species,
            species_name,
            climate_id,
            climate_label,
            scenario_id,
            scenario_label,
            n_intersecting_cells,
            baseline_mean,
            scenario_mean,
            absolute_mean_change,
            percent_mean_change,
            baseline_weighted_sum,
            scenario_weighted_sum
          )
      },
      error = function(error) {
        showNotification(
          calculation_error_message(
            error,
            "Woodland Expansion comparison"
          ),
          type = "error",
          duration = 12
        )
        NULL
      }
    )

    if (!is.null(results)) {
      aoi_results_numeric(results)
      session$sendCustomMessage(
        "scroll_to_results",
        list(id = "aoi_results_section")
      )
    }
  })

  output$aoi_results_table <- renderTable({
    results <- aoi_results_numeric()
    req(results)

    results |>
      transmute(
        Area = area_name,
        `Scenario type` = scenario_type,
        `Species or index` = species_name,
        `Climate period` = climate_label,
        Scenario = scenario_label,
        `Intersecting tetrads` = format(
          n_intersecting_cells,
          big.mark = ",",
          scientific = FALSE
        ),
        `Baseline abundance index` = if_else(
          is.finite(baseline_mean),
          formatC(
            baseline_mean,
            format = "f",
            digits = 3,
            big.mark = ","
          ),
          "Not available"
        ),
        `Predicted change from baseline` = if_else(
          is.finite(percent_mean_change),
          paste0(
            ifelse(percent_mean_change > 0, "+", ""),
            formatC(
              ifelse(
                abs(percent_mean_change) < 0.005,
                0,
                percent_mean_change
              ),
              format = "f",
              digits = 2,
              big.mark = ","
            ),
            "%"
          ),
          "Not available"
        )
      )
  },
  striped = TRUE,
  bordered = FALSE,
  spacing = "s"
  )

  output$aoi_wader_class_table <- renderTable({
    summary_data <- aoi_wader_class_summary()
    req(summary_data)
    wader_class_summary_table(summary_data)
  },
  striped = TRUE,
  bordered = FALSE,
  spacing = "s",
  width = "100%"
  )

  output$aoi_wader_class_plot <- renderPlot({
    summary_data <- aoi_wader_class_summary()
    req(summary_data)
    wader_class_summary_plot(summary_data)
  })

  observeEvent(input$request_download_aoi_results, {
    if (is.null(aoi_results_numeric()) || is.null(aoi_wader_class_summary())) {
      showNotification(
        "Generate predictions before downloading results.",
        type = "warning"
      )
      return()
    }

    showModal(modalDialog(
      title = "Limitations",
      download_warning_body(),
      easyClose = FALSE,
      footer = tagList(
        modalButton("Cancel"),
        downloadButton(
          "download_aoi_results",
          "Download results"
        )
      )
    ))
  })

  output$download_aoi_results <- downloadHandler(
    filename = function() {
      paste0(
        "all_saved_areas",
        "_predictions_",
        format(Sys.Date(), "%Y%m%d"),
        ".xlsx"
      )
    },
    content = function(file) {
      results <- aoi_results_numeric()
      wader_summary <- aoi_wader_class_summary()
      req(results, wader_summary)
      writexl::write_xlsx(
        prepare_results_workbook(results, wader_summary, aoi_novelty_summary()),
        path = file
      )
    }
  )

  # ----------------------------
  # England Trees Outside Woodland map
  # ----------------------------

  output$tow_map <- renderLeaflet({
    initial_species <- "BF"
    initial_scenario <- "current__uniform_plus_5pct"
    lyr <- make_tow_prediction_layer(initial_species, initial_scenario)

    leaflet(
      options = leafletOptions(
        minZoom = 5,
        maxZoom = 12,
        zoomSnap = 1,
        preferCanvas = TRUE,
        maxBounds = list(
          list(england_bounds$ymin, england_bounds$xmin),
          list(england_bounds$ymax, england_bounds$xmax)
        ),
        maxBoundsViscosity = 1.0
      )
    ) |>
      add_app_basemaps(default = "Satellite") |>
      addRasterImage(
        lyr$raster,
        colors = lyr$palette,
        layerId = "tow_prediction_raster",
        opacity = 0.65,
        project = FALSE,
        group = "Prediction",
        maxBytes = 30 * 1024 * 1024
      ) |>
      addLegend(
        position = "bottomright",
        pal = lyr$palette,
        values = c(-lyr$display_limit, lyr$display_limit),
        title = htmltools::htmlEscape(
          absolute_change_legend_title(lyr$summary$species_name[[1]])
        ),
        opacity = 0.65
      ) |>
      add_reliability_badge("BF") |>
      addLayersControl(
        baseGroups = app_basemap_groups,
        overlayGroups = c("Prediction"),
        options = layersControlOptions(collapsed = FALSE)
      ) |>
      fitBounds(
        lng1 = england_bounds$xmin,
        lat1 = england_bounds$ymin,
        lng2 = england_bounds$xmax,
        lat2 = england_bounds$ymax
      )
  })

  selected_tow_summary <- reactiveVal(
    tow_raster_lookup |>
      filter(
        species == "BF",
        scenario_id == "current__uniform_plus_5pct"
      )
  )

  observeEvent(input$run_tow_scenario, {
    req(input$tow_species)
    req(input$tow_climate)
    req(input$tow_scenario)
    req(input$tow_opacity)

    scenario_id <- tow_map_scenario_id(
      input$tow_climate,
      input$tow_scenario
    )

    lyr <- make_tow_prediction_layer(
      input$tow_species,
      scenario_id
    )

    selected_tow_summary(lyr$summary)

    leafletProxy("tow_map", session) |>
      clearGroup("Prediction") |>
      clearControls() |>
      addRasterImage(
        lyr$raster,
        colors = lyr$palette,
        layerId = "tow_prediction_raster",
        opacity = input$tow_opacity,
        project = FALSE,
        group = "Prediction",
        maxBytes = 30 * 1024 * 1024
      ) |>
      addLegend(
        position = "bottomright",
        pal = lyr$palette,
        values = c(-lyr$display_limit, lyr$display_limit),
        title = htmltools::htmlEscape(
          absolute_change_legend_title(lyr$summary$species_name[[1]])
        ),
        opacity = input$tow_opacity
      ) |>
      add_reliability_badge(input$tow_species) |>
      addLayersControl(
        baseGroups = app_basemap_groups,
        overlayGroups = c("Prediction"),
        options = layersControlOptions(collapsed = FALSE)
      )
  }, ignoreInit = TRUE)

  output$tow_reliability_note <- renderUI({
    req(input$tow_species)
    model_reliability_note(input$tow_species)
  })

  output$tow_summary_table <- renderTable(
    {
      x <- selected_tow_summary()
      # The start-up checks guarantee exactly one lookup row for every
      # supported species and scenario, including each baseline.
      baseline_mean <- tow_raster_lookup |>
        filter(
          species == x$species[[1]],
          scenario_id == tow_baseline_scenario_id(x$scenario_id[[1]])
        ) |>
        pull(mean_prediction)

      x |>
        transmute(
          `Species or index` = species_name,
          `Climate period` = tow_map_climate_label(scenario_id),
          Scenario = tow_map_intervention_label(scenario_id),
          `Baseline abundance index` = if (is.finite(baseline_mean)) {
            formatC(
              baseline_mean,
              format = "f",
              digits = 3,
              big.mark = ","
            )
          } else {
            "Not available"
          },
          `Predicted change from baseline (%)` =
            round(percentage_change_in_mean, 1),
          `Tetrads with additional tree cover` = format(
            n_tetrads_changed,
            big.mark = ",",
            scientific = FALSE,
            trim = TRUE
          ),
          `Additional tree cover (ha)` = format(
            round(total_additional_TOW_ha),
            big.mark = ",",
            scientific = FALSE,
            trim = TRUE
          )
        )
    },
    striped = TRUE,
    bordered = TRUE,
    hover = TRUE,
    spacing = "s",
    width = "100%"
  )

  # ----------------------------
  # ----------------------------

  # ----------------------------
  # Strategic areas map
  # ----------------------------

  # The combined strategic-area page uses the map to choose an area. Scenario
  # comparisons are calculated only when the button is pressed, matching the
  # User polygon workflow.
  output$lnrs_map <- renderLeaflet({
    map_data <- lnrs_sf |>
      mutate(
        .lnrs_click_popup = paste0(
          "<div style='min-width: 220px;'>",
          "<strong>", htmltools::htmlEscape(.lnrs_name), "</strong>",
          "<br>Framework: ", htmltools::htmlEscape(.area_framework),
          "<br>Area: ", fmt_popup_num(.lnrs_area_km2, 1), " km²",
          "</div>"
        )
      )

    leaflet(
      options = leafletOptions(
        minZoom = 5,
        maxZoom = 12,
        zoomSnap = 1,
        preferCanvas = TRUE,
        maxBounds = list(
          list(uk_bounds$ymin, uk_bounds$xmin),
          list(uk_bounds$ymax, uk_bounds$xmax)
        ),
        maxBoundsViscosity = 1.0
      )
    ) |>
      add_app_basemaps(default = "Satellite") |>
      addPolygons(
        data = map_data,
        fillColor = ~area_framework_palette(.area_framework),
        fillOpacity = lnrs_fill_opacity,
        color = "#f2f6fa",
        weight = 1,
        opacity = 0.9,
        smoothFactor = 0.5,
        group = "Strategic areas",
        popup = ~.lnrs_click_popup,
        label = ~.lnrs_name,
        layerId = ~.lnrs_id,
        highlightOptions = highlightOptions(
          weight = 3,
          color = "#ffffff",
          fillOpacity = min(lnrs_fill_opacity + 0.15, 0.9),
          bringToFront = TRUE
        )
      ) |>
      addLegend(
        position = "bottomright",
        pal = area_framework_palette,
        values = map_data$.area_framework,
        title = "Area framework",
        opacity = lnrs_fill_opacity
      ) |>
      addLayersControl(
        baseGroups = app_basemap_groups,
        overlayGroups = "Strategic areas",
        options = layersControlOptions(collapsed = FALSE)
      ) |>
      fitBounds(
        lng1 = uk_bounds$xmin,
        lat1 = uk_bounds$ymin,
        lng2 = uk_bounds$xmax,
        lat2 = uk_bounds$ymax
      )
  })

  # Build the map even while its tab is hidden. Without this, Shiny can suspend
  # the output before Leaflet has created a client-side map for the tab-show
  # refresh handler to resize.
  outputOptions(output, "lnrs_map", suspendWhenHidden = FALSE)

  observeEvent(input$calculate_strategic_area, {
    calculation_started_at <- Sys.time()
    setTimeLimit(
      cpu = Inf,
      elapsed = calculation_timeout_seconds,
      transient = TRUE
    )
    on.exit(
      {
        setTimeLimit(cpu = Inf, elapsed = Inf, transient = FALSE)
        set_prediction_button_disabled(
          session,
          "calculate_strategic_area",
          FALSE
        )
        message(
          "Strategic-area calculation finished after ",
          round(
            as.numeric(
              difftime(
                Sys.time(),
                calculation_started_at,
                units = "secs"
              )
            ),
            2
          ),
          " seconds."
        )
      },
      add = TRUE
    )

    id <- selected_lnrs_id()

    if (is.null(id) || is.na(id)) {
      showNotification(
        "Select a strategic area before calculating predictions.",
        type = "warning"
      )
      return()
    }

    strategic_selections <- if (identical(input$strategic_area_type, "tow")) {
      list(
        input$strategic_area_tow_species,
        input$strategic_area_tow_climates,
        input$strategic_area_tow_interventions
      )
    } else {
      list(
        input$strategic_area_species,
        input$strategic_area_climates,
        input$strategic_area_scenarios
      )
    }

    if (!prediction_selections_complete(strategic_selections)) {
      return()
    }

    # Clear earlier results so a failed or empty run cannot leave them on show
    # beside the new wader-class summary.
    strategic_area_results_numeric(NULL)

    area_polygon <- lnrs_sf |>
      filter(.lnrs_id == id) |>
      slice(1)
    area_name <- area_polygon$.lnrs_name[[1]]
    strategic_area_km2 <- as.numeric(area_polygon$.lnrs_area_km2[[1]])
    wader_classes <- tryCatch(
      extract_wader_class_summary(area_polygon) |>
        mutate(area_name = .env$area_name, .before = 1),
      error = function(error) {
        message("Wader-index extraction failed: ", conditionMessage(error))
        showNotification(
          paste0(
            "The wader summary could not be calculated for this area. ",
            "Please try a different area, or reload the app and try again."
          ),
          type = "error",
          duration = 10
        )
        NULL
      }
    )

    if (is.null(wader_classes)) {
      return()
    }
    strategic_wader_class_summary(wader_classes)

    strategic_novelty_summary(tryCatch(
      extract_climate_novelty_summary(area_polygon) |>
        mutate(area_name = .env$area_name, .before = 1),
      error = function(error) {
        message("Climate-novelty summary failed: ", conditionMessage(error))
        NULL
      }
    ))

    message(
      "Strategic-area calculation started: area=",
      area_name,
      "; area_km2=",
      round(strategic_area_km2, 2),
      "; type=",
      input$strategic_area_type
    )

    if (input$strategic_area_type == "tow") {
      tow_combinations <- tidyr::crossing(
        species = as.character(input$strategic_area_tow_species),
        climate_id = as.character(input$strategic_area_tow_climates),
        intervention_id = as.character(
          input$strategic_area_tow_interventions
        )
      ) |>
        mutate(
          scenario_id = tow_map_scenario_id(
            climate_id,
            intervention_id
          )
        )

      tow_combination_count <- nrow(tow_combinations)

      if (tow_combination_count > max_prediction_combinations) {
        showNotification(
          paste0(
            "Please select no more than ",
            max_prediction_combinations,
            " species × climate × scenario combinations."
          ),
          type = "warning",
          duration = 8
        )
        return()
      }

      message(
        "Strategic-area TOW combinations: ",
        tow_combination_count
      )

      results <- tryCatch(
        {
          scenario_lookup <- tow_combinations |>
            left_join(
              tow_raster_lookup |>
                select(
                  species,
                  species_name,
                  scenario_id,
                  scenario_label
                ),
              by = c("species", "scenario_id")
            )

          polygon_3857_vect <- lnrs_sf_3857 |>
            filter(.lnrs_id == id) |>
            slice(1) |>
            terra::vect()

          scenario_stats <- withProgress(
            message = "Calculating strategic-area predictions",
            value = 0,
            {
              purrr::pmap_dfr(
                tow_combinations |>
                  select(species, scenario_id),
                function(species, scenario_id) {
                  raster_pair <- tow_raster_pair(species, scenario_id)
                  stats <- extract_prepared_scenario_stats(
                    raster_pair$baseline_raster_path,
                    raster_pair$absolute_change_raster_path,
                    polygon_3857_vect,
                    exact = TRUE
                  )
                  shiny::incProgress(1 / tow_combination_count)

                  bind_cols(
                    tibble(species, scenario_id),
                    stats
                  )
                }
              )
            }
          )

          tow_combinations |>
            left_join(
              scenario_lookup |>
                select(
                  species,
                  species_name,
                  scenario_id,
                  scenario_label
                ),
              by = c("species", "scenario_id")
            ) |>
            left_join(
              scenario_stats,
              by = c("species", "scenario_id")
            ) |>
            mutate(
              area_id = id,
              area_name = area_name,
              area_km2 = strategic_area_km2,
              scenario_type = "Trees outside woodland",
              climate_label = tow_map_climate_label(scenario_id),
              scenario_label = tow_map_intervention_label(scenario_id),
              percent_mean_change = if_else(
                is.finite(baseline_mean) & baseline_mean > 0,
                100 * (scenario_mean - baseline_mean) / baseline_mean,
                NA_real_
              ),
              scenario_order_index = match(
                intervention_id,
                tow_area_intervention_order
              ),
              species_order = match(species, woodland_index_species_order)
            ) |>
            arrange(
              is.na(species_order),
              species_order,
              species_name,
              climate_id,
              scenario_order_index
            ) |>
            select(
              area_id,
              area_name,
              area_km2,
              scenario_type,
              species,
              species_name,
              climate_id,
              climate_label,
              scenario_id,
              scenario_label,
              n_intersecting_cells,
              baseline_mean,
              scenario_mean,
              percent_mean_change
            )
        },
        error = function(error) {
          showNotification(
            calculation_error_message(
              error,
              "Strategic-area comparison"
            ),
            type = "error",
            duration = 12
          )
          NULL
        }
      )

      if (is.null(results)) {
        return()
      }

      if (nrow(results) == 0 || all(is.na(results$scenario_mean))) {
        showNotification(
          paste(
            "No Trees outside Woodland predictions are available for",
            "this area. These scenarios are available for England only."
          ),
          type = "warning",
          duration = 10
        )
        return()
      }
    } else {
      combinations <- tidyr::crossing(
        species = as.character(input$strategic_area_species),
        climate_id = as.character(input$strategic_area_climates),
        scenario_id = as.character(input$strategic_area_scenarios)
      )

      if (nrow(combinations) > max_prediction_combinations) {
        showNotification(
          paste0(
            "Please select no more than ",
            max_prediction_combinations,
            " combinations at a time."
          ),
          type = "warning",
          duration = 8
        )
        return()
      }

      results <- tryCatch(
        {
          scenario_lookup <- combinations |>
            left_join(
              management_raster_lookup |>
                select(
                  species,
                  species_name,
                  climate_id,
                  climate_label,
                  scenario_id,
                  scenario_label
                ),
              by = c("species", "climate_id", "scenario_id")
            )

          polygon_3857_vect <- lnrs_sf_3857 |>
            filter(.lnrs_id == id) |>
            slice(1) |>
            terra::vect()

          scenario_stats <- withProgress(
            message = "Calculating strategic-area predictions",
            value = 0,
            {
              purrr::pmap_dfr(
                combinations,
                function(
                  species,
                  climate_id,
                  scenario_id
                ) {
                  raster_pair <- management_raster_pair(
                    species,
                    climate_id,
                    scenario_id
                  )
                  stats <- extract_prepared_scenario_stats(
                    raster_pair$baseline_raster_path,
                    raster_pair$absolute_change_raster_path,
                    polygon_3857_vect,
                    exact = TRUE
                  )
                  shiny::incProgress(1 / nrow(combinations))

                  bind_cols(
                    tibble(species, climate_id, scenario_id),
                    stats
                  )
                }
              )
            }
          )

          combinations |>
            left_join(
              scenario_lookup |>
                select(
                  species,
                  species_name,
                  climate_id,
                  climate_label,
                  scenario_id,
                  scenario_label
                ),
              by = c("species", "climate_id", "scenario_id")
            ) |>
            left_join(
              scenario_stats,
              by = c("species", "climate_id", "scenario_id")
            ) |>
            mutate(
              area_id = id,
              area_name = area_name,
              area_km2 = strategic_area_km2,
              scenario_type = "Woodland expansion",
              percent_mean_change = if_else(
                is.finite(baseline_mean) & baseline_mean > 0,
                100 * (scenario_mean - baseline_mean) /
                  baseline_mean,
                NA_real_
              ),
              climate_order_index = match(
                climate_id,
                management_climate_order
              ),
              scenario_order_index = match(
                scenario_id,
                management_scenario_order
              ),
              species_order = match(species, woodland_index_species_order)
            ) |>
            arrange(
              is.na(species_order),
              species_order,
              species_name,
              climate_order_index,
              scenario_order_index
            ) |>
            select(
              area_id,
              area_name,
              area_km2,
              scenario_type,
              species,
              species_name,
              climate_id,
              climate_label,
              scenario_id,
              scenario_label,
              n_intersecting_cells,
              baseline_mean,
              scenario_mean,
              percent_mean_change
            )
        },
        error = function(error) {
          showNotification(
            calculation_error_message(
              error,
              "Strategic-area comparison"
            ),
            type = "error",
            duration = 12
          )
          NULL
        }
      )
    }

    if (!is.null(results)) {
      strategic_area_results_numeric(results)
      session$sendCustomMessage(
        "scroll_to_results",
        list(id = "strategic_results_section")
      )
    }
  })

  output$strategic_area_results_table <- renderTable({
    results <- strategic_area_results_numeric()
    req(results)

    results |>
      transmute(
        Area = area_name,
        `Species or index` = species_name,
        `Climate period` = climate_label,
        Scenario = scenario_label,
        `Intersecting tetrads` = format(
          n_intersecting_cells,
          big.mark = ",",
          trim = TRUE
        ),
        `Baseline abundance index` = if_else(
          is.finite(baseline_mean),
          formatC(
            baseline_mean,
            format = "f",
            digits = 3,
            big.mark = ","
          ),
          "No data"
        ),
        `Predicted change from baseline` = if_else(
          is.finite(percent_mean_change),
          paste0(
            if_else(percent_mean_change > 0, "+", ""),
            formatC(
              percent_mean_change,
              format = "f",
              digits = 2,
              big.mark = ","
            ),
            "%"
          ),
          "No data"
        )
      )
  },
  striped = TRUE,
  bordered = TRUE,
  hover = TRUE,
  width = "100%"
  )

  # ----------------------------
  # Strategic-area summary header, wader classes and download
  # ----------------------------

  selected_area_metadata <- reactive({
    id <- selected_lnrs_id()

    if (is.null(id) || is.na(id)) {
      return(NULL)
    }

    lnrs_sf |>
      sf::st_drop_geometry() |>
      filter(.lnrs_id == id) |>
      slice(1)
  })

  output$selected_area_summary_header <- renderUI({
    area <- selected_area_metadata()

    if (is.null(area) || nrow(area) == 0) {
      return(
        tags$p(
          "Click an area on the LNRS / Strategic Areas map to populate the summary tables."
        )
      )
    }

    tags$div(
      tags$h4(area$.lnrs_name),
      tags$p(
        tags$strong("Framework: "), area$.area_framework,
        tags$br(),
        tags$strong("Area: "), fmt_popup_num(area$.lnrs_area_km2, 1), " km²"
      )
    )
  })

  output$strategic_wader_class_table <- renderTable({
    summary_data <- strategic_wader_class_summary()
    req(summary_data)
    wader_class_summary_table(summary_data)
  },
  striped = TRUE,
  bordered = FALSE,
  spacing = "s",
  width = "100%"
  )

  output$strategic_wader_class_plot <- renderPlot({
    summary_data <- strategic_wader_class_summary()
    req(summary_data)
    wader_class_summary_plot(summary_data)
  })

  observeEvent(input$request_download_lnrs_summary, {
    if (
      is.null(strategic_area_results_numeric()) ||
        is.null(strategic_wader_class_summary())
    ) {
      showNotification(
        "Generate predictions before downloading results.",
        type = "warning"
      )
      return()
    }

    showModal(modalDialog(
      title = "Limitations",
      download_warning_body(),
      easyClose = FALSE,
      footer = tagList(
        modalButton("Cancel"),
        downloadButton(
          "download_lnrs_summary",
          "Download results"
        )
      )
    ))
  })

  output$download_lnrs_summary <- downloadHandler(
    filename = function() {
      paste0(
        "strategic_area_scenario_results_",
        format(Sys.Date(), "%Y%m%d"),
        ".xlsx"
      )
    },
    content = function(file) {
      results <- strategic_area_results_numeric()
      wader_summary <- strategic_wader_class_summary()
      req(results, wader_summary)

      writexl::write_xlsx(
        prepare_results_workbook(
          results, wader_summary, strategic_novelty_summary()
        ),
        path = file
      )
    }
  )

}

shinyApp(ui, server)
