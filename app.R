library(shiny)

# 1. Read the original local dataset. No synthetic records are generated.
path <- 'state-referral-policies-for-public-release.csv'
if (!file.exists(path)) stop('Place the original CSV beside app.R: ', path)
raw <- read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)
required <- c('State', 'Referral policy category', 'State policy summary')
if (!all(required %in% names(raw))) stop('CSV must contain: ', paste(required, collapse=', '))
p <- data.frame(state=trimws(raw[[required[1]]]), category=trimws(raw[[required[2]]]), summary=raw[[required[3]]], stringsAsFactors=FALSE)
# Normalize punctuation, spaces and case in jurisdiction names.
normalize_state <- function(x) {
  gsub("[^a-z]", "", tolower(trimws(x)))
}
lookup <- setNames(c(state.abb, "DC"), normalize_state(c(state.name, "District of Columbia")))
lookup <- c(lookup, setNames(c(state.abb, "DC"), normalize_state(c(state.abb, "DC"))), washingtondc = "DC")
p$abbr <- unname(lookup[normalize_state(p$state)])
if (anyNA(p$abbr)) stop('Unrecognized jurisdiction: ', paste(unique(p$state[is.na(p$abbr)]),collapse=', '))
p$category[is.na(p$category)|p$category==''] <- 'Not specified'
p$summary[is.na(p$summary)] <- ''
# Preserve source categories; only recognized wording receives sequential blue.
rank_category <- function(s) {
 s <- tolower(s)
 if (grepl('only.*(other|additional)',s)) return(1L)
 if (grepl('certain circumstances|conditional',s)) return(2L)
 if (grepl('mandatory|always|all cases|all circumstances|^law enforcement notified$|^law enforcement is notified$|^law enforcement must be notified$',s)) return(3L)
 4L
}
cats <- unique(p$category); cats <- cats[order(vapply(cats,rank_category,integer(1)),cats)]
colors <- setNames(c('#83B9F4','#3478D4','#153B91','#B8BEC6')[vapply(cats,rank_category,integer(1))],cats)
# 2. Geographic tile coordinates (one equal-sized tile per jurisdiction).
rows <- c('AK . . . . . . . . . . ME','. . . . . . . . . VT NH .','WA ID MT ND MN WI . MI . NY MA .','OR NV WY SD IA IL IN OH PA NJ CT RI','CA UT CO NE MO KY WV VA MD DE . .','. AZ NM KS AR TN . NC SC DC . .','. . . OK LA MS AL GA . . . .','HI . . TX . . . . FL . . .')
geo <- do.call(rbind,lapply(seq_along(rows),function(i){v<-strsplit(rows[i],' ',fixed=TRUE)[[1]];data.frame(abbr=v,x=seq_along(v),y=i)})); geo<-geo[geo$abbr!='.',]
stopifnot(setequal(geo$abbr,c(state.abb,'DC')), !anyDuplicated(geo$abbr))
geo$state <- c(setNames(state.name,state.abb),DC='District of Columbia')[geo$abbr]
geo$region <- c(setNames(sub('North Central','Midwest',as.character(state.region)),state.abb),DC='South')[geo$abbr]
geo$category <- vapply(geo$abbr,function(a){v<-unique(p$category[p$abbr==a]);if(!length(v)) 'No data' else if(length(v)>1) 'Multiple classifications' else v},character(1))
colors <- c(colors,'No data'='#F1F3F5','Multiple classifications'='#9B91A9'); colors<-colors[!duplicated(names(colors))]
legend_cats <- unique(c(cats,geo$category)); legend_cats<-legend_cats[legend_cats %in% names(colors)]
# 3. Visual interface. Native buttons provide keyboard access and focus.
css <- '
*{box-sizing:border-box} body{margin:0;background:white;color:#242c38;font:14px Inter,Arial,sans-serif} .container-fluid{padding:0} .atlas{max-width:none;min-height:100vh;padding:20px 30px;display:flex;flex-direction:column;gap:12px} h1{font:500 clamp(21px,2.4vw,32px) Georgia,serif;margin:0} .toolbar,.footer,.legend{display:flex;align-items:center;gap:10px;flex-wrap:wrap} .toolbar{border-bottom:1px solid #ddd;padding-bottom:10px} .toolbar .form-group{margin:0} .toolbar label{font-size:11px;color:#475569} .btn{border-radius:3px} .workspace{display:flex;flex:1;min-height:0;gap:24px;align-items:center} .visual{flex:1;min-width:0} .tilegrid{display:grid;grid-template-columns:repeat(12,minmax(0,1fr));grid-template-rows:repeat(8,1fr);gap:5px;width:min(100%,calc((100vh - 245px)*1.5));margin:12px auto;aspect-ratio:12/8} .tile{border:0;border-radius:2px;min-width:0;min-height:0;font-size:clamp(10px,1.5vw,19px);font-weight:600;cursor:pointer;padding:0} .tile:hover,.tile:focus-visible{outline:2px solid #202b40;outline-offset:1px;z-index:1} .tile.selected{outline:3px solid #172033;outline-offset:1px} .legend{justify-content:center;gap:8px} .legend button{background:white;border:1px solid #ddd;padding:7px 9px;text-align:left;font-size:12px;max-width:300px} .legend button.active{border-color:#153b91;background:#eef3fa} .swatch{display:inline-block;width:12px;height:12px;margin-right:6px;vertical-align:middle} .details{width:min(340px,32vw);border-left:1px solid #ddd;padding:0 0 0 18px;max-height:65vh;overflow:auto} .details h2{font:500 23px Georgia,serif;margin:10px 0} .record{border-bottom:1px solid #ddd;padding:10px 0} .record p{line-height:1.55;white-space:pre-wrap} .muted{color:#64748b;font-size:12px} .footer{border-top:1px solid #ddd;padding-top:10px;justify-content:space-between} .footer a{color:#153b91} mark{background:#ffedaa;color:#222} @media(max-width:800px){.atlas{padding:12px}.workspace{display:block}.details{width:100%;max-height:none;border-left:0;border-top:1px solid #ddd;padding:10px 0}.tilegrid{width:100%;gap:3px}.toolbar .form-group{max-width:100%}}'
css <- paste0(css, "\n.workspace{align-items:flex-start;flex:0}.atlas{min-height:100vh}.tilegrid{margin:12px auto;max-width:900px}.details{margin-top:12px}.legend{justify-content:flex-start;margin-top:12px}.legend button,.legend button.active{border:0;background:transparent;border-bottom:2px solid transparent}.legend button.active{border-bottom-color:#153b91}.tile{transition:opacity .15s,outline-color .15s}.tile.dim-hover{opacity:.18}.tile.peer-hover{outline:2px solid #172033;outline-offset:1px}.policy-group{margin:12px 0 20px}.policy-group h3{font:500 17px Georgia,serif;margin:0 0 8px;padding-bottom:6px}.group-tiles{display:grid;grid-template-columns:repeat(auto-fill,minmax(48px,1fr));gap:5px}.group-tiles .tile{aspect-ratio:1;max-width:85px}.atlas-tip{position:fixed;z-index:99999;pointer-events:none;background:white;border:1px solid #cbd5e1;box-shadow:0 4px 18px #0002;padding:12px;width:300px;max-width:90vw;border-radius:4px}.atlas-tip strong{font:500 19px Georgia,serif}.atlas-tip p{margin:8px 0;line-height:1.4}.atlas-tip small{color:#64748b}")
js <- "document.addEventListener('click',function(e){var b=e.target.closest('[data-atlas]');if(b) Shiny.setInputValue('atlas_event',{kind:b.dataset.atlas,value:b.dataset.value},{priority:'event'});}); function atlasFull(){var a=document.getElementById('atlas');if(document.fullscreenElement)document.exitFullscreen();else if(a.requestFullscreen)a.requestFullscreen();}\nlet tip; function clearHover(){if(tip)tip.remove();tip=null;document.querySelectorAll('.dim-hover,.peer-hover').forEach(x=>x.classList.remove('dim-hover','peer-hover'));} function placeTip(e){if(!tip)return;let r=tip.getBoundingClientRect();tip.style.left=Math.max(4,Math.min(e.clientX+15,innerWidth-r.width-8))+'px';tip.style.top=Math.max(4,Math.min(e.clientY+15,innerHeight-r.height-8))+'px';} document.addEventListener('pointerover',function(e){let b=e.target.closest('[data-atlas]');if(!b||b.contains(e.relatedTarget))return;clearHover();if(b.dataset.atlas==='legend'){document.querySelectorAll('.tile').forEach(t=>{if(t.dataset.category!==b.dataset.value)t.classList.add('dim-hover');});}if(b.dataset.atlas==='state'){tip=document.createElement('div');tip.className='atlas-tip';let h=document.createElement('strong');h.textContent=b.dataset.name;tip.append(h);let c=document.createElement('p');c.textContent=b.dataset.category;c.style.color='#153b91';tip.append(c);let p=document.createElement('p');p.textContent=b.dataset.summary;tip.append(p);let f=document.createElement('small');f.textContent='Click to explore full policy';tip.append(f);document.getElementById('atlas').append(tip);placeTip(e);}});document.addEventListener('pointermove',placeTip);document.addEventListener('pointerout',function(e){let b=e.target.closest('[data-atlas]');if(b&&!b.contains(e.relatedTarget))clearHover();});document.addEventListener('click',clearHover);"
ui <- fluidPage(tags$head(tags$style(HTML(css)),tags$script(HTML(js))),
 div(id='atlas',class='atlas',h1('When is prenatal substance use reported to law enforcement?'),
 div(class='toolbar',textInput('query','Search states or policy text',placeholder='State or keyword',width='240px'),selectInput('region','Region',c('All regions','Northeast','Midwest','South','West'),width='145px'),radioButtons('arrangement','Arrange tiles',c('Geographic'='geo','By policy'='group'),inline=TRUE),checkboxInput('compare','Compare states',FALSE),actionButton('reset','Reset'),tags$button(type='button',class='btn btn-default',onclick='atlasFull()', 'Fullscreen')),
 div(class='workspace',div(class='visual',uiOutput('map'),uiOutput('legend'),div(class='muted',style='text-align:center;margin-top:8px',textOutput('count',inline=TRUE))),uiOutput('details')),
 div(class='footer',div(class='muted','Source: The Marshall Project (2026) · ',tags$a(href='https://www.themarshallproject.org/2026/02/10/pregnancy-drug-criminal-referrals-methodology',target='_blank','Methodology'),' · Blue shades indicate provisional referral breadth, not policy quality.'),div(actionButton('table','Data table'),downloadButton('csv','CSV'),actionButton('info','About')))))
# 4. Linked interactions. Filters preserve geographic context.
server <- function(input,output,session){
 selected <- reactiveVal(character()); active <- reactiveVal(character())
 matching <- reactive({q<-tolower(trimws(input$query)); text<-tolower(paste(p$state,p$abbr,p$category,p$summary)); ok<-if(nzchar(q)) grepl(q,text,fixed=TRUE) else rep(TRUE,nrow(p)); ids<-if(nzchar(q)) unique(p$abbr[ok]) else geo$abbr; if(input$region!='All regions') ids<-intersect(ids,geo$abbr[geo$region==input$region]); ids})
 visible <- reactive({ids<-matching(); if(length(active())) ids<-intersect(ids,geo$abbr[geo$category %in% active()]);ids})
 observeEvent(input$atlas_event,{e<-input$atlas_event;v<-e$value;if(e$kind=='legend'){active(if(v %in% active()) setdiff(active(),v) else c(active(),v))} else if(e$kind=='state' && v %in% geo$abbr){if(input$compare) selected(if(v %in% selected()) setdiff(selected(),v) else c(selected(),v)) else selected(if(identical(selected(),v)) character() else v)} else if(e$kind=='remove') selected(setdiff(selected(),v)) else if(e$kind=='related'){active(v);selected(character())}})
 observeEvent(input$compare,{if(!input$compare && length(selected())>1) selected(tail(selected(),1))},ignoreInit=TRUE)
 observeEvent(input$reset,{selected(character());active(character());updateTextInput(session,'query',value='');updateSelectInput(session,'region',selected='All regions');updateRadioButtons(session,'arrangement',selected='geo');updateCheckboxInput(session,'compare',value=FALSE)})
 output$map<-renderUI({
   tile <- function(a, geographic=FALSE){
     g<-geo[geo$abbr==a,]; k<-g$category; on<-a %in% visible()
     bg<-if(on) unname(colors[k]) else '#E5E7EB'
     fg<-if(!on) '#64748B' else if(bg %in% c('#3478D4','#153B91')) '#FFFFFF' else '#172F50'
     preview<-paste(p$summary[p$abbr==a],collapse=' ')
     if(nchar(preview)>220) preview<-paste0(substr(preview,1,217),'...')
     tags$button(type='button',class=paste('tile',if(a %in% selected()) 'selected' else ''),
       style=paste0(if(geographic) sprintf('grid-column:%d;grid-row:%d;',g$x,g$y) else '', 'background:',bg,';color:',fg),
       `data-atlas`='state',`data-value`=a,`data-category`=k,`data-name`=g$state,`data-summary`=preview,
       `aria-pressed`=tolower(as.character(a %in% selected())),`aria-label`=paste(g$state,k),a)
   }
   if(input$arrangement=='geo') return(div(class='tilegrid',role='group',`aria-label`='State policy tile map',lapply(geo$abbr,tile,geographic=TRUE)))
   ids<-visible(); den<-length(ids)
   tagList(lapply(legend_cats,function(k){
     g<-geo[geo$category==k & geo$abbr %in% ids,]; if(!nrow(g)) return(NULL)
     div(class='policy-group',tags$h3(style=paste0('border-bottom:2px solid ',colors[k]),k,' — ',sprintf('%d (%.1f%%)',nrow(g),100*nrow(g)/den)),div(class='group-tiles',lapply(g$abbr[order(g$state)],tile)))
   }),if(!den) div(class='muted','No jurisdictions match the current filters.'))
 })
 output$legend<-renderUI(div(class='legend',lapply(legend_cats,function(k){n<-sum(geo$category==k & geo$abbr %in% matching());den<-length(matching());tags$button(type='button',class=if(k %in% active()) 'active' else '',`data-atlas`='legend',`data-value`=k,`aria-pressed`=tolower(as.character(k %in% active())),tags$span(class='swatch',style=paste0('background:',colors[k])),k,tags$br(),tags$strong(sprintf('%d · %.1f%%',n,if(den)100*n/den else 0)))})))
 output$count<-renderText(sprintf('%d of %d jurisdictions match · %d selected',length(visible()),nrow(geo),length(selected())))
 output$details<-renderUI({if(!length(selected()))return(NULL);div(class='details',tags$div(class='muted','Selected jurisdictions'),lapply(selected(),function(a){g<-geo[geo$abbr==a,];d<-p[p$abbr==a,];div(class='record',tags$button(type='button',class='btn btn-default btn-xs',style='float:right',`data-atlas`='remove',`data-value`=a,'Remove'),h2(g$state),if(!a %in% visible())div(class='muted','Outside current filters'),if(!nrow(d))tags$p('No source record available.') else lapply(seq_len(nrow(d)),function(i)tagList(tags$strong(d$category[i]),tags$p(d$summary[i]))),tags$button(type='button',class='btn btn-default btn-xs',`data-atlas`='related',`data-value`=g$category,'Highlight related jurisdictions'))}))})
 export_data<-reactive({ids<-if(length(selected()))selected() else visible();raw[p$abbr %in% ids,,drop=FALSE]})
 output$csv<-downloadHandler(filename=function()paste0('prenatal-policy-',Sys.Date(),'.csv'),content=function(file)write.csv(export_data(),file,row.names=FALSE))
 observeEvent(input$table,{showModal(modalDialog(title='Policy records',tableOutput('records'),size='l',easyClose=TRUE))});output$records<-renderTable(export_data()[,required,drop=FALSE],striped=TRUE)
 observeEvent(input$info,{showModal(modalDialog(title='About this visualization',tags$p('Each tile represents one state or DC. Click a tile to read original source summaries. Enable comparison to select multiple states. Click legend entries to filter. Counts use the current search and region as denominator.'),tags$p('Colors are provisional classifications based on source wording. Unrecognized categories remain neutral. The dataset contains referral policies only, not a complete legal inventory. No legal advice or inferred citations are provided.'),easyClose=TRUE))})
}
shinyApp(ui,server)
