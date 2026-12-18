library(tidyverse)
library(dplyr)
library(stringr)
library(lubridate)

###Combine all datasets
viva_df <- read.csv("viva_centering_posts.csv")
zwangerschapspagina_df <- read.csv("zwangerschapspagina_centering_posts.csv")
twofourbaby_df <- read.csv("24baby_centering_posts.csv")
babybytes_df <- read.csv("babybytes_centering_posts.csv")
all_dfs_unclean <- list_dfs_B |> list_rbind()

###Remove duplicates in viva dataset
viva_df <- viva_df[, -4]
viva_df <- unique(viva_df)  

###Setting date as month year in all datasets
Sys.setlocale("LC_TIME", "nl_NL")
viva_df$date <- as.POSIXct(viva_df$timestamp, format = "%A %d %B %Y om %H:%M") 
viva_df$date <-format(viva_df$date, "%m-%Y")

zwangerschapspagina_df <- zwangerschapspagina_df %>%
  mutate(
    timestamp = timestamp %>%
      str_replace_all("\\bmrt\\b", "mar") %>%
      str_replace_all("\\bmei\\b", "may") %>%
      str_replace_all("\\bokt\\b", "oct"),
    timestamp_full = dmy_hm(timestamp), 
    date = format(timestamp_full, "%m-%Y")
  )

babybytes_df$date <- as.POSIXct(babybytes_df$timestamp, format = "%d/%m/%Y")
babybytes_df$date <- format(babybytes_df$date, "%m-%Y")

twofourbaby_df$date <- as.POSIXct(twofourbaby_df$timestamp, format = "%Y-%m-%d %H:%M:%S")
twofourbaby_df$date <- format(twofourbaby_df$date, "%m-%Y")


###Option A: Remove posts that do not contain centering, because trying to find the posts that do not contain centering, but are relevant is very difficult
viva_df_A <- filter(viva_df, grepl("centering", text))
zwangerschapspagina_df_A <- filter(zwangerschapspagina_df, grepl("centering", text))
twofourbaby_df_A <- filter(twofourbaby_df, grepl("centering", text))

list_dfs <- list(viva_df_A, zwangerschapspagina_df_A, twofourbaby_df_A, babybytes_df)
full_df_A <- list_dfs |>
  map(~ select(.x, "date", "text")) |>
  list_rbind()

 
###Option B: Leave all posts in the dataset, but this also means that useless posts stay in the dataset
list_dfs_B <- list(viva_df, zwangerschapspagina_df, twofourbaby_df, babybytes_df)
full_df_B <- list_dfs_B |>
  map(~ select(.x, "date", "text")) |>
  list_rbind()


###Ensuring anonimity of the users using udpipe
###remove all @handles and possible usernames in the text
full_df_A_anon <- full_df_A %>%
  mutate(
    text_processed = text %>%
      str_replace_all("@\\s*\\w+", "[xxx]") |>
      str_replace_all("\\b[A-Za-z0-9_]*[0-9_][A-Za-z0-9_]*\\b", "[xxx]") %>%
      str_squish()
  )

full_df_B_anon <- full_df_B %>%
  mutate(
    text_processed = text %>%
      str_replace_all("@\\s*\\w+", "[xxx]") |>
      str_replace_all("\\b[A-Za-z0-9_]*[0-9_][A-Za-z0-9_]*\\b", "[xxx]") %>%
      str_squish()
  )

###Usernames are still named in the text, so creating a dictionary with all usernames from the username column may help

all_authors <- unique(all_dfs_unclean$username)
author_pattern <- all_authors[order(nchar(all_authors), decreasing = TRUE)] %>%
  paste(collapse = "|") %>%
  paste0("\\b(", ., ")\\b")

full_df_A_anon <- full_df_A_anon %>%
  mutate(
    clean_text = text_processed %>%
      str_replace_all(regex(author_pattern, ignore_case = TRUE), "[xxx]") %>%
      str_squish()
  )

full_df_B_anon <- full_df_B_anon %>%
  mutate(
    clean_text = text_processed %>%
      str_replace_all(regex(author_pattern, ignore_case = TRUE), "[xxx]") %>%
      str_squish()
  )
### Assign random ID
full_df_A_anon$id <- sample(nrow(full_df_A_anon))
full_df_B_anon$id <- sample(nrow(full_df_B_anon))
###Analysis of the data
library(tidyllm)

### Make an API key on Nebula (linksonder op user klikken -> settins -> account -> API keys)
Sys.setenv(NEBULA_API_KEY= "sk-bc7e07a37a9e467ba51ccf8d9cc38d95")

### Choose a model Nebula supports
model = "FAST.gemma3:12b"

### Create a prompt template for the LLM and define the output format for the LLM
PROMPT_TEMPLATE = ("You are a researcher who is studying the implementation process of a new healthcare model by analysing online posts. 
                   For each post we want to know whether it says something about the centering pregnancy care model. Focus only on this part of the post. 
                   When it does, we want to know whether it describes a barrier or a facilitator of the centering pregnancy model. If it does not describe a facilitator or barrier it can be categorized as neither. 
                   A barrier is a factor that hinders a successful implementation of centering pregnancy, such as problems with facilitating a location or a lack of financial support, 
                   and a facilitator is a factor that helps the succesful implementation of centering pregnancy, such as experiencing social support from other participants and reduced stress levels among participants. 
                   We also want to know in which domain of the Consolidated Framework for Implementation Research (CFIR) the barrier/facilitator fits. 
                   The domains of this framework are 1. The inner setting, 2. The outer setting, 3. The individual, 4. The innovation, and 5. The implementation process. If it is not a facilitator or barrier, write not applicable. The following website contains a description for each domain, use this website as a guide: https://cfirguide.org/constructs
                   Lastly, we want to know in maximum 10 words what the barrier or facilitator is. If it is not a facilitator or barrier write not applicable.
                   See example below for the correct categorisation of the posts.
                   {example}
                   Below is the text of a post. Read the text carefully.
                   {text}
                   Does the text contain a facilitator or barrier of the centering pregnancy care model? Highlight the part of the post that concerns centering pregnancy. In which domain of the Consolidated Framework for Implementation Research (CFIR) does it fit? Describe the barrier or facilitator in three words.")
output_format = tidyllm_schema(post=field_object(
  mentions_centering_pregnancy=field_fct(.levels=c("yes", "no")),
  facilitator_or_barrier=field_fct(.levels=c("facilitator", "barrier", "neither")),
  CFIR_domain=field_fct(.levels=c("Inner setting", " Outer setting", "Individual", "Innovation", "Implementation process", "Not applicable")),
  facilitator_or_barrier_description=field_chr(),
  highlight_CP=field_chr()
))
###Example
text = "Hallo forum, Ik had vanochtend de eerste afspraak bij de verloskundige en ze heeft me informatie gegeven over Centering Pregnancy. Het lijkt me wel interessant maar ik kan online geen persoonlijke ervaringen vinden. Wie heeft ervaring met Centering Pregnancy? En wat vind je ervan?"
example = "ID	Tekst	Mentions centering pregnancy	facilitator or barrier	CFIR domain	facilitator or barrier description	highlight cp
698	Ik heb het ook gedaan! Ik was zwanger van de eerste, maar in ons groepje zaten ook vrouwen die zwanger waren van hun tweede/derde kindje. Ik vind het heel fijn om hun ervaringen te horen. Ik heb er veel van geleerd en zou er, mocht ik nog een keer zwanger raken, zeker weer aansluiten!	yes	facilitator	innovation	learning lots and sharing experiences	Ik heb het ook gedaan! Ik was zwanger van de eerste, maar in ons groepje zaten ook vrouwen die zwanger waren van hun tweede/derde kindje. Ik vind het heel fijn om hun ervaringen te horen. Ik heb er veel van geleerd en zou er, mocht ik nog een keer zwanger raken, zeker weer aansluiten!
404	Moest eerst even Googlenen wat nou weer 'centering pregnancy' is. Ik weet niet of ik daarvoor zou kiezen. Waarom moet ik medische gegevens (mijn bloeddruk bijvoorbeeld) met een groep delen? Ik vind dat nogal wat. Als jou dat helemaal geweldig lijkt, kies daar dan vooral voor. Lijkt jou dat niets, kies dan voor de kleinere praktijk. Bedenk wel dat een zwangerschap zich niet laat plannen. Je kan ook zomaar medisch worden en dan weet je ook niet wie je aan je bed hebt staan en weet je, dat maakt dan echt niets uit.	yes	barrier	innovation	disliking sharing medical data with whole group	Moest eerst even Googlenen wat nou weer 'centering pregnancy' is. Ik weet niet of ik daarvoor zou kiezen. Waarom moet ik medische gegevens (mijn bloeddruk bijvoorbeeld) met een groep delen? Ik vind dat nogal wat. Als jou dat helemaal geweldig lijkt, kies daar dan vooral voor.
256	Ik ben met [xxx] weken naar de andere kant van het land verhuisd en vond het heel erg jammer dat ik niet kon deelnemen aan centring. Leek me een hele leuke manier om vriendinnen aan over te houden en dingen te kunnen bespreken die je niet bij andere kwijt kan	yes	barrier	outer setting	moving places during pregnancy hindered access to CP	Ik ben met [xxx] weken naar de andere kant van het land verhuisd en vond het heel erg jammer dat ik niet kon deelnemen aan centring.
343	Ik had dit ook en werk in de zorg. Ik heb netjes vrij hiervoor gekregen en vond het het zeker wel waard	yes	facilitator	inner setting	got time off work to participate in CP	Ik had dit ook en werk in de zorg. Ik heb netjes vrij hiervoor gekregen en vond het het zeker wel waard
361	Snoepjes zei: ↑ [xxx] ik zie dat je zwanger bent, wellicht is een zwangerschapsclubje/cursus iets voor je? Yoga of zwemmen ofzo? Dan kan je er even uit bijvoorbeeld op een avond en kan je contacten opdoen Klik om te vergroten... Goeie! Centering Pregnancy kan dan ook leuk zijn om aan mee te doen.	yes	facilitator	innovation	Centering pregnancy is fun	 Centering Pregnancy kan dan ook leuk zijn om aan mee te doen."
prompt = str_glue(PROMPT_TEMPLATE)
cat(prompt)

llm_message(prompt) |>
  chat_completions_chat(
    .api_url = "https://nebula.cs.vu.nl/api/",
    .api_key_env_var = "NEBULA_API_KEY",
    .api_path = "api/chat/completions",
    .model = model
  , .json_schema = output_format) |>
  get_reply_data() |>
  pluck("post") |>
  as_tibble()

### Creating a function to call Nebula and analyse the posts
classify_post <- function(id, date, text) {
  str_glue(PROMPT_TEMPLATE) |>
    llm_message() |>
    chat_completions_chat(
      .api_url = "https://nebula.cs.vu.nl/api/",
      .api_key_env_var = "NEBULA_API_KEY",
      .api_path = "api/chat/completions",
      .model = model
      , .json_schema = output_format) |>
    get_reply_data() |>
    pluck("post") |>
    as_tibble() |>
    add_column(id=id) |>
    add_column(date=date) |>
    add_column(text=text)
}
### Set seed to reduce randomness
set.seed(42)

### Test sample of the dataset
result_test <- full_df_B_anon |>
  slice_sample(n=5) |>
  head(n=5) |>
  select(id, date, text=clean_text) |>
  pmap(classify_post, .progress=TRUE) |>
  list_rbind()

### Analyse full dataset
result_A <- full_df_A_anon |>
  select(id, text=clean_text) |>
  pmap(classify_post, .progress=TRUE) |>
  list_rbind()
  
  
write.csv(
    result_A,
    "analysis_LLM_online_CP_vers1.csv",
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )

###Seeing if it works with the long dataset too
result_B <- full_df_B_anon |>
  select(id, text=clean_text) |>
  pmap(classify_post, .progress=TRUE) |>
  list_rbind()


write.csv(
  result_B,
  "analysis_LLM_online_CP_vers2.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

###Add dates to both datasets
library(readr)
result1 <- read_delim("analysis_LLM_online_CP_vers1.csv", delim = ";", locale = locale(encoding = "UTF-8"))
head(result1)
result1_1 <- cbind(result1, date = full_df_A_anon$date)
result2 <- read_delim("analysis_LLM_online_CP_vers2.csv", delim = ";", locale = locale(encoding = "UTF-8"))
result2_2 <- subset(result2, !is.na(facilitator_or_barrier_description))
result2_2 <- cbind(result2_2, date = full_df_B_anon$date)

####Choosing a different model for comparison
model = "FAST.gpt-oss:120b"

### Create a prompt template for the LLM and define the output format for the LLM
PROMPT_TEMPLATE = ("You are a researcher who is studying the implementation process of a new healthcare model, Centering Pregnancy (CP), by analysing online posts. 
                   For each post we want to know whether it says something about the centering pregnancy (CP) care model. Focus only on this part of the post. 
                   When it does, we want to know whether it describes a barrier or a facilitator of CP. If it does not describe a facilitator or barrier it can be categorized as neither. 
                   A barrier is a factor that hinders a successful implementation of CP, such as problems with facilitating a location or a lack of financial support, 
                   and a facilitator is a factor that helps the succesful implementation of CP, such as experiencing social support from other participants and reduced stress levels among participants. 
                   Then, we want to know in maximum 10 words what the barrier or facilitator is. If it is not a facilitator or barrier write not applicable.
                   Lastly, we want to know in which of the following categories the barrier/facilitator falls: 1. Communication about CP 2. Logistical factors 3. Outcomes of CP 4. Enrollment of CP 5. Personal preferences pregnant person regarding CP 6. Personal preferences midwife regarding CP 7. Experiences of/with CP, or if it's none of the categories 8. Not applicable
                   See example below for the correct categorisation of the posts.
                   {example}
                   Below is the text of a post. Read the text carefully.
                   {text}
                   Does the text contain a facilitator or barrier of the centering pregnancy care model? Highlight the part of the post that concerns centering pregnancy. Describe the barrier or facilitator in at most ten words.")
output_format = tidyllm_schema(post=field_object(
  mentions_centering_pregnancy=field_fct(.levels=c("yes", "no")),
  facilitator_or_barrier=field_fct(.levels=c("facilitator", "barrier", "neither")),
  facilitator_or_barrier_description=field_chr(),
  Category=field_fct(.levels=c("Communication", "Logistical factors", "Outcomes", "Enrollment", "Personal preferences pregnant person", "Personal preferences midwife", "Experiences", "Not applicable")),
  highlight_CP=field_chr()
))
###Example
text = "Hallo forum, Ik had vanochtend de eerste afspraak bij de verloskundige en ze heeft me informatie gegeven over Centering Pregnancy. Het lijkt me wel interessant maar ik kan online geen persoonlijke ervaringen vinden. Wie heeft ervaring met Centering Pregnancy? En wat vind je ervan?"
example = "id;	mentions_centering_pregnancy;	facilitator_or_barrier;	description_of_facilitator_or_barrier; categgory;	highlight_CP;
829;	yes;	facilitator;	enjoying centering pregnancy;	Experiences CP;  maar ik doe ook mee aan centering pregnancy (als de groep vol genoeg is) iemand van jullie die dat ook gaat doen? (Dat zijn groepsbijeenkomsten ipv individuele controles) bij m’n dochter ook gedaan, is erg leuk.;
717;	yes;	barrier;	lack of information; Communication CP;	Ben door vk uitgenodigd om deel te nemen aan centering pregnancy. Twijfel of ik hier aan mee wil doen.. Zijn er dames hier in de groep die hier ervaring mee hebben?;
438;	yes;	facilitator;	enjoying centering pregnancy;	Experiences CP; Ja ik heb met mijn vorige zwangerschap meegedaan aan CP. Is heel leuk, ik heb nu nog steeds contact met dat groepje. Ga deze zwangerschap ook weer meedoen! Ik vond het veel leuker dan alleen de reguliere controles, bij ons duren de CP bijeenkomsten ongeveer [xxx] uur per keer.; 
369;	yes;	neither;	not applicable;	Not applicable; Een vrouw uit mijn centering pregnancy groepje was [xxx] [xxx] weken (!) alweer zwanger, dat lijkt me wel heftig Ik ben ondertussen nog niet ongesteld geworden, morgen maar weer een testje er tegenaan gooien.;
138;	yes;	facilitator;	mindful of pregnancy;	Experiences CP; Ik zit in een centering pregnancy groep, een soort zwangerschapsgroep, en dat helpt ook wel om nog bewuster van de zwangerschap te genieten. Het zijn [xxx] bijeenkomsten en iedere bijeenkomst heeft een thema en krijg je een controle je waar naar het hartje wordt geluisterd en je bloeddruk wordt gemeten enzo. Die extra momentjes dat ik haar even hoor helpen ook Zijn er meer dames hier die naar zoiets gaan? Ik kreeg het aangeboden via de verloskundigenpraktijk.;
254;	yes;	facilitator;	happy to hear baby's heartbeart;	Experiences of CP; k was blij dat ik bij de centering pregnancy groep via de verloskundigenpraktijk ben aangesloten o.a. omdat ik dan bij iedere bijeenkomst de hartslag van de baby even te horen krijg. Het is niet hetzelfde als een echo met beelden, maar het stelde me altijd wel weer even gerust tussen de echo's door. Is zoiets mogelijk via jouw verloskundigenpraktijk?"
prompt = str_glue(PROMPT_TEMPLATE)
cat(prompt)

llm_message(prompt) |>
  chat_completions_chat(
    .api_url = "https://nebula.cs.vu.nl/api/",
    .api_key_env_var = "NEBULA_API_KEY",
    .api_path = "api/chat/completions",
    .model = model
    , .json_schema = output_format) |>
  get_reply_data() |>
  pluck("post") |>
  as_tibble()

### Creating a function to call Nebula and analyse the posts
classify_post <- function(id, date, text) {
  str_glue(PROMPT_TEMPLATE) |>
    llm_message() |>
    chat_completions_chat(
      .api_url = "https://nebula.cs.vu.nl/api/",
      .api_key_env_var = "NEBULA_API_KEY",
      .api_path = "api/chat/completions",
      .model = model
      , .json_schema = output_format) |>
    get_reply_data() |>
    pluck("post") |>
    as_tibble() |>
    add_column(id=id) |>
    add_column(dated=date) |>
    add_column(text=text)
}
### Set seed to reduce randomness
set.seed(42)

### Test sample of the dataset
result_test <- full_df_B_anon |>
  slice_sample(n=5) |>
  head(n=5) |>
  select(id,  date, text=clean_text) |>
  pmap(classify_post, .progress=TRUE) |>
  list_rbind()


### Analyse full dataset
result_A_2_2 <- full_df_A_anon |>
  select(id, date, text=clean_text) |>
  pmap(classify_post, .progress=TRUE) |>
  list_rbind()

### Create csv files of the results
write.csv(
  result_A_2_2,
  "analysis_LLM_online_CP_vers5.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

result_B_2_2 <- full_df_B_anon |>
  select(id, date, text=clean_text) |>
  pmap(classify_post, .progress=TRUE) |>
  list_rbind()


write.csv(
  result_B_2_2,
  "analysis_LLM_online_CP_vers6.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
