# =============================================================================
# The Underutilized Double Steal in MLB -- reproduction script
# Eli Carico, Vibhav Rao, Jake Riehle; advisor Jason A. Osborne (NC State).
#
# Run from the repository root.  Inputs:
#   data/raw/    data2016.RData ... data2024.RData  (Retrosheet play-by-play)
#                Player_Sprint_Speed.csv            (player_id, sprint_speed)
#                Player_ID_Conversion.csv           (key_mlbam, key_retro)
#   data/final/  alldata.pi.Rda                     (used only for row order, sec. 11)
# If the two CSVs are missing they are rebuilt with baseballr (needs internet).
#
# Plots and tables appear in the viewer / console.  To save a figure, uncomment
# the ggsave() / png() lines next to it.
# =============================================================================

# ---- 0. Setup ---------------------------------------------------------------
raw_dir   <- "data/raw"
final_dir <- "data/final"
# out_dir <- "results/figures"; dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# install.packages(c("tidyverse","emmeans","rpart","rpart.plot","xtable","baseballr"))
library(tidyverse)
library(emmeans)
library(rpart)
library(rpart.plot)
library(xtable)

# ---- 1. State / runs-rest-of-inning helper ----------------------------------
addstatevar <- function(df) {
  df %>%
    mutate(RUNS = AWAY_SCORE_CT + HOME_SCORE_CT,
           HALF.INNING = paste(GAME_ID, INN_CT, BAT_HOME_ID),
           RUNS.SCORED = (BAT_DEST_ID > 3) + (RUN1_DEST_ID > 3) +
             (RUN2_DEST_ID > 3) + (RUN3_DEST_ID > 3)) -> df
  df %>%
    group_by(HALF.INNING) %>%
    summarize(Outs.Inning = sum(EVENT_OUTS_CT),
              Runs.Inning = sum(RUNS.SCORED),
              Runs.Start  = first(RUNS),
              MAX.RUNS    = Runs.Inning + Runs.Start) -> half_innings
  df %>% inner_join(half_innings, by = "HALF.INNING") %>%
    mutate(RUNS.ROI = MAX.RUNS - RUNS) -> df
  df %>%
    mutate(BASES = paste(ifelse(BASE1_RUN_ID > '', 1, 0),
                         ifelse(BASE2_RUN_ID > '', 1, 0),
                         ifelse(BASE3_RUN_ID > '', 1, 0), sep = ""),
           STATE = paste(BASES, OUTS_CT)) -> df
  df %>%
    mutate(NRUNNER1 = as.numeric(RUN1_DEST_ID == 1 | BAT_DEST_ID == 1),
           NRUNNER2 = as.numeric(RUN1_DEST_ID == 2 | RUN2_DEST_ID == 2 |
                                   BAT_DEST_ID == 2),
           NRUNNER3 = as.numeric(RUN1_DEST_ID == 3 | RUN2_DEST_ID == 3 |
                                   RUN3_DEST_ID == 3 | BAT_DEST_ID == 3),
           NOUTS = OUTS_CT + EVENT_OUTS_CT,
           NEW.BASES = paste(NRUNNER1, NRUNNER2, NRUNNER3, sep = ""),
           NEW.STATE = paste(NEW.BASES, NOUTS)) -> df
  df %>% filter(STATE != NEW.STATE | (RUNS.SCORED > 0)) -> df
  df
}

# ---- 2. Load raw Retrosheet data 2016-2024 ----------------------------------
yrs <- 2016:2024
alldata <- map_dfr(yrs, function(y) {
  e <- new.env()
  load(file.path(raw_dir, paste0("data", y, ".RData")), envir = e)
  get(paste0("data", y), envir = e)
})
alldata <- addstatevar(alldata)

# ---- 3. Runners on 1st and 2nd (state "110 x") + double-steal variables -----
alldata.110 <- alldata %>%
  filter(substr(STATE, 1, 3) == "110") %>%
  mutate(
    season = substr(GAME_ID, 4, 7),
    bscount = paste(BALLS_CT, STRIKES_CT, sep = "-"),
    c_edge = case_when(bscount %in% c("2-0", "3-0", "3-1")        ~ "batter_edge",
                       bscount %in% c("0-1", "0-2", "1-2", "2-2") ~ "pitcher_edge",
                       TRUE                                       ~ "neither_edge"),
    early = (BALLS_CT + STRIKES_CT) < 2,            # counts 0-0, 0-1, 1-0
    # stolen bases attempted on the PA: 0, 1 or 2
    sbsa = 1 * ((RUN1_SB_FL == TRUE) | (RUN1_CS_FL == TRUE)) +
      1 * ((RUN2_SB_FL == TRUE) | (RUN2_CS_FL == TRUE)) +
      1 * ((RUN3_SB_FL == TRUE) | (RUN3_CS_FL == TRUE)),
    # runners in motion: Retrosheet ">" is the second-to-last pitch character
    inmotion = str_sub(PITCH_SEQ_TX, -2, -2) == ">",
    # (ii) pickoff attempt by the pitcher on 2nd (throw by fielder 1), R1 moves
    dspickedoff = (RUN2_PK_FL == TRUE) & (RUN1_DEST_ID != 1) &
      str_detect(EVENT_TX, "^PO(CS)?[0-9]\\(E?1"),
    # (i)+(iii) double steal as scored, or runners in motion w/o a lone SB/CS
    dsim = (sbsa == 2) | (inmotion & sbsa != 1),
    # (iv) lone SB/CS attempt, in motion, but the runner on 1st moved
    #      (advance on the throw, where the scorer does not award SB2)
    dsadv = (sbsa == 1) & inmotion & (RUN1_DEST_ID != 1),
    ds = (sbsa == 2) | dspickedoff | dsim | dsadv,
    # covariates used in the models
    RUN_DIFF = ifelse(BAT_HOME_ID == 1, HOME_SCORE_CT - AWAY_SCORE_CT,
                      AWAY_SCORE_CT - HOME_SCORE_CT),
    late  = INN_CT >= 7,
    close = abs(RUN_DIFF) <= 1,
    bedge = c_edge == "batter_edge",
    outs1 = OUTS_CT == 1,
    outs2 = OUTS_CT == 2,
    season3 = factor(case_when(as.numeric(season) < 2018  ~ "2016-17",
                               as.numeric(season) <= 2022 ~ "2018-22",
                               TRUE                       ~ "2023-24")),
    bteam = ifelse(BAT_HOME_ID == 1, substr(GAME_ID, 1, 3), AWAY_TEAM_ID)
  ) %>%
  # With 2 outs and a full count the runners always go on the pitch, so these
  # are not real double-steal decisions.
  filter(!(bscount == "3-2" & OUTS_CT == 2))

# ---- 4. Baserunner sprint speed (Statcast) merged by player id --------------
sp_file <- file.path(raw_dir, "Player_Sprint_Speed.csv")
id_file <- file.path(raw_dir, "Player_ID_Conversion.csv")

if (file.exists(sp_file)) {
  sprint_speed_avg <- read_csv(sp_file, show_col_types = FALSE)
} else {
  library(baseballr)
  sprint_speed_avg <- map_dfr(yrs, ~ statcast_leaderboards(
    leaderboard = "sprint_speed", year = .x)) %>%
    select(player_id, sprint_speed) %>%
    group_by(player_id) %>% summarise(sprint_speed = mean(sprint_speed, na.rm = TRUE))
  write_csv(sprint_speed_avg, sp_file)
}
if (file.exists(id_file)) {
  id_conv <- read_csv(id_file, show_col_types = FALSE)
} else {
  library(baseballr)
  id_conv <- chadwick_player_lu() %>%
    filter(key_retro != "", !is.na(key_mlbam)) %>% select(key_mlbam, key_retro)
  write_csv(id_conv, id_file)
}
id_conv <- id_conv %>% distinct(key_retro, .keep_all = TRUE)   # one row per player

alldata.pi <- alldata.110 %>%
  left_join(id_conv, by = c("BASE1_RUN_ID" = "key_retro")) %>%
  rename(BASE1_RUN_MLBAMID = key_mlbam) %>%
  left_join(id_conv, by = c("BASE2_RUN_ID" = "key_retro")) %>%
  rename(BASE2_RUN_MLBAMID = key_mlbam) %>%
  left_join(sprint_speed_avg, by = c("BASE1_RUN_MLBAMID" = "player_id")) %>%
  rename(BASE1_RUN_SPEED = sprint_speed) %>%
  left_join(sprint_speed_avg, by = c("BASE2_RUN_MLBAMID" = "player_id")) %>%
  rename(BASE2_RUN_SPEED = sprint_speed) %>%
  filter(!is.na(BASE1_RUN_SPEED), !is.na(BASE2_RUN_SPEED))

# ---- 5. Restrict to the original runner set ---------------------------------
# The lookup CSVs were re-scraped after the original analysis and now contain a
# few more players (about 6 extra plate appearances, none of them double steals).
# Restricting to the original runner set gives exactly 99,919 rows.
# Set restrict_runners <- FALSE to keep every player.
restrict_runners <- TRUE
runner_ids <- strsplit(paste(
  "abrac001 abrej003 abrew002 ackld001 acunl001 acunr001 adamc001 adamj003 adaml001 adamm002",
  "adamr004 adamw002 adduj002 adelj001 adrie001 aguij001 ahmen001 akiys001 albeh001 albio001",
  "alcaa001 alcas002 alexb001 alfaj002 alfoa002 allea001 alleg002 allen002 almoa001 almoa002",
  "alonp001 alony001 altha001 altuj001 alu-j001 alvaa002 alvae001 alvaf001 alvan001 alvap001",
  "alvay001 amara001 amayj001 amaym001 andeb006 andet001 andir001 andre001 andrj001 andum001",
  "aokin001 aposs001 aquia001 aranj001 arauj001 arcif001 arcio001 arcio002 arenn001 ariag002",
  "arozr001 arral001 arroc001 arteh001 aschc001 astuw001 asuac001 austt001 avela001 avila001",
  "avilm001 aybae001 azocj001 badda001 badeh001 bae-j001 baezj001 bailp001 bakel001 baldb001",
  "bandj001 bannr001 barga001 barna001 barnb002 barnd001 barnt001 barrf001 barrj004 barrl001",
  "barrt004 bartj003 basal001 basao001 battm001 batyb001 bauej001 bautj002 bautr001 beatm001",
  "beckg001 beckj003 beckt001 beers001 bellc002 bellj005 belta001 beltb001 beltc001 bemba001",
  "benia002 bensw001 berej003 bernw001 berrs002 bertj001 bethc001 bettm001 bichb001 biggc002",
  "birdg001 bishb001 blacc001 blact003 blana001 blana002 bland001 blang001 blant002 blasj001",
  "bledj001 blisr001 bogax001 bohma001 bolts001 bonie001 bonij002 borbj001 bostc001 boted002",
  "boucs001 bourj002 bourm001 bourp001 bradb002 bradj001 branm003 branr002 braur002 brega001",
  "brenb002 brenw002 bricj001 bridj001 brigr001 brinl001 brits001 broot002 brosm001 brows003",
  "browt002 broxk001 brucj001 brugj001 brujv001 bryak001 burdp001 burgj001 burla001 burna003",
  "burnb002 burre001 buscm003 bussn001 buted001 butlb003 butll001 buxtb001 byrdm001 cabaj001",
  "cabbt001 cabra002 cabrm001 cabrm002 cabro002 cabrr001 cainl001 calhk001 calhw001 calio001",
  "calla002 camaj001 camed001 camij001 campe001 campg001 campl002 canaa001 candj002 canhm001",
  "canor001 canzd001 capec001 caprv001 carav001 cards001 carld002 carpk001 carpm002 carrc005",
  "carre001 cartc002 carte001 casac001 casat001 castd001 castd004 caste001 casth001 castj006",
  "castn001 castr006 casts001 castw002 castw003 cavej001 ceccg002 cecid001 celeg001 centj001",
  "cervf001 cespy001 chany001 chapa002 chapm001 chavm001 chirr001 chisj001 chisl001 choij001",
  "choos001 chouj001 ciufn001 clasj001 cleme002 clemk001 clevs001 coatj001 coghc001 colac001",
  "colao001 coled002 collt002 collz001 coloc002 confm001 congh001 conig001 contm001 contw001",
  "contw002 coopg002 corda001 cordf003 cordr001 corrc001 courr001 cowak001 cowsc001 cozaz001",
  "cozed001 craiw001 crawb001 crawc002 crawj002 crewd001 crisc001 cronc002 cronj001 cronk001",
  "crowp001 cruzn002 cruzo001 cuevn001 culbc001 cunnt001 cuthc001 dahld001 dalbb001 darnc001",
  "darnt001 davic003 davih001 davii001 davij006 davij007 davij008 davik003 davim005 davir003",
  "davit004 dazay001 deana001 deaza001 deckj001 dejei002 dejop001 delab001 delae003 delaj004",
  "delca001 delmn001 delol003 deloz001 delub001 deluj001 demet001 dendm001 descd001 deshd002",
  "desmi001 devej001 dever001 dezez001 diaza003 diaze005 diazi001 diazj008 diazl001 diazy001",
  "diazy004 dicka001 dickc002 dietd001 difow001 dingd001 dinin001 dixob001 domij003 donaj001",
  "donob001 downj001 doylb001 dozib001 dozih001 drews001 drurb001 dubom001 dudal001 duffm002",
  "duggs001 dunnb001 dunno001 durae002 duraj001 duvaa001 dysoj001 eatoa002 eaton001 edmat001",
  "edwax001 eibnb001 ellia001 ellid002 ellsj001 elmoj001 encac001 encae001 encaj002 engea001",
  "ervip001 escoa003 escoe001 escoy001 espid001 espis001 estrt001 ethia001 evanp001 fairs001",
  "fargj001 farmk001 featt001 fedet001 fermf002 fermj001 fernj004 fielj003 fielp001 figuc001",
  "fishd001 fitzt001 flahr001 fletd002 fletd003 flore001 florp001 florr003 florw001 flowt001",
  "fontn001 fordm002 forsl001 fortn001 foscj001 fowld001 fowld002 fox-l001 fralj001 franj004",
  "franm004 frann001 frant002 franw002 fraza001 frazc001 frazt001 freed001 freef001 freem002",
  "freet001 freid001 frels001 friet001 fry-d001 fryee001 fuenj001 fuenr001 gallc001 galli001",
  "gallj002 galvf001 gameb001 garca003 garca004 garca005 garca006 garcd004 garcg002 garcj007",
  "garcl004 garcl006 garcm003 garcr005 garcw001 gardb001 garlk001 garnd001 garrs003 garvm001",
  "gatte001 geloz001 genns001 gentc001 gerbm001 giavj001 gillc001 gillc002 gimea001 gimec001",
  "gittc001 godoj001 goedt001 goinr001 goldp001 gomec002 gomem002 gomey001 gonza003 gonzc001",
  "gonze004 gonzl005 gonzm002 gonzn001 gonzo001 gonzr003 goodb001 goodh001 goodn002 gorda001",
  "gordd002 gordn001 goret001 gormn001 gosea001 goset001 gossp001 granc001 grany001 granz001",
  "gratj001 greeg002 greer003 greez001 gregd001 greig001 gricr001 grist001 grisv001 grosj001",
  "grosr001 guerg001 guerj004 guerv002 guill001 gurrl001 gurry001 guthd001 gutif001 gutik001",
  "guyeb001 guzmr001 gyorj001 haase001 hagej001 haggs001 halld003 hamib001 hamic001 hamid002",
  "hampg001 hanim001 hanir001 hannj002 hansa001 happi001 hardj003 harpb003 harrb002 harrj002",
  "harrm003 harrm004 hasea001 hayek001 haysa001 hazej001 headc001 healr001 heatn002 hecha001",
  "hedga001 heimj001 heins001 heint001 heisc001 hendg002 henrp001 hensd002 hereg002 hermm001",
  "hernc005 hernd006 herne001 herne003 herng001 hernm003 hernt002 herny002 herny003 herrc001",
  "herrd002 herri001 herrj003 herro001 herrr002 heywj001 hicka001 hickj001 higak001 higgp001",
  "hilla001 hilld002 hills005 hindr001 hiurk001 hoern001 holab001 hollj003 hollm001 holtb002",
  "holtt001 hoodd001 hopkt001 horws001 hoskr001 hosme001 howar001 hoyij001 hudsj002 huffc001",
  "huffs001 hummc001 hundn001 huntc001 hurtj001 hwanj001 iannc001 ibana001 iglej001 incie001",
  "indij001 infao001 iribh001 isbek001 jacka001 jacka002 janip001 jankt001 jansd001 jasoj001",
  "jay-j001 jeffr002 jennd002 jimee001 jimel003 joe-c001 johnb005 johnc003 johnd006 johnk003",
  "johnm006 johns002 jonea003 jonej006 jonej007 jonen002 joner005 jonet005 josec001 josec002",
  "joset001 joycm001 judga001 julie001 julkc001 jungj001 jungj002 kalir001 kangj001 katog001",
  "kavan001 kawam001 keird001 keitc001 kelej001 kellc002 kelld001 kellt001 kempm001 kempt001",
  "kendh001 kennb002 keplm001 kessg001 kiebc001 kiebs001 kierk001 kim-h001 kim-h002 kinei001",
  "kings001 kinsi001 kipnj001 kiria001 kirka001 kivlp001 kjerh001 knapa001 kniza001 kolom001",
  "kozmp001 kramk001 krate001 kreir001 kwans001 ladet001 lagaj001 lakej001 lamar001 lambj001",
  "langs001 langw001 larnt001 lastt001 laurr001 lavab001 lavar001 lawlj001 lawrb002 leblc001",
  "lee-b001 lee-b002 lee-d004 lee-j001 lee-k002 lemad001 leonp001 leons001 lestj002 lewik001",
  "lewir003 leybd001 lin-t001 linda001 lindf001 lipca001 lipst001 lirir001 lobaj001 locat001",
  "lockt001 loftn001 lonej001 longe001 longs001 lopea005 lopej005 lopej008 lopen001 lopeo001",
  "loper002 lopet001 lorem002 lougd001 loweb001 lowej002 lowen001 lowrj001 lucim001 lucrj001",
  "lugod001 luken001 luplj001 lux-g001 machd001 machm001 machv001 mackd001 madrb002 madrn001",
  "mahtm001 maill001 maldm001 mallj001 manct001 manzk001 marcr001 marct001 margm001 marij002",
  "markn001 marlc001 marmj001 marrc001 marrd001 marsb002 marta007 marta008 martj006 martj007",
  "martj008 martj009 martj012 martk001 martl004 martm003 martn003 martn004 martr004 martr006",
  "marts002 martv001 massm001 mastd002 mastm001 matej003 mathj001 mathm002 mathw001 matij001",
  "matol002 maton001 mauej001 maurr002 maxwb001 may-j001 maybc001 mayfj001 mayoc001 mazan001",
  "mazep001 mcbrm002 mcbrr001 mccab002 mccaj001 mccaj003 mccak004 mccoc001 mccom002 mccrg001",
  "mccua001 mcgec001 mcgur002 mcker001 mckib001 mckiz001 mclam001 mcmar001 mcnej002 meada001",
  "meadc001 meadp001 meckw001 mejia002 mejie001 mejif001 mejis001 melem001 mendd002 menej001",
  "mercj002 merco003 mercy001 merrj002 merrw001 mervm001 mesod001 meyej002 middw001 millb002",
  "milld003 millo002 miraj002 mitcc002 mitcg001 moliy001 monaa001 moncc001 moncy001 mondr003",
  "monim001 montc002 monte001 montm001 moora001 moord002 moort002 morac001 morak001 morec001",
  "moreg001 morem001 mornj001 morom001 morrl001 morsm001 mossb001 mottt001 mounr001 mousm001",
  "moyas001 mullc002 muncm001 munoy001 murpd006 murpj001 murps001 murpt002 myerd001 myerw001",
  "napom001 naqut001 narvo001 navad001 navad002 navae001 naylb001 naylj001 negrk001 netoz001",
  "neuss001 nevit001 newmk001 ngoeg001 nichb001 nidot001 nieuk001 nimmb001 nodar001 noelj001",
  "nogoj001 nolaa002 nollj001 noonn001 nootl001 norbc001 norrd001 nottj001 nuned001 nunee002",
  "nunen001 nuner001 obrip002 odomj001 odorr001 ograb001 ohear001 ohopl001 ohtas001 olive001",
  "olivh001 olivj003 olsom001 omals001 ona-j001 oneit001 orf-n001 orlap001 ornej001 orter001",
  "ortid001 ortij005 osunj001 outmj002 owinc001 ozunm001 pachc001 pachj001 padlk001 pagaa001",
  "pagea001 pagep001 palaj001 palaj002 palar002 palkd001 panij002 papim001 parei001 parej002",
  "parik002 parkb002 parkh001 parkj002 parrg001 pasqv001 pattj005 paulb001 paulg001 paytm001",
  "pears001 pedej001 pedrd001 pegul001 penab002 penaf001 penaj004 penar002 pench001 pennc001",
  "perad001 peraj001 peraj003 perao002 perdg001 perec003 perec005 peree005 pereh001 perej004",
  "perem005 perer003 peres002 perew002 perkb002 perkc001 peted002 peted004 petej002 petes002",
  "petig001 phamt001 phegj001 philb001 philb002 piera001 pillk001 pinam001 pindc001 pintr003",
  "pirej001 piscs001 plawk001 plout001 polag001 polaj001 polla001 portl001 poseb001 poweb002",
  "pozoy001 pradm001 pratn001 presa001 procf001 profj001 puelc001 puigy001 pujoa001 querj001",
  "quinr003 quire001 rabur001 rafac001 ralec001 ralel001 ramia003 ramih003 ramih004 ramij003",
  "ramob001 ramoh001 ramoh002 ramow001 rasmc001 raver001 realj001 recka001 reddj001 reeda002",
  "reedm001 refsr001 reimn001 reinj001 reksz001 remiz001 renda001 rendt001 renfh001 rengl001",
  "reveb001 reyef001 reyej001 reyep001 reyev001 reynb001 reynm001 reynm003 riceb001 rickj001",
  "riddj001 rilea001 riose001 rivaa001 rival002 rivaw001 rivee001 river003 rives002 rivet001",
  "rivey001 rizza001 robed003 robed004 robel002 robic001 robic003 robid003 robis001 roblv001",
  "roccb001 rodgb002 rodra001 rodre006 rodrj007 rodrj009 rodrr009 rodrs002 rogej002 rogej004",
  "rojaj001 rojaj002 rojaj003 rojam002 rollj001 romes001 romia001 romia002 romod001 rondj002",
  "rookb001 rortb001 rosaa001 rosaa002 rosaa003 rosae001 rosae002 rossd001 rua-r001 ruf-d001",
  "ruggj001 ruizc001 ruize001 ruizk001 ruizr002 ruppc001 russa002 ruthb001 rutlj001 rutsa001",
  "sabob001 saggt001 salac001 salat001 saltj001 sanca007 sanca009 sancc001 sancg002 sanch002",
  "sancj003 sandj002 sandp001 sanoj001 sanom001 santa003 santc002 santd001 santd002 sardl001",
  "saunm001 schal001 schan001 sches001 schir001 schmc003 schnd001 schnd002 schoj001 schrm001",
  "schua002 schum002 schwf001 schwk001 scotv001 scrux001 seagc001 seagk001 seger001 seguj002",
  "selss001 semim001 senzn001 servb001 sevep001 shafr001 shawc001 shawt001 sheeg001 shena001",
  "shewb001 shorz001 shucj001 sianm001 sierm001 sierm002 simma001 singj001 sirij001 siscc001",
  "skolm001 slata001 smitc008 smitd007 smitd008 smitj007 smitk002 smitk003 smitm007 smitp002",
  "smits002 smitt002 smitw003 smoaj001 smolj002 snydb003 sodet001 sogae001 sogan001 solad001",
  "solan001 solay001 solej001 sosae001 sosal001 sotoe001 sotog001 sotoj001 sotol001 souzs001",
  "spanc001 spand001 sprig001 stalj001 stame001 stanm004 starb001 stasb001 stasm001 stees001",
  "stefm001 stept001 steva001 stevc001 stewc001 stewc002 stewd002 stokt001 stort001 stotb001",
  "stowk001 stram002 stubd001 stubg001 suare001 sucrj001 sullb001 susaa001 suwij001 suzui001",
  "suzuk001 suzus001 swand001 sweet001 swihb001 szczm001 taijt001 tapir001 tatif002 taucm001",
  "tavel001 taylb003 taylc001 taylm002 tayls003 taylt002 teixm001 tejar001 tejea001 telit001",
  "tellr001 tenaj001 teodb001 terrc001 thaim001 thame001 tholj001 thoma004 thomb003 thomc003",
  "thomd004 thoml002 thomt002 tilsc001 toccc001 toglm001 tolea001 tom-k001 tomay001 tomlk001",
  "torks001 toroa001 torrg001 torrl001 torrr001 torrr002 tovae001 tovaw001 trahb001 tramt001",
  "travd001 travs001 treja001 trevj001 trioj001 tromc001 troum001 trumm001 tsuty001 tuckc001",
  "tuckk001 tuckp001 tulot001 turab002 turnj001 turns002 turnt001 uptob001 uptoj001 urenr001",
  "urial001 uriar001 uribj002 urshg001 utlec001 valap001 valbl001 valde002 valeb001 valed001",
  "valej006 vanmj001 vanss001 vargi001 vargk001 vargm001 varsd001 vauga001 vavrt001 vazqc001",
  "velaa001 velan001 verda001 vienm001 vierm001 vilar001 villc002 villd001 villj001 vilom001",
  "voged001 vogts001 voitl001 volpa001 voslj001 vottj001 wadel001 wadet002 wagae001 wagnw001",
  "waldk002 walkc002 walkj003 walkn001 wallb001 wallc001 wallf001 wallm001 wallt003 walsc001",
  "walsj001 waltd002 wardt002 wated001 weekj001 weekr001 welkc001 wella002 wendd001 wendj002",
  "wertj001 westj002 westj003 white005 white006 whits003 whitt002 wiemj001 wietm001 wilka002",
  "wilks001 willa005 willj006 willl001 willm007 willm008 willn001 wilsb002 wilsj006 wilsw002",
  "winkj002 winnm001 wisdp001 wiseb001 wittb002 woltt001 wongc001 wongk001 wongk002 woodj004",
  "wortd001 wrigd002 wynna001 yastm001 yelic001 yepej001 yorkn001 yoshm002 youna003 younc004",
  "youne003 younj003 younj004 zagum002 zavas001 zimmb001 zimmr001 zobrb001 zunim001"),
  " ")[[1]]
if (restrict_runners)
  alldata.pi <- alldata.pi %>%
  filter(BASE1_RUN_ID %in% runner_ids, BASE2_RUN_ID %in% runner_ids)

cat("Analysis rows:", nrow(alldata.pi), " (expected 99,919);",
    "double steals:", sum(alldata.pi$ds), " (expected 1,510)\n")

# =============================================================================
# RESULTS
# =============================================================================

# ---- 6. Runs rest of inning (ROI) and Pr(DS) --------------------------------
# 6a. Mean ROI by season when DS attempted; points labelled with Pr(DS)
roi_season <- alldata.pi %>%
  group_by(season) %>%
  summarize(prDS = mean(ds),
            roi  = mean(RUNS.ROI[ds]), n_ds = sum(ds), .groups = "drop")
print(roi_season)

p_season <- ggplot(roi_season, aes(as.numeric(season), roi, colour = season)) +
  geom_line(aes(group = 1), colour = "grey50") + geom_point(size = 2) +
  geom_text(aes(label = scales::percent(prDS, accuracy = 0.1)),
            vjust = -1, size = 3, show.legend = FALSE) +
  scale_x_continuous(breaks = 2016:2024) +
  labs(x = "Season", y = "Average ROI", colour = "Season",
       title = "Run expectancy by season when DS attempted, Pr(DS)") +
  theme_minimal()
print(p_season)
# ggsave(file.path(out_dir, "roi_by_season.png"), p_season, width = 7, height = 4, dpi = 200)

# 6b. Mean ROI by outs and SBSA (bar labels = n)
roi_outs <- alldata.pi %>%
  group_by(OUTS_CT, sbsa) %>%
  summarize(mroi = mean(RUNS.ROI), n = n(), .groups = "drop") %>%
  mutate(sbsa = factor(sbsa), OUTS_CT = factor(OUTS_CT))
print(roi_outs)

p_outs <- ggplot(roi_outs, aes(OUTS_CT, mroi, fill = sbsa)) +
  geom_col(position = position_dodge(width = 0.9)) +
  geom_text(aes(label = n), position = position_dodge(width = 0.9),
            vjust = -0.4, size = 3) +
  scale_fill_manual(values = c("0" = "#F8766D", "1" = "#00BA38", "2" = "#619CFF")) +
  labs(x = "Outs", y = "mroi", fill = "SBSA",
       title = "SBSA = Number of Stolen Bases Attempted") +
  theme_gray()
print(p_outs)
# ggsave(file.path(out_dir, "roi_by_outs_sbsa.png"), p_outs, width = 7, height = 4, dpi = 200)

# ---- 7. Logistic regression for Pr(DS | situation) --------------------------
# log( Pr(DS|x) / (1-Pr(DS|x)) ) = X beta
fit <- glm(ds ~ BAT_HAND_CD + PIT_HAND_CD + BASE1_RUN_SPEED + BASE2_RUN_SPEED +
             early + bedge + outs1 + season3 + close * late + bteam,
           family = binomial, data = alldata.pi)

coef_tab <- summary(fit)$coefficients
coef_tab <- coef_tab[!grepl("^bteam", rownames(coef_tab)), ]   # bteam omitted for brevity
cat("\nEstimated Regression Coefficients (bteam omitted for brevity)\n")
print(round(coef_tab, 3))
print(xtable(coef_tab, digits = 3))

cat("\nSeason by speed correlations: r_yr,1 =",
    round(cor(as.numeric(alldata.pi$season), alldata.pi$BASE1_RUN_SPEED), 3),
    " r_yr,2 =",
    round(cor(as.numeric(alldata.pi$season), alldata.pi$BASE2_RUN_SPEED), 3), "\n")

# ---- 8. Five observations where a double steal was most likely --------------
# Uses the same model without the close * late terms.
fit_top5 <- update(fit, . ~ . - close * late)
alldata.pi$phat <- predict(fit_top5, type = "response")
top5 <- alldata.pi %>%
  arrange(desc(phat)) %>%
  select(BASE2_RUN_ID, BASE2_RUN_SPEED, BH = BAT_HAND_CD, PH = PIT_HAND_CD,
         PITCH_SEQ_TX, EVENT_TX, outs2, NEW.STATE, ds, phat) %>%
  slice(1:5)
cat("\nFive observations where double steal most likely\n")
print(as.data.frame(top5), digits = 3)

# ---- 9. Interaction plots for Pr(DS) ----------------------------------------
ylim_all <- c(0.004, 0.02)   # same y-axis for all three panels
# png(file.path(out_dir, "interaction_plots.png"), width = 1500, height = 560, res = 170)
op <- par(mfrow = c(1, 3), mar = c(4, 4, 3, 1))

# (a) Handedness (additive effects) -- model-based probabilities
pl <- emmeans(fit, ~ BAT_HAND_CD * PIT_HAND_CD, type = "response",
              nuisance = "bteam") %>% summary()
with(pl, interaction.plot(BAT_HAND_CD, PIT_HAND_CD, prob, legend = FALSE,
                          ylab = "Pr(DS)", xlab = "BAT_HAND_CD", type = "b",
                          ylim = ylim_all,
                          pch = c(76, 82), lty = c(2, 1), col = c("black", "red")))
title("Handedness")                # L / R = pitcher hand (dotted = LHP)

# (b) Late, close game
pl2 <- emmeans(fit, ~ late * close, type = "response",
               nuisance = "bteam") %>% summary()
with(pl2, interaction.plot(late, close, prob, legend = FALSE,
                           ylab = "Pr(DS)", xlab = "late", type = "b",
                           ylim = ylim_all,
                           pch = c(78, 67), col = c("black", "red")))   # N / C
title("Late, close game")

# (c) Outs, batter edge -- same model with outs as a 3-level factor
#     (so that 0 and 2 outs can differ; `outs1` cannot do that)
alldata.pi$OUTS_F <- factor(alldata.pi$OUTS_CT)
fit_outs <- update(fit, . ~ . - outs1 + OUTS_F)
pl3 <- emmeans(fit_outs, ~ OUTS_F * bedge, type = "response",
               nuisance = "bteam") %>% summary()
with(pl3, interaction.plot(OUTS_F, bedge, prob, legend = FALSE,
                           ylab = "mean of prob", xlab = "OUTS_CT", type = "b",
                           ylim = ylim_all,
                           pch = c(78, 66), lty = c(2, 1),     # N (dashed) / B
                           col = c("black", "red")))
title("Outs, batter edge")
# dev.off()
par(op)

# ---- 10. Avoiding double plays, precipitating errors ------------------------
# Distribution of outs when runners stationary vs. in motion
outs_tab <- alldata.pi %>%
  mutate(Runners = ifelse(ds, "In motion", "Stationary")) %>%
  select(Runners, OUTS_CT) %>% table() %>% prop.table(margin = 1) %>% round(2)
cat("\nOuts distribution, stationary vs in motion\n")
print(outs_tab)

# Errors on the play (ERR1_CD != "N")
err_tab <- alldata.pi %>%
  mutate(Runners = ifelse(ds, "Double Steal", "Stationary"),
         Error = ifelse(ERR1_CD != "N", "Error", "No Error")) %>%
  select(Runners, Error) %>% table() %>% prop.table(margin = 1) %>% round(3)
cat("\nError rates on the play\n")
print(err_tab)
print(prop.test(table(ifelse(alldata.pi$ds, "DS", "Stat"),
                      alldata.pi$ERR1_CD != "N")[, 2:1]))

# ---- 11. Recursive partitioning (classification tree) -----------------------
# Balanced sample: all DS plus an equal-size random sample of non-DS.
# Which non-DS rows are drawn depends on the seed AND the row order, so rows are
# first put in the original order using data/final/alldata.pi.Rda.
ref_file <- file.path(final_dir, "alldata.pi.Rda")
if (file.exists(ref_file)) {
  e <- new.env(); load(ref_file, envir = e)
  ref <- get("alldata.pi", envir = e)
  ord <- match(paste(ref$GAME_ID, ref$EVENT_ID),
               paste(alldata.pi$GAME_ID, alldata.pi$EVENT_ID))
  alldata.pi <- alldata.pi[ord[!is.na(ord)], ]
}

set.seed(42)
true_cases   <- alldata.pi %>% filter(ds)
false_cases  <- alldata.pi %>% filter(!ds) %>% sample_n(nrow(true_cases))
balanced_data <- bind_rows(false_cases, true_cases) %>%
  mutate(ds = factor(ds, levels = c(FALSE, TRUE)))

tree1 <- rpart(ds ~ BASE2_RUN_SPEED + BASE1_RUN_SPEED + late + close +
                 PIT_HAND_CD + BAT_HAND_CD + bedge + outs1 + season3,
               data = balanced_data, method = "class",
               control = rpart.control(cp = .003, minsplit = 6))

# png(file.path(out_dir, "tree.png"), width = 2400, height = 1200, res = 200)
# extra = 102: class, "correct/total" (e.g. 1510/3020), % of observations
rpart.plot(tree1, type = 2, extra = 102, box.palette = c("Grays", "Reds"),
           cex = 0.7)
# dev.off()

cat("\nVariable importance\n")
print(round(tree1$variable.importance, 2))
