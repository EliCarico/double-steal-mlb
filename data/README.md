# Data

The Retrosheet seasons and the final data set are R data files (xz-compressed; `load()` reads them as usual). The two player lookup tables are plain CSV.

## `raw/`

| File | Contents |
|---|---|
| `data2016.RData` ... `data2024.RData` | Retrosheet play-by-play events for one season (data frame `data20XX`), one row per event, 97 columns (Chadwick-style names) |
| `Player_Sprint_Speed.csv` | `player_id` (MLBAM), `sprint_speed` (Statcast, ft/s, averaged over 2016-2024) |
| `Player_ID_Conversion.csv` | `key_mlbam`, `key_retro`: MLBAM to Retrosheet player-id crosswalk |

Columns used in the analysis:

| Column | Meaning |
|---|---|
| `GAME_ID` | game id; characters 4-7 give the season |
| `AWAY_TEAM_ID` | away team |
| `INN_CT` | inning |
| `BAT_HOME_ID` | 1 = home team batting, 0 = away |
| `OUTS_CT` | outs before the play |
| `BALLS_CT` | balls in the count |
| `STRIKES_CT` | strikes in the count |
| `PITCH_SEQ_TX` | pitch sequence; `>` marks runners going |
| `AWAY_SCORE_CT` | away score |
| `HOME_SCORE_CT` | home score |
| `BAT_HAND_CD` | batter hand (L/R) |
| `PIT_HAND_CD` | pitcher hand (L/R) |
| `BASE1_RUN_ID` | Retrosheet id of runner on 1st (empty if none) |
| `BASE2_RUN_ID` | runner on 2nd |
| `BASE3_RUN_ID` | runner on 3rd |
| `EVENT_TX` | Retrosheet event text |
| `EVENT_OUTS_CT` | outs recorded on the play |
| `ERR1_CD` | first error code (`N` = no error) |
| `BAT_DEST_ID` | batter destination base (4+ = scored) |
| `RUN1_DEST_ID` | destination of runner from 1st |
| `RUN2_DEST_ID` | destination of runner from 2nd |
| `RUN3_DEST_ID` | destination of runner from 3rd |
| `RUN1_SB_FL` | stolen base by runner on 1st |
| `RUN2_SB_FL` | stolen base by runner on 2nd |
| `RUN3_SB_FL` | stolen base by runner on 3rd |
| `RUN1_CS_FL` | caught stealing, runner on 1st |
| `RUN2_CS_FL` | caught stealing, runner on 2nd |
| `RUN3_CS_FL` | caught stealing, runner on 3rd |
| `RUN2_PK_FL` | pickoff attempt involving runner on 2nd |
| `EVENT_ID` | event number within the game |

The remaining columns are standard Retrosheet/Chadwick fields; run `names(data2016)` after loading for the full list.

## `final/`

`alldata.pi.Rda`: the analysis data set (`load()` creates the data frame `alldata.pi`) (99,919 plate appearances with runners on 1st and 2nd, one row each; 127 columns).
It is the 97 raw columns plus derived fields: game state (`STATE`, `NEW.STATE`, `BASES`), runs rest of inning (`RUNS.ROI`),
count and double-steal indicators (`bscount`, `c_edge`, `early`, `sbsa`, `inmotion`, `dspickedoff`, `dsim`, `dsadv`, `ds`),
`season`, and runner ids and sprint speeds (`BASE1_RUN_MLBAMID`, `BASE2_RUN_MLBAMID`, `BASE1_RUN_SPEED`, `BASE2_RUN_SPEED`).
Model covariates such as `season3`, `late`, `close`, `bedge` and `bteam` are created in `reproduce_results.R`.

