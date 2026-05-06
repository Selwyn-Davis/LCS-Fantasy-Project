library(dplyr)
library(tidyr)
library(corrplot)
library(lubridate)

asd<- read.csv(file= '2022_LoL_esports_match_data_from_OraclesElixir_20220326.csv')
asd<- subset(asd, date>(today()-days(21)))
##prediction_set<- (read.csv(file= '2022_LoL_esports_match_data_from_OraclesElixir_20220201.csv'))

teamstats<- subset(asd, position=="team")
##teamstats<- subset(prediction_set, position=="team")


asd<- subset(asd, playername != "")
##prediction_set<- subset(prediction_set, playername!= "")


b_teams<- subset(teamstats, side== "Blue")
r_teams<- subset(teamstats, side== "Red")


teamhuh<- merge(b_teams, r_teams %>% select(teamname, gameid, result, kills, deaths, assists, firstblood, dragons,
                                            barons, towers, inhibitors, earnedgold, dpm, gamelength,
                                            damagetochampions, damagetakenperminute, visionscore), by= c("gameid"))

teambub<- merge(r_teams, b_teams %>% select(teamname, gameid, result, kills, deaths, assists, firstblood, dragons,
                                            barons, towers, inhibitors, earnedgold, dpm, gamelength,
                                            damagetochampions, damagetakenperminute, visionscore), by= c("gameid"))

teamsbygame<- union(teamhuh, teambub)
teamsbygame<- teamsbygame[order(teamsbygame$date),]

teamsbygame<- teamsbygame %>%
  group_by(teamname.x, position) %>%
  mutate(fantasy= (3*barons.x)+(2*dragons.x)+(2*firstblood.x)+(towers.x),
         gamesplayed= n(),
         cumWin= cummean(result.x),
         cumEG= cummean(earnedgold.x/gamelength.x),
         cumEGAgainst= cummean(earnedgold.y/gamelength.y),
         cumKills= cummean(kills.x),
         cumKillsAgainst= cummean(kills.y),
         cumAssists= cummean(assists.x),
         cumAssistsAgainst= cummean(assists.y),
         cumDeaths= cummean(deaths.x),
         cumDeathsAgainst= cummean(deaths.y),
         cumDuration= cummean(gamelength.x),
         cumDPM= cummean(dpm.x),
         cumDPMAgainst= cummean(dpm.y),
         cumDTPM= cummean(damagetakenperminute.x),
         cumDTPMAgainst= cummean(damagetakenperminute.y),
         cumVS= cummean(visionscore.x),
         cumVSAgainst= cummean(visionscore.y),
         cumDragons= cummean(dragons.x),
         cumDragonsAgainst= cummean(dragons.y),
         cumBarons= cummean(barons.x),
         cumBaronsAgainst= cummean(barons.y),
         cumInhibitors= cummean(inhibitors.x),
         cumTowers= cummean(towers.x),
         cumTowersAgainst= cummean(towers.y),
         cumFB= cummean(firstblood.x),
         cumFBAgainst= cummean(firstblood.y))

teamsbygame<- teamsbygame %>%
  group_by(teamname.y, position) %>%
  mutate(OPPgamesplayed= n(),
         OPPcumWin= cummean(result.y),
         OPPcumEG= cummean(earnedgold.y/gamelength.y),
         OPPcumEGAgainst= cummean(earnedgold.x/gamelength.x),
         OPPcumKills= cummean(kills.y),
         OPPcumKillsAgainst= cummean(kills.x),
         OPPcumAssists= cummean(assists.y),
         OPPcumAssistsAgainst= cummean(assists.x),
         OPPcumDeaths= cummean(deaths.y),
         OPPcumDeathsAgainst= cummean(deaths.x),
         OPPcumDuration= cummean(gamelength.y),
         OPPcumDPM= cummean(dpm.y),
         OPPcumDPMAgainst= cummean(dpm.x),
         OPPcumDTPM= cummean(damagetakenperminute.y),
         OPPcumDTPMAgainst= cummean(damagetakenperminute.x),
         OPPcumVS= cummean(visionscore.y),
         OPPcumVSAgainst= cummean(visionscore.x),
         OPPcumDragons= cummean(dragons.y),
         OPPcumDragonsAgainst= cummean(dragons.x),
         OPPcumBarons= cummean(barons.y),
         OPPcumBaronsAgainst= cummean(barons.x),
         OPPcumInhibitors= cummean(inhibitors.y),
         OPPcumTowers= cummean(towers.y),
         OPPcumTowersAgainst= cummean(towers.x),
         OPPcumFB= cummean(firstblood.y),
         OPPcumFBAgainst= cummean(firstblood.x))


b_players<- subset(asd, side== "Blue")
r_players<- subset(asd, side== "Red")

##b_players<- subset(prediction_set, side== "Blue")
##r_players<- subset(prediction_set, side== "Red")
       
huh<- merge(b_players, r_players %>% select(playername, gameid, teamname, position, result, kills, deaths, assists, teamkills, 
                                            teamdeaths, earnedgold, earned.gpm, earnedgoldshare, dpm, damageshare, 
                                            damagetakenperminute, vspm, wardsplaced, controlwardsbought,
                                            total.cs, firstblood, cspm), 
            by= c("gameid", "position"))



bub<- merge(r_players, b_players %>% select(playername, gameid, teamname, position, result, kills, deaths, assists, 
                                            teamkills, teamdeaths, earnedgold, earned.gpm, earnedgoldshare, dpm, 
                                            damageshare,damagetakenperminute, vspm, wardsplaced, controlwardsbought, 
                                            total.cs, firstblood, cspm), 
            by= c("gameid", "position"))     

huh<- merge(huh, teamsbygame%>% 
              select(gameid, teamname.x, barons.x, barons.y, dragons.x, dragons.y), by= c("gameid", "teamname.x"))
bub<- merge(bub, teamsbygame%>% 
              select(gameid, teamname.x, barons.x, barons.y, dragons.x, dragons.y), by= c("gameid", "teamname.x"))

playersbygame<- union(huh, bub)
playersbygame<- playersbygame[order(playersbygame$date),]


playersbygame<- playersbygame %>%
  group_by(playername.x, position.x) %>%
  mutate(fantasy= (3*kills.x)+(2*assists.x)+(-1*deaths.x)+(.02*total.cs.x),
         KDA= (kills.x+assists.x)/(deaths.x+.99),
         gamesplayed= n(),
         killShare= (kills.x/teamkills.x),
         deathshare= (deaths.x/teamdeaths.x),
         participation= (kills.x+assists.x)/teamkills.x,
         cumKP= cummean(participation),
         cumKDA= cummean(KDA),
         cumWin= cummean(result.x),
         cumEG= cummean(earnedgold.x/gamelength),
         cumEGAgainst= cummean(earnedgold.y/gamelength),
         cumteamKills= cummean(teamkills.x),
         cumteamKillsAgainst= cummean(teamkills.y),
         cumkillshare= cummean(killShare),
         cumdeathshare= cummean(deathshare),
         cumteamdeaths= cummean(teamdeaths.x),
         cumteamdeathsAgainst= cummean(teamdeaths.y),
         cumEGS= cumsum(earnedgoldshare.x),
         cumEGSAgainst= cumsum(earnedgoldshare.y),
         cumKills= cummean(kills.x),
         cumKillsAgainst= cummean(kills.y),
         cumAssists= cummean(assists.x),
         cumAssistsAgainst= cummean(assists.y),
         cumFB= cumsum(firstblood.x),
         cumFBAgainst= cumsum(firstblood.y),
         cumDeaths= cummean(deaths.x),
         cumDeathsAgainst= cummean(deaths.y),
         cumDuration= cummean(gamelength),
         cumDPM= cummean(dpm.x),
         cumDPMAgainst= cummean(dpm.y),
         cumDMGS= cummean(damageshare.x),
         cumDMGSAgainst= cummean(damageshare.y),
         cumDTPM= cummean(damagetakenperminute.x),
         cumDTPMAgainst= cummean(damagetakenperminute.y),
         cumVSPM= cummean(vspm.x),
         cumVSPMAgainst= cummean(vspm.y),
         cumWP= cummean(wardsplaced.x),
         cumCWB= cummean(controlwardsbought.x),
         cumCS= cummean(total.cs.x),
         cumCSAgainst= cummean(total.cs.y),
         cumCSPM= cummean(cspm.x),
         cumCSPMAgainst= cummean(cspm.y),
         cumBarons= cumsum(barons.x),
         cumBaronsAgainst= cumsum(barons.y),
         cumDragons= cummean(dragons.x),
         cumDragonsAgainst= cummean(dragons.y))

playersbygame<- playersbygame %>%
  group_by(playername.y, position.x) %>%
  mutate(OPPcumWin= cummean(result.y),
        OPPcumteamKills= cummean(teamkills.y),
        OPPcumteamKillsAgainst= cummean(teamkills.x),
        OPPcumteamDeaths= cummean(teamdeaths.y),
        OPPcumteamDeathsAgainst= cummean(teamdeaths.x),        
        OPPdeathshare= (deaths.y/teamdeaths.y),
        OPPcumdeathshare= cummean(OPPdeathshare),
        OPPparticipation= (kills.y+assists.y)/teamkills.y,
        OPPcumKP= cummean(OPPparticipation),
        OPPcumKills= cummean(kills.y),
        OPPcumKillsAgainst= cummean(kills.x),
        OPPcumAssists= cummean(assists.y),
        OPPcumFB= cumsum(firstblood.y),
        OPPcumFBAgainst= cumsum(firstblood.x),
        OPPcumDeaths= cummean(deaths.y),
        OPPcumDuration= cummean(gamelength),
        OPPcumDPM= cummean(dpm.y),
        OPPcumDMGS= cummean(damageshare.y),
        OPPcumDMGSAgainst= cummean(damageshare.x),
        OPPcumCSPM= cummean(cspm.y),
        OPPcumDTPM= cummean(damagetakenperminute.y),
        OPPcumVSPM= cummean(vspm.y),
        OPPcumWP= cummean(wardsplaced.y),
        OPPcumCWB= cummean(controlwardsbought.y),
        OPPcumCS= cummean(total.cs.y),
        OPPcumEG= cummean(earnedgold.y/gamelength), 
        OPPcumEGAgainst= cummean(earnedgold.x/gamelength),
        OPPcumEGS= cumsum(earnedgoldshare.y),
        OPPcumEGSAgainst= cumsum(earnedgoldshare.x),
        OPPkillShare= (kills.y/teamkills.y),
        OPPcumkillshare= cummean(OPPkillShare),
        OPPcumBarons= cumsum(barons.y),
        OPPcumBaronsAgainst= cumsum(barons.x),
        OPPcumDragons= cummean(dragons.y),
        OPPcumDragonsAgainst= cummean(dragons.x))



playersbygame<- subset(playersbygame, gamesplayed>2)


teamsbygame<- subset(teamsbygame, gamesplayed>2)



# cumKP+ cumWin+ cumEG+ cumEGAgainst+ cumteamKills+ cumteamKillsAgainst+ cumkillshare+ cumdeathshare+ cumteamdeaths+
# cumteamdeathsAgainst+ cumEGS+ cumEGSAgainst+ cumKills+ cumKillsAgainst+ cumAssists+ cumAssistsAgainst+
# cumFB+ cumFBAgainst+ cumDeaths+ cumDeathsAgainst+ cumDuration+ cumDPM+ cumDPMAgainst+ cumDMGS+ cumDMGSAgainst+
# cumDTPM+ cumDTPMAgainst+ cumVSPM+ cumVSPMAgainst+ cumWP+ cumCWB+ cumCS+ cumCSAgainst+ cumBarons+ cumBaronsAgainst+
# cumDragons+ cumDragonsAgainst+ OPPcumWin+ OPPcumteamKills+ OPPcumteamDeaths+ OPPcumteamDeathsAgainst+
# OPPcumdeathshare+ OPPcumKP+ OPPcumKills+ OPPcumKillsAgainst+ OPPcumAssists+ OPPcumFB+ OPPcumFBAgainst+
# OPPcumDeaths+ OPPcumDuration+ OPPcumDPM+ OPPcumDMGS+ OPPcumDMGSAgainst+ OPPcumCSPM+ OPPcumDTPM+ OPPcumVSPM+
# OPPcumWP+ OPPcumCWB+ OPPcumCS+ OPPcumEG+ OPPcumEGAgainst+ OPPcumEGS+ OPPcumEGSAgainst+ OPPcumkillshare+ OPPcumBarons+
# OPPcumBaronsAgainst+ OPPcumDragons+ OPPcumDragonsAgainst

# cumWin+ cumEG+ cumEGAgainst+ cumKills+ cumKillsAgainst+ cumAssists+ cumAssistsAgainst+ cumDeaths+ cumDeathsAgainst+
# cumDuration+ cumDPM+ cumDPMAgainst+ cumDTPM+ cumDTPMAgainst+ cumVS+ cumVSAgainst+ cumDragons+ cumDragonsAgainst+
# cumBarons+ cumBaronsAgainst+ cumInhibitors+ cumTowers+ cumFB+ cumFBAgainst+ OPPcumWin+ OPPcumEG+ OPPcumEGAgainst+
# OPPcumKills+ OPPcumKillsAgainst+ OPPcumAssists+ OPPcumAssistsAgainst+ OPPcumDeaths+ OPPcumDeathsAgainst+ OPPcumDuration+
# OPPcumDPM+ OPPcumDPMAgainst+ OPPcumDTPM+ OPPcumDTPMAgainst+ OPPcumVS+ OPPcumVSAgainst+ OPPcumDragons+ OPPcumDragonsAgainst+
# OPPcumBarons+ OPPcumBaronsAgainst+ OPPcumInhibitors+ OPPcumTowers+ OPPcumTowersAgainst+ OPPcumFB+ OPPcumFBAgainst


modelTop= lm(fantasy~ cumEG+ cumEGAgainst+ cumdeathshare+
               cumteamdeathsAgainst+ cumEGSAgainst+ cumKills+ cumKillsAgainst+ cumAssists+
               cumFB+ cumFBAgainst+ cumDeaths+ cumDeathsAgainst+ cumDuration+ cumDPM+ cumDMGS+ cumDMGSAgainst+
               cumVSPM+ cumVSPMAgainst+ cumWP+ cumCWB+ cumCS+ cumCSAgainst+ cumBarons+ cumBaronsAgainst+
               cumDragons+ OPPcumteamKills+ OPPcumteamDeaths+ OPPcumteamDeathsAgainst+
               OPPcumdeathshare+ OPPcumKills+ OPPcumKillsAgainst+ OPPcumFB+
               OPPcumDuration+ OPPcumDMGS+ OPPcumCSPM+ OPPcumVSPM+
               OPPcumWP+ OPPcumCWB+ OPPcumEG+ OPPcumEGAgainst+ OPPcumEGS+ OPPcumEGSAgainst+ OPPcumkillshare+ OPPcumBarons,
           data= subset(playersbygame, position.x=="top"))

summary(modelTop)

modelJng= lm(fantasy~  cumEGAgainst+ cumdeathshare+
               cumEGS+ cumEGSAgainst+ cumKills+ cumAssists+
               cumFBAgainst+ cumDeaths+ cumDeathsAgainst+ cumDuration+ cumDPM+ cumDMGS+
               cumVSPM+ cumVSPMAgainst+
               cumDragons+ cumDragonsAgainst+ OPPcumteamKills+ OPPcumteamDeaths+ OPPcumteamDeathsAgainst+
               OPPcumdeathshare+ OPPcumKP+ OPPcumKills+ OPPcumKillsAgainst+ OPPcumFB+ OPPcumFBAgainst+
               OPPcumDeaths+ OPPcumDuration+ OPPcumDMGSAgainst+ OPPcumCSPM+ 
               OPPcumBarons+
               OPPcumDragons+ OPPcumDragonsAgainst,
           data= subset(playersbygame, position.x=="jng"))

summary(modelJng)

modelMid= lm(fantasy~  cumKP+ cumEGAgainst+ cumteamKillsAgainst+ cumkillshare+ cumdeathshare+
               cumteamdeathsAgainst+ cumEGS+ cumEGSAgainst+ cumKills+ cumKillsAgainst+ cumAssists+ cumDeathsAgainst+ cumDuration+ cumDPM+ cumDMGS+ 
               cumVSPM+ cumCWB+
               cumDragons+ cumDragonsAgainst+ OPPcumteamDeaths+
               OPPcumdeathshare+ OPPcumKillsAgainst+
               OPPcumDeaths+
               OPPcumCWB+ OPPcumEGS+ OPPcumEGSAgainst+ OPPcumkillshare+ OPPcumBarons,
                data= subset(playersbygame, position.x=="mid"))

summary(modelMid)

modelBot= lm(fantasy~ cumWin+ cumEGAgainst+ cumteamKills+ cumteamKillsAgainst+ cumdeathshare+
               cumKills+ cumKillsAgainst+ cumAssists+ 
               cumFBAgainst+ cumDeaths+ cumDeathsAgainst+ cumDPM+ cumDPMAgainst+ cumDMGS+
               cumDTPMAgainst+ cumVSPM+ cumWP+ cumCS+ cumBarons+
               OPPcumteamDeaths+
               OPPcumdeathshare+ OPPcumKills+ OPPcumKillsAgainst+ OPPcumAssists+ OPPcumFB+
               OPPcumDMGS+ OPPcumDMGSAgainst+
               OPPcumEG+ OPPcumEGS+ OPPcumkillshare+ OPPcumBarons,
                data= subset(playersbygame,position.x=="bot"))

summary(modelBot)

modelSup= lm(fantasy~ cumEG+ cumEGAgainst+ cumteamKills+ cumteamKillsAgainst+ cumdeathshare+ cumteamdeaths+
               cumKills+ cumKillsAgainst+ cumAssists+
               cumFBAgainst+ cumDeaths+ cumDPM+ cumDPMAgainst+ cumDMGS+ cumDMGSAgainst+
               cumVSPM+ cumWP+ cumCSAgainst+ cumBarons+
               cumDragons+ cumDragonsAgainst+ OPPcumteamDeaths+ OPPcumteamDeathsAgainst+
               OPPcumdeathshare+ OPPcumKills+ OPPcumKillsAgainst+ OPPcumFB+
               OPPcumWP+ OPPcumCS+ OPPcumEGS+ OPPcumEGSAgainst,
                data= subset(playersbygame,position.x=="sup"))

summary(modelSup)

model2= lm(fantasy~ cumEG+ cumKillsAgainst+ cumAssists+ cumAssistsAgainst+ cumDeathsAgainst+
             cumDuration+ cumDPM+ cumDPMAgainst+ cumDTPM+ cumVS+ cumVSAgainst+ cumDragons+ 
             cumBarons+ cumTowers+ OPPcumEGAgainst+
             OPPcumAssists+ OPPcumDuration+
             OPPcumDPM+ OPPcumDTPMAgainst+ OPPcumVS+ OPPcumVSAgainst+ OPPcumDragonsAgainst+
             OPPcumBaronsAgainst+ OPPcumTowers+ OPPcumTowersAgainst+ OPPcumFBAgainst, 
           data= teamsbygame)

lmodel2= glm(result.x ~  cumWin+ cumKillsAgainst+ cumAssists+ cumDeaths+ cumDeathsAgainst+
               cumDuration+ cumDPMAgainst+ cumDTPM+ cumVS+ cumVSAgainst+
               cumBaronsAgainst+ cumInhibitors+ cumTowers+ OPPcumWin+ OPPcumEGAgainst+
               OPPcumAssistsAgainst+ OPPcumDeaths+ OPPcumDuration+
               OPPcumDPMAgainst+ OPPcumDTPM+ OPPcumVS+ OPPcumVSAgainst+
               OPPcumInhibitors+ OPPcumTowers+ OPPcumTowersAgainst, 
           data= teamsbygame, family= "binomial")

summary(model2)
summary(lmodel2)



get_predictions<- function(prediction_model, data_set, team, opponent){
  library(dplyr)

  versus_prediction_X<- subset(data_set, teamname.x==team)%>%
    group_by(playername.x)%>%
    mutate(fantasy= (3*kills.x)+(2*assists.x)+(-1*deaths.x)+(.02*total.cs.x),
           KDA= (kills.x+assists.x)/(deaths.x+.99),
           gamesplayed= n(),
           killShare= (kills.x/teamkills.x),
           deathshare= (deaths.x/teamdeaths.x),
           participation= (kills.x+assists.x)/teamkills.x,
           cumKP= mean(participation),
           cumKDA= mean(KDA),
           cumWin= mean(result.x),
           cumEG= mean(earnedgold.x/gamelength),
           cumEGAgainst= mean(earnedgold.y/gamelength),
           cumteamKills= mean(teamkills.x),
           cumteamKillsAgainst= mean(teamkills.y),
           cumkillshare= mean(killShare),
           cumdeathshare= mean(deathshare),
           cumteamdeaths= mean(teamdeaths.x),
           cumteamdeathsAgainst= mean(teamdeaths.y),
           cumEGS= sum(earnedgoldshare.x),
           cumEGSAgainst= sum(earnedgoldshare.y),
           cumKills= mean(kills.x),
           cumKillsAgainst= mean(kills.y),
           cumAssists= mean(assists.x),
           cumAssistsAgainst= mean(assists.y),
           cumFB= sum(firstblood.x),
           cumFBAgainst= sum(firstblood.y),
           cumDeaths= mean(deaths.x),
           cumDeathsAgainst= mean(deaths.y),
           cumDuration= mean(gamelength),
           cumDPM= mean(dpm.x),
           cumDPMAgainst= mean(dpm.y),
           cumDMGS= mean(damageshare.x),
           cumDMGSAgainst= mean(damageshare.y),
           cumDTPM= mean(damagetakenperminute.x),
           cumDTPMAgainst= mean(damagetakenperminute.y),
           cumVSPM= mean(vspm.x),
           cumVSPMAgainst= mean(vspm.y),
           cumWP= mean(wardsplaced.x),
           cumCWB= mean(controlwardsbought.x),
           cumCS= mean(total.cs.x),
           cumCSAgainst= mean(total.cs.y),
           cumCSPM= mean(cspm.x),
           cumCSPMAgainst= mean(cspm.y),
           cumBarons= sum(barons.x),
           cumBaronsAgainst= sum(barons.y),
           cumDragons= mean(dragons.x),
           cumDragonsAgainst= mean(dragons.y))
  
  versus_prediction_Y<- subset(data_set, teamname.x==opponent)%>%
    group_by(playername.x)%>%
    mutate(OPPcumWin= mean(result.x),
           OPPcumteamKills= mean(teamkills.x),
           OPPcumteamKillsAgainst= mean(teamkills.y),
           OPPcumteamDeaths= mean(teamdeaths.x),
           OPPcumteamDeathsAgainst= mean(teamdeaths.y),        
           OPPdeathshare= (deaths.x/teamdeaths.x),
           OPPcumdeathshare= mean(OPPdeathshare),
           OPPparticipation= (kills.x+assists.x)/teamkills.x,
           OPPcumKP= mean(OPPparticipation),
           OPPcumKills= mean(kills.x),
           OPPcumKillsAgainst= mean(kills.y),
           OPPcumAssists= mean(assists.x),
           OPPcumFB= sum(firstblood.x),
           OPPcumFBAgainst= sum(firstblood.y),
           OPPcumDeaths= mean(deaths.x),
           OPPcumDuration= mean(gamelength),
           OPPcumDPM= mean(dpm.x),
           OPPcumDMGS= mean(damageshare.x),
           OPPcumDMGSAgainst= mean(damageshare.y),
           OPPcumCSPM= mean(cspm.x),
           OPPcumDTPM= mean(damagetakenperminute.x),
           OPPcumVSPM= mean(vspm.x),
           OPPcumWP= mean(wardsplaced.x),
           OPPcumCWB= mean(controlwardsbought.x),
           OPPcumCS= mean(total.cs.x),
           OPPcumEG= mean(earnedgold.x/gamelength), 
           OPPcumEGAgainst= mean(earnedgold.y/gamelength),
           OPPcumEGS= sum(earnedgoldshare.x),
           OPPcumEGSAgainst= sum(earnedgoldshare.y),
           OPPkillShare= (kills.x/teamkills.x),
           OPPcumkillshare= mean(OPPkillShare),
           OPPcumBarons= sum(barons.x),
           OPPcumBaronsAgainst= sum(barons.y),
           OPPcumDragons= mean(dragons.x),
           OPPcumDragonsAgainst= mean(dragons.y))
  
  
  versus_prediction_Z<- merge(versus_prediction_X, versus_prediction_Y, by= c("position.x"))
  
  
  results<- data.frame(cbind(versus_prediction_Z$playername.x.x, predict(prediction_model, newdata= versus_prediction_Z)))
  
  return(results)
  }

get_team_prediction<- function(prediction_model, data_set, team, opponent){
  library(dplyr)
 
   team_prediction_X<- subset(data_set, teamname.x==team, select= gameid:gamesplayed)%>%
  group_by(teamname.x)%>%
  mutate(fantasy= (3*barons.x)+(2*dragons.x)+(2*firstblood.x)+(towers.x),
         gamesplayed= n(),
         cumWin= mean(result.x),
         cumEG= mean(earnedgold.x/gamelength.x),
         cumKills= mean(kills.x),
         cumKillsAgainst= mean(kills.y),
         cumAssists= mean(assists.x),
         cumAssistsAgainst= mean(assists.y),
         cumDeaths= mean(deaths.x),
         cumDeathsAgainst= mean(deaths.y),
         cumDuration= mean(gamelength.x),
         cumDPM= mean(dpm.x),
         cumDPMAgainst= mean(dpm.y),
         cumDTPM= mean(damagetakenperminute.x),
         cumDTPMAgainst= mean(damagetakenperminute.y),
         cumVS= mean(visionscore.x),
         cumVSAgainst= mean(visionscore.y),
         cumDragons= mean(dragons.x),
         cumDragonsAgainst= mean(dragons.y),
         cumBarons= mean(barons.x),
         cumBaronsAgainst= mean(barons.y),
         cumInhibitors= mean(inhibitors.x),
         cumTowers= mean(towers.x),
         cumTowersAgainst= mean(towers.y),
         cumFB= mean(firstblood.x),
         cumFBAgainst= mean(firstblood.y))

team_prediction_Y<- subset(data_set, teamname.x==opponent, select= gameid:gamesplayed)%>%
  group_by(teamname.x)%>%
  mutate(OPPgamesplayed= n(),
         OPPcumWin= mean(result.x),
         OPPcumEG= mean(earnedgold.x/gamelength.x),
         OPPcumEGAgainst= mean(earnedgold.y/gamelength.y),
         OPPcumKills= mean(kills.x),
         OPPcumKillsAgainst= mean(kills.y),
         OPPcumAssists= mean(assists.x),
         OPPcumAssistsAgainst= mean(assists.y),
         OPPcumDeaths= mean(deaths.x),
         OPPcumDeathsAgainst= mean(deaths.y),
         OPPcumDuration= mean(gamelength.x),
         OPPcumDPM= mean(dpm.x),
         OPPcumDPMAgainst= mean(dpm.y),
         OPPcumDTPM= mean(damagetakenperminute.x),
         OPPcumDTPMAgainst= mean(damagetakenperminute.y),
         OPPcumVS= mean(visionscore.x),
         OPPcumVSAgainst= mean(visionscore.y),
         OPPcumDragons= mean(dragons.x),
         OPPcumDragonsAgainst= mean(dragons.y),
         OPPcumBarons= mean(barons.x),
         OPPcumBaronsAgainst= mean(barons.y),
         OPPcumInhibitors= mean(inhibitors.x),
         OPPcumTowers= mean(towers.x),
         OPPcumTowersAgainst= mean(towers.y),
         OPPcumFB= mean(firstblood.x),
         OPPcumFBAgainst= mean(firstblood.y))

team_prediction_Z<- merge(unique(team_prediction_X), unique(team_prediction_Y), by= c("position"))


team_results<- data.frame(cbind(team_prediction_Z$teamname.x.x, predict(prediction_model, newdata= team_prediction_Z)))
}

playersbygame_raw<- subset(union(huh, bub), position.x== "sup")

player_predictions<- rbind(unique(get_predictions(modelSup, playersbygame_raw, "100 Thieves", "Cloud9")),
                           unique(get_predictions(modelSup, playersbygame_raw, "Cloud9", "100 Thieves")),
                           unique(get_predictions(modelSup, playersbygame_raw, "Golden Guardians", "Evil Geniuses")),
                           unique(get_predictions(modelSup, playersbygame_raw, "Evil Geniuses", "Golden Guardians")),
                           unique(get_predictions(modelSup, playersbygame_raw, "Team Liquid", "Dignitas")),
                           unique(get_predictions(modelSup, playersbygame_raw, "Dignitas", "Team Liquid")),
                           unique(get_predictions(modelSup, playersbygame_raw, "TSM", "Counter Logic Gaming")),
                           unique(get_predictions(modelSup, playersbygame_raw, "Counter Logic Gaming", "TSM")),
                           unique(get_predictions(modelSup, playersbygame_raw, "Immortals", "FlyQuest")),
                           unique(get_predictions(modelSup, playersbygame_raw, "FlyQuest", "Immortals")))

FD_data<- read.csv(file= 'players-list.csv')

player_predictions<- data.frame(merge(FD_data %>% select(Position, Team, Nickname, FPPG, Salary), player_predictions, 
                           by.x= "Nickname", by.y= "X1"))

write.csv(player_predictions, 'player_predictions.csv')

team_predictions<- rbind(unique(get_team_prediction(model2, teamsbygame, "100 Thieves", "Cloud9")),
                         unique(get_team_prediction(model2, teamsbygame, "Cloud9", "100 Thieves")),
                         unique(get_team_prediction(model2, teamsbygame, "Golden Guardians", "Evil Geniuses")),
                         unique(get_team_prediction(model2, teamsbygame, "Evil Geniuses", "Golden Guardians")),
                         unique(get_team_prediction(model2, teamsbygame, "Team Liquid", "Dignitas")),
                         unique(get_team_prediction(model2, teamsbygame, "Dignitas", "Team Liquid")),
                         unique(get_team_prediction(model2, teamsbygame, "TSM", "Counter Logic Gaming")),
                         unique(get_team_prediction(model2, teamsbygame, "Counter Logic Gaming", "TSM")),
                         unique(get_team_prediction(model2, teamsbygame, "Immortals", "FlyQuest")),
                         unique(get_team_prediction(model2, teamsbygame, "FlyQuest", "Immortals")))



##predictions<-cbind( playersbygame, predict(model1, newdata= playersbygame))

showme<- cbind(predictions$...189- predictions$fantasy, predictions$position)
