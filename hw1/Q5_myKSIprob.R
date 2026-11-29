# beta[1] = alcoholyes
# beta[2] = nightyes
# beta[3] = age25-34
# beta[4] = age35-49
# beta[5] = age50-64
# beta[6] = age65+
# i am 18-24, that is the reference group, so age_effect = 0

# we are using TOTAL model since seat belt and speeding aren't mentioned anywhere
age_effect <- 0 #this means 18-24 group

# 1. sober at night
p_night_sober <- plogis(draws$alpha + draws$`beta[2]` + age_effect)
# 2. alcohol at night
p_night_alc <-plogis(draws$alpha + draws$`beta[1]` + draws$`beta[2]` + age_effect)

#summary
mean(p_night_sober) * 100
hdi(p_night_sober, credMass = 0.95) * 100

mean(p_night_alc) * 100
hdi(p_night_alc, credMass = 0.95) * 100
