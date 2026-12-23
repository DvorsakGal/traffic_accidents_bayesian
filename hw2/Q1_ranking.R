df24_sorted <- df_2024 |> arrange(desc(kill_rate))

nula <- df24_sorted |> filter(kill_rate == 0)
print(nula[which(nula$population == max(nula$population)), ])
#najvecja obcina ki 2024 ni imela smrti je Žalec - 44080 prebivalcev

head(df24_sorted, 10)

#2023
df_2023 <- df |> filter(year == 2023)
df23_sorted <- df_2023 |> arrange(desc(kill_rate))
head(df23_sorted, 10)

nula_23 <- df23_sorted |> filter(kill_rate == 0)
print(nula_23[which(nula_23$population == max(nula_23$population)), ])
#najvecja obcina ki 2023 ni imela smrti so Jesenice - 31676 prebivalcev


#ODGOVOR NA VPRASANJE:
# Top in bottom nimata nic skupnega oziroma ne opazim nobenega trenda, nesrec s smrtnim izidom je malo
# tako da tezko govorimo o jasnih trendih. Tudi primerjava z 2023 pokaze to, v top 10 sta zgolj 2 enoti
# ki sta top 10 tudi v let 2024 (Škofja Loka, Lenart)

"""
what do they have in common?: small populations.

In 2024, both the top of the ranking (Litija, Tolmin, Lenart, Logatec, Radlje ob Dravi — all 
~15,000–22,000 inhabitants) and the bottom (the 26 units with 0 deaths, median population ~18,900)
are dominated by smaller administrative units. Large units like Ljubljana or Maribor almost never
appear at the extreme top or bottom because their large populations average out random year-to-year
fluctuations. In a small unit, a single accident with 2–3 fatalities skyrockets the rate per 100,000.
"""