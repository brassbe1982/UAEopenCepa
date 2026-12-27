# Inputs of GETAB-D's modules on migrant workers and state-held assets

| File | Content | Source |
|---|---|---|
| uae_residents.csv | Residents of the UAE by nationality, 2009 to 2015, mostly 2014 | J. Snoj, BQ Magazine, April 2015, from embassies and media reports, as given by GLMM: https://gulfmigration.grc.net/?p=5574. Not official. Ranges are entered at their middle |
| uae_wages_2008.csv | Average monthly wage by nationality group, dirhams | Employment, Wages, and Hours of Work Survey, October 2008, as given by GLMM: https://gulfmigration.grc.net/?p=4920 |
| uae_money_sent.csv | Money sent home by workers in the UAE, three countries | Named in the file |
| uae_state_finances.csv | Hydrocarbon revenue, investment income, and foreign assets acquired by the consolidated government, AED billion | IMF Country Report 16/251, Table 4 |

Numbers inside R/getabd_people.R:

- All money sent home in 2014: USD 29 billion (Gulf News, 10 June 2015; Khaleej Times, August 2015, gives 29.25).
- Emiratis are 4.5% of the employed: worked out from the sectors of work in the 2017 labour force survey (GLMM, https://gulfmigration.grc.net/?p=7794).
- Skilled jobs (managers, professionals, technicians): 67.6% of employed Emiratis and 33.7% of others, same survey.
- Emirati residents: 1.085 million in 2015 (GLMM, as above), against 0.948 million in mid-2010 (National Bureau of Statistics), so 2.7% a year.
