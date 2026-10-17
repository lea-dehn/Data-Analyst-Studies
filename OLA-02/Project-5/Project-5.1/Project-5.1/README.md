# OLA2 Opgave 5.1.     Eurostat og API

Beregn den kvartalsvise årlige realvækst for husholdningernes forbrugsudgift for Danmark,
Belgien, Holland, Sverige, Østrig, Tyskland, Frankrig, Italien og Spanien i perioden 1. kvartal 2000
til og med 2. kvartal 2023. I skal hente data vha. API’et fra Eurostat.


## Datakilde

Data til analysen er hentet fra Eurostat via Eurostats API. Det anvendte datasæt hedder “GDP and main components (output, expenditure and income)” og har datasætkoden namq_10_gdp.
Den relevante serie er P31_S14_S15, som repræsenterer husholdningernes samt NPISH's Non-Profit Institutions Serving Households.
(Final consumption expenditure of households and non-profit institutions serving households).
Datasættet giver et standardiseret nationalregnskabsmål for husholdningernes forbrug på tværs af europæiske lande og gør det derfor muligt at sammenligne landene ud fra samme definition.


Analysen omfatter Danmark, Belgien, Nederlandene, Sverige, Østrig, Tyskland, Frankrig, Italien og Spanien.


Opgaven angiver perioden fra 1. kvartal 2000 til og med 2. kvartal 2023. Analysen er udvidet til 2. kvartal 2026 for at inddrage nyere observationer i det hentede Eurostat-datasæt. Vi starter observationerne fra Q1 1999.


## Forståelse af datasættet

Eurostat-datasættet indeholder en række variable, som beskriver hver observation:
freq = Observationerens frequens, 
na_item = hvad der måles,
geo = fortæller hvor
TIME_PERIOD = fortæller hvornår
unit = fortæller hvordan værdien er målt
s_adjust = er IKKE sæsonkorrigeret,
values = indeholder selve den observerede værdi.


## Realt forbrug og chain-linked volume

Til analysen anvendes enheden CLV20_MEUR. CLV står for Chain-Linked Volume, 20 henviser til referenceåret 2020, og MEUR betyder millioner euro.

Chain-linked volume anvendes, fordi opgaven omhandler realvækst. Hvis husholdningernes udgifter stiger, kan det både skyldes, at husholdningerne forbruger mere, og at priserne er steget. Ved at anvende en volumenbaseret størrelse fjernes effekten af prisændringer, så udviklingen i højere grad afspejler ændringer i den reale mængde af varer og tjenester, der forbruges.

Der anvendes kvartalsdata (Q) og ikke-sæsonkorrigerede observationer (NSA). Da den årlige vækst beregnes ved at sammenligne et kvartal med samme kvartal året før, sammenlignes eksempelvis 1. kvartal med 1. kvartal frem for med et andet kvartal på året.
sæsonkorrigeret er godt til kvartal-mod-kvartal. Ikke sæsonkorrigeret = fint til samme kvartal året før.



