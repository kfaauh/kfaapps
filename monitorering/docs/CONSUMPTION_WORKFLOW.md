# Hent og publicér forbrugsdata

Du skal bruge Medicinsalg i Sundhedsdatabanken, WinSCP og din SSH-terminal. Eksemplet bruger J01 (antibiotika til systemisk brug).

## 1. Hent data i Sundhedsdatabanken

1. Åbn **Medicinsalg i primærsektoren**. Se, hvilken måned rapporten senest har data for.
2. Åbn udviklerkonsollen med **F12 → Console**. Vælg `app.powerbi.com` i konsollens rammevælger. Åbn [eksportscriptet](../browser/monitorering.js), kopiér hele filen, indsæt den i konsollen, og tryk Enter.
3. Indsæt linjerne nedenfor. Ret `to` til sidste måned, du vil hente, som rapporten har data for. Skift ét filter i rapporten efter start. Vent på, at konsollen melder kørslen færdig.

```js
var udtraek = { prefixes: ["J01"], from: "2025-01", to: "2025-12" };
Monitorering.start(udtraek);
```

4. Kør linjen nedenfor for alle fem regioner. Skift igen ét filter i rapporten efter start. Tillad flere automatiske downloads, hvis browseren spørger.

```js
Monitorering.start({ ...udtraek, regional: true });
```

Eksporten gemmer en CSV og en tilhørende JSON-fil for hvert udtræk. De regionale har `_regioner` i navnet. Gentag begge kørsler for 2026 til og med den sidste måned, rapporten viser. Hent resten, når månederne er publiceret.

## 2. Overfør filerne i WinSCP

1. Åbn `/home/au323402/monitorering-batches` i højre side af WinSCP. Opret en ny undermappe, fx `J01-2025-2026`.
2. Find filerne i din downloadmappe i venstre side. Markér denne kørsels `monitorering_forbrug_*.csv` og `monitorering_manifest_*.json`, og træk dem over i den nye mappe. Behold filnavnene. Checkpoint-filer kan blive på din pc.
3. Vent til alle filer er færdige med at blive overført. Så er mappen klar til publicering. Hvis browseren har givet et filnavn endelsen `(1)`, så sørg for, at netop dit nye filpar har de oprindelige navne i uploadmappen.

## 3. Publicér via SSH

Kopiér hele blokken til din SSH-terminal. Tilpas sidste linje, hvis du brugte et andet mappenavn i WinSCP.

```bash
cd /home/au323402/monitorering-kfaapps && \
  R_LIBS_USER=/home/au323402/monitorering-r-library \
  MONITOR_RUNTIME=/home/au323402/monitorering-data \
  MONITOR_DB=/home/au323402/monitorering-data/monitorering.duckdb \
  MONITOR_ARCHIVE=/home/au323402/monitorering-data/archive \
  MONITOR_LOG=/home/au323402/monitorering-data/events.jsonl \
  /usr/bin/Rscript monitorering/scripts/import_and_publish.R \
  /home/au323402/monitorering-batches/J01-2025-2026 /var/lib/monitorering-public/analysis.rds
```

Når terminalen viser `Published:`, så åbn **Dataoverblik** i Monitorering. Kontrollér perioden for din ATC-gruppe i **Hele Danmark** og under en region.

<details>
<summary>Fejlfinding og tekniske noter</summary>

**Afbrudt udtræk:** Gem de CSV- og JSON-filer, der er kommet ned. Åbn `Monitorering.panel()`, vælg det seneste checkpoint under **Genoptag fra checkpoint**, og tryk **Start udtræk**. Skift ét rapportfilter. Panelet viser knapper til at gemme de færdige filer. Kontrollér, at allerede afsluttede opgaver også har begge filer på disk, før du genoptager.

**Afvist import:** Se årsagen i `/home/au323402/monitorering-data/events.jsonl`. Ret filparret, og kør samme kommando igen. Identiske filpar kan genimporteres uden dobbelttælling.

Forventet oprindelig Test 8-reference: 1.143 rækker, 576 DDD-målinger, 567 tilskudsmålinger, 25.198.980 DDD og 80.632.838 kr. Den reelle kilde kan være revideret siden referenceudtrækket. Kontroller med `check_reference.R test8 CSV`; en difference skal undersøges og registreres, ikke accepteres som afrunding uden dokumentation.

Panelets fremdrift viser requests og udestående/færdige opgaver. Tokenudløb stopper; genoptag checkpoint og opsaml en ny header. Højst 60 requests pr. kørsel og mindst 2 sekunder mellem requests (standard 2,5). Kun midlertidige netværksfejl/429/5xx genforsøges. Rækkegrænse/RestartToken medfører disjunkt opsplitning; en afkortet ATC5/måned stopper. Der er ingen udokumenteret token-pagination. ATC1–5 understøttes af querygeneratoren, men andre afgrænsninger/måneder end den oprindelige januarfixture skal livevalideres gradvist.

## Installation af læsende app – kræver godkendelse før udførelse

Denne vejledning er til efter kodegennemgang/PR-accept. Kør ikke en bred opdatering af produktionscheckout for at installere den nye app. Arbejdsbranch skal først være hentet til udviklingscheckout; eksisterende takstservice kan bruge dette checkout og skal derfor testes ved en senere godkendt branchopdatering. Bevar installeret service og credentials.

Installér kun de nye UI-pakker i det eksisterende bibliotek, hvis de mangler:

```bash
R_LIBS_USER=/home/au323402/monitorering-r-library /usr/bin/Rscript -e \
 'p <- c("shiny","bslib","DT"); p <- p[!vapply(p, requireNamespace, logical(1), quietly=TRUE)]; if(length(p)) install.packages(p, repos="https://cloud.r-project.org")'
```

Operatør ejer publiceringsmappen; Shiny må læse, men ikke skrive. `setgid` sikrer gruppe på nye midlertidige filer. Ingen læseadgang til hjemmemappens DB er nødvendig:

```bash
sudo install -d -o au323402 -g shiny -m 2750 /var/lib/monitorering-public
sudo install -d -o root -g root -m 0755 /srv/shiny-server/monitorering
sudo install -o root -g root -m 0644 monitorering-app/app.R monitorering-app/analysis.R /srv/shiny-server/monitorering/
```

Standardplaceringen i appen er `/var/lib/monitorering-public/analysis.rds`. `MONITOR_PUBLICATION` kan angive en anden sti, hvis Shiny-processen får variablen. Appen kræver ikke DBI/DuckDB. UI-pakkerne skal findes i Shinys pakkesti, fx den allerede etablerede site-library; en personlig library i en anden brugers hjem bliver ikke automatisk læst. Kontroller før start:

```bash
sudo -u shiny env R_LIBS_USER=/home/au323402/monitorering-r-library /usr/bin/Rscript -e \
 'stopifnot(all(vapply(c("shiny","bslib","DT"),requireNamespace,logical(1),quietly=TRUE))); x <- readRDS("/var/lib/monitorering-public/analysis.rds"); stopifnot(x$version==1L); print(x$published_at)'
```

Åbn `/monitorering/` og bekræft at appen faktisk starter, at N06/januar viser referencesummerne (eller dokumenteret revision), og at februar vises manglende. Kontroller også `/kfaapps/lmgrupper2/` på dens faktiske URL efter installation. Se Shiny-log ved fejl; filtilstedeværelse er ikke en accepttest af appopstart. Eksisterende homepage ændres ikke.

Appen genlæser filen hvert 30. sekund og bevarer seneste validerede objekt ved læsefejl. Ny session uden læsbar fil viser ventestatus. Takstjobbet kan nu genpublicere analysefilen med `MONITOR_PUBLICATION` og eksplicit skriveret i systemd; se `OBSERVATIONS_UPDATE.md`. Indtil det er aktiveret, kræves manuel `monitor.R publish-analysis /var/lib/monitorering-public/analysis.rds`. Datastatus viser derfor **senest indlæste/publicerede** takst og er ikke en kontrol af servicekvitteringen `last-tariff-success.json`.

Rollback af publiceret analysedata, under samme operatør og uden aktiv publicering:

```bash
cp /var/lib/monitorering-public/analysis.rds.previous /var/lib/monitorering-public/analysis.rollback
chmod 0640 /var/lib/monitorering-public/analysis.rollback
mv /var/lib/monitorering-public/analysis.rollback /var/lib/monitorering-public/analysis.rds
```

Dette ændrer kun appens publicerede analysefil, ikke kildehistorikken i databasen.

## Arkitektur og driftsgrænser

- `import_and_publish.R` holder den eksisterende writer-lås under import, validering og publicering. Det daglige takstjob bruger samme lås. Ved kollision fejler jobbet sikkert og skal genkøres, uden at en aktiv lås slettes.
- `publish_analysis()` læser alle analysevisninger inden for én DB-transaktion, skriver én midlertidig RDS ved destinationen, genlæser/validerer den og omdøber atomisk. Filtilstand 0640 sættes eksplicit med `use_umask=FALSE`. Forrige fil gemmes som `.previous`.
- Shiny åbner aldrig den levende DuckDB. Det undgår konflikter mellem en Shiny-læser og den separate R-writer. DuckDBs native flerprocesadgang har andre krav end forbindelser i samme proces: https://duckdb.org/docs/2.0/connect/concurrency.
- Appfilen indeholder kun valgte analysedata og driftsmetadata; ingen rå JSON, arkivstier, manifests eller tokens. Databasen og administrative scripts installeres ikke i appmappen.
- Første version læser analysefilen i hukommelsen og publicerer alle historiske tarifprodukter samt månedlige koblinger. Dette skal kapacitetsmåles før et nationalt flerårigt backfill; der loves ikke skalerbarhed uden måling. Ingen national backfill udføres automatisk.
- Appen summerer observerede værdier. Manglende målinger og måneder bliver ikke nul. Delvise summer markeres med antal manglende målinger og dækningsstatus; diagrammets orange ringe markerer delvise data. Teknisk komplet scope kan stadig have uverificeret population.
- Historisk kobling genbruger den daglige SQL-visning og kræver fuld måneds pris/DDD-dækning og ATC-match. Flere perioder giver én produkt/måned og ingen fordobling af DDD. Arkiver med ukendt gyldighed og observed-only-snapshots tilbagedateres ikke.
- Fremskrivningen kræver mindst januar til tre afsluttede måneder uden scope-huller eller manglende tilskudsmålinger; seneste tre måneders gennemsnit bruges til resten af året. Kun indeværende år og ATC-afgrænsning, ingen produktfremskrivning, sæsonmodel eller statistisk advarsel. Et udsnit stoppende tidligt i året skal fortolkes som fremskrivning fra dette valgte tidspunkt, ikke som opdateret budgetstatus.
- Et separat fremtidigt prisscenarie kræver mindst tre afsluttede, scope-komplette måneder fra januar. Hvert produkt kræver DDD i alle de seneste tre måneder og et egnet pris/DDD-match. Gennemsnittet × resterende måneder × senest observerede pris giver prisgrundlaget for resten af året. Forsvundne eller nye produkter uden tre målinger udelades eksplicit; de bliver ikke nul. Uændret pris og fortsat anvendelse er antagelser.
- Prisgrundlaget er observeret DDD × seneste observerede TSP/DDD på matchede produkter, med række- og DDD-dækning. Det er hverken faktisk tilskud eller en valideret fremtidsprognose. DDD-definition, observationsdato og fortsat prisgyldighed skal vurderes. Automatisk pris-/mængdeeffektdekomponering er udsat, til der findes dokumenterede priser og tilstrækkelig historik; ingen effekt tilskrives uden en defineret metode.

## Forsigtig backfill- og revisionspolitik

1. Reproducer N06/januar 2025 live og sammenlign med fixture; dokumenter differencer. Denne udvikling gennemfører ikke liveindsamlingen.
2. Prøv N06/februar og marts 2025. Kontroller månedsetiketter, kontrolsummer, filpar og samme tal i appen. Derefter ét ATC5/år og et moderat ATC-præfiks/kvartal. Vurder rapportens adgangsvilkår/kapacitet inden skalering.
3. Hent aftalte ATC-grupper måned for måned i afgrænsede batches. Gem checkpoints og optæl dækning; splits er selvstændige, disjunkte delscopes. Kør ikke nationalt backfill som første test.
4. Forslag til fremtidig politik: efter ny måneds udgivelse genhentes de seneste tre afsluttede måneder med samme afgrænsning. Kvartalsvis genkontrol af seneste 12 måneder, hvis kildekapacitet/vilkår tillader det. Tre og tolv måneder er driftsforslag, ikke dokumenterede kildefrister. Juster efter observerede revisioner og udgiverens oplysninger.
5. Sammenlign revisioner og bevar alle versioner. Træk først dækning, derefter aktuelle summer; historiske rå observationer må aldrig summeres direkte som aktuelt forbrug.

## Verifikation i udviklingsmiljøet

30. oktober 2026, Ubuntu 24.04, R 4.3.3 og DuckDB 2.0.0. Der er ikke gennemført test på serverens R 4.6.1 i dette miljø.

- Node-tests for Monitorering og den eksisterende PowerBI-app: bestået. Reelle Test 8-rækker er kørt gennem simuleret DSR og matcher 25.198.980 DDD og 80.632.838 kr.
- R-integration, historik/migration, CLI, backup/restore, writer-lås, fetch-evaluering og takstjob: bestået. Syntetiske pris- og revisionsdata er mærket som sådanne i tests; Test 4–7 er ikke reproduceret uden rå fixtures.
- Ny `publication.R`-test: bestået. Omfatter offentliggørelse under 0077-umask, bevaret tidligere fil efter fejl, særskilt læseproces under åben writer, dækningshuller, prognosebegrænsninger, syntetisk produktfremskrivning, Shiny-opstart/reactives og bevarelse af sidste objekt ved korrupt opdatering.
- `panel.cjs`: bestået i Chromium 153 med simuleret rapport/endepunkt og reel Test 8-fixture. Headeropsamling, gemmeknapper, kontrolsum og hemmelighedsfrie checkpoints afprøvet. Ingen live PowerBI-requests.
- `app_ui.cjs`: lokal HTTP/Shiny-opstart, alle faner, referencesummer, manglende februar og CSV-download er afprøvet i Chromium. Den udpakningsbaserede lokale Ubuntu-R-runtime krævede en lokal jquerylib-versionskorrektion, fordi dpkg-pakkeregisteret ikke kender de udpakkede pakker; denne korrektion er kun i teststarten og ændrer ikke appkoden. Visuel layoutkontrol udført. Screenshots er kun midlertidig QA.

Reproducer de almindelige tests fra repositoryets rod:

```bash
node --test monitorering/tests/export.test.cjs powerbi/tests/export.test.cjs
Rscript monitorering/tests/publication.R
Rscript monitorering/tests/integration.R
Rscript monitorering/tests/tariff_archive.R
Rscript monitorering/tests/fetch_eval.R
Rscript monitorering/tests/tariff_job.R
python3 monitorering/tests/test_tariff_admin.py
bash monitorering/tests/cli.sh
```

De to Chromium-tests kræver en separat Playwright-installation, en kompatibel Chromium og eventuelt `CHROMIUM_PATH`. `panel.cjs` kører uden livekilde. `app_ui.cjs` køres mod en lokalt startet app med Test 8 publiceret (`MONITOR_TEST_URL`, standard `http://127.0.0.1:3838/`). R-tests indgår i CI; browserprøverne er særskilte QA-scripts og installerer intet i produktion.

Manuel accept udestår: nyt N06/januar-udtræk fra den autoriserede rapport; filoverførsel/import i serverens udviklingsmiljø; godkendt appinstallation, kontrol som bruger `shiny`, faktisk HTTP-opstart og kontrol af den eksisterende prisapp. National backfill og automatisk publicering efter takstjobbet er ikke aktiveret.

</details>
