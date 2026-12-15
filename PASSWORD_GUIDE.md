# Fælles login til KFA-apps

**Vent med Merge til trin A5.** Du skal bruge GitHub, din normale SSH-adgang med sudo og en browser. WinSCP er ikke nødvendigt. Sæt aldrig koder i kommandoer, GitHub, chat eller skærmbilleder.

Login gælder bivirkninger, compliance, graviditet, lister, lmforbrug, lmgrupper og lmgrupper2. Den gamle kode er offentlig i Git-historikken. Brug den aldrig igen, heller ikke på andre systemer. Indtil skiftet bør serveransvarlig begrænse adgangen udefra, hvis der kan være fortrolige data.

## A. Det skal jeg gøre nu – engangsopsætning

### A1. SSH – tjek serveren

Log ind som du plejer. Kopiér én blok ad gangen. Når sudo spørger, bruger du din normale serverkode. Det er normalt, at der ikke vises tegn.

```bash
sudo -v
id shiny
systemctl is-active shiny-server
sudo grep -E '^[[:space:]]*(run_as|site_dir|app_dir|directory_index|listen)' /etc/shiny-server/shiny-server.conf
sudo stat -c '%U %G %n' /srv/shiny-server/kfaapps
sudo git -C /srv/shiny-server/kfaapps -c safe.directory=/srv/shiny-server/kfaapps branch --show-current
systemctl is-enabled monitorering-priser.timer
sudo crontab -l | grep -c 'fetch_data2[.]R'
```

Forvent brugeren og gruppen shiny, active, run_as shiny, mappen med kfaapps og branchen main. Se efter enabled og 0 for prisjobbet. Andre resultater eller fejl betyder, at du skal læse D før du går videre. Hvis der står directory_index on, så få driftsansvarlig til at slå mappevisning fra. Konfigurationen kan også ligge i en separat proxy.

**Browser** – åbn [bivirkninger](https://kfaapps.au.dk/bivirkninger/) uden at logge ind. Adressen skal blive på https uden certifikatadvarsel. Kontrollér også fra den forbindelse kollegerne bruger. Bed serveransvarlig bekræfte, at HTTP omdirigerer til HTTPS, at den interne Shiny-port ikke er offentligt tilgængelig, og at kun tiltænkte appadresser udstilles. Fortsæt først, når det er afklaret.

### A2. Skift det separate login til Medicinpriser

Et separat login har ligget i data-scripts/fetch_data2.R. Det er til automatisk datahentning og skal have sin egen kode. Få kontoens ejer til at skifte den hos [Medicinpriser](https://erhverv.medicinpriser.dk/), hvis den offentliggjorte kode stadig gælder. Hvis jobbet allerede har en anden, sikker kode, skal du blot sikre, at den gamle er tilbagekaldt.

**SSH** – hvis det aktive prisjob skal have ny kode, så kør først

```bash
sudo stat -c '%U %G %a' /etc/monitorering-priser.env
```

Forvent root root 600. Hvis filen mangler, så stop og se D. Åbn kun filen i din egen private terminal.

```bash
sudoedit /etc/monitorering-priser.env
```

Ret kun værdien mellem anførselstegn på linjen MEDPRIS_PASSWORD. Brug helst en lang tilfældig kode med bogstaver og tal. I nano gemmer du med Ctrl+O, Enter og Ctrl+X. Ved næste planlagte kørsel læses den nye kode automatisk. Kontrollér bagefter med `systemctl show monitorering-priser.service -p Result -p ExecMainStartTimestamp`. Se efter det nye tidspunkt og Result=success. [Driftsvejledningen](monitorering/docs/DAILY_TARIFF.md) beskriver prisjobbet.

### A3. SSH – hent ændringen i en separat mappe

På GitHub skal du først gennemgå pull requesten og kontrollere, at der ikke er kommet uventede ændringer. Kør så i SSH

```bash
cd "$HOME" &&
git clone --single-branch --branch security/central-login https://github.com/kfaauh/kfaapps.git kfa-login-setup &&
cd kfa-login-setup &&
git rev-parse --short HEAD &&
python3 auth/test_apps.py &&
python3 auth/test_admin.py &&
/usr/bin/Rscript --vanilla auth/test.R
```

Sammenlign den korte kode med seneste commit under **Commits** i pull requesten. Du skal se tre OK-linjer. Mappen er adskilt fra produktionen. Ved fejl skal du stoppe og se D.

### A4. SSH – vælg den nye kode

Lav en helt ny tilfældig kode i en adgangskodeadministrator, gerne 24 bogstaver og tal. Brug 16–128 synlige ASCII-tegn uden mellemrum eller danske bogstaver. Brugernavnet er **KFA**.

```bash
cd "$HOME/kfa-login-setup" && sudo bash auth/setup.sh
```

Efter eventuel sudo-godkendelse skal du indtaste den nye KFA-kode to gange. Der ses ingen tegn. Vent på **OK – login for KFA er kontrolleret og gemt**. Kontrollér derefter

```bash
sudo stat -c '%U %G %a %n' /etc/kfaapps /etc/kfaapps/credentials
```

Forvent root shiny 750 på mappen og root shiny 640 på filen. Filen indeholder brugernavn, et tilfældigt versionsnummer og en saltet scrypt-hash. Scriptet har testet login som shiny før udskiftningen. De nuværende apps bruger stadig det tidligere login.

### A5. GitHub – publicér først nu

Vælg et roligt tidspunkt. En enkelt genstart af Shiny Server afbryder også brugere af offentlige apps. Giv kollegerne besked på forhånd.

Åbn **Pull requests** i [kfaapps](https://github.com/kfaauh/kfaapps/pulls). Vælg ændringen med fælles login. Tjek den seneste commit og testresultaterne. Tryk **Merge pull request** og **Confirm merge**. Vent på den lilla markering **Merged**. Har jeres server automatisk opdatering, kan den nu selv hente ændringen.

### A6. SSH – kontrollér og aktivér koden

Kør denne blok. Den henter main, hvis ændringen ikke allerede ligger i serverens Git-mappe. Den overskriver ikke lokale konflikter.

```bash
(
set -e
cd /srv/shiny-server/kfaapps
test "$(sudo git -c safe.directory="$PWD" branch --show-current)" = main
if ! test -f auth/kfa.R; then
  sudo git -c safe.directory="$PWD" pull --ff-only origin main
fi
sudo bash "$HOME/kfa-login-setup/auth/verify.sh"
sudo systemctl restart shiny-server
systemctl is-active shiny-server
)
```

Forvent syv OK-linjer med appnavne, en bekræftelse og til sidst **active**. Ellers se D. Undgå at køre git reset eller at kopiere en hel mappe over de eksisterende data.

### A7. Browser – kontrollér før du deler koden

Åbn et nyt privat vindue (Ctrl+Shift+N i Chrome). Gå direkte til hver app. Luk alle private vinduer mellem forsøg hvis du vil starte helt forfra.

- [Bivirkninger](https://kfaapps.au.dk/bivirkninger/), [Compliance](https://kfaapps.au.dk/compliance/), [Graviditet](https://kfaapps.au.dk/graviditet/) og [Lister](https://kfaapps.au.dk/lister/)
- [LMforbrug](https://kfaapps.au.dk/lmforbrug/), [LMgrupper](https://kfaapps.au.dk/lmgrupper/) og [LMgrupper2](https://kfaapps.au.dk/lmgrupper2/)

Du skal se login før appen. Prøv en forkert kode én gang. Den skal afvises. Log derefter ind med KFA og den nye kode. Lav en normal søgning eller åbn en tabel. Log ud. Kontrollér at [ATC](https://kfaapps.au.dk/atc/) stadig åbner uden login.

Få serveransvarlig til at kontrollere webserverens mapper, aliaser og links. Ingen må udstille /etc/kfaapps, .git, data, scripts, SharePoint-nøgler eller gamle kopier af apps. Der må ikke logges adgangskoder, forespørgselsparametre med login-token eller indhold af WebSocket-beskeder. Fjern en eventuel tidligere KFA_BIVIRKNINGER_PASSWORD i serverens miljøopsætning. Den nye kode læser den aldrig. Del først herefter det nye login via en godkendt sikker kanal.

## B. Sådan ændrer jeg adgangskoden fremover

1. Log på serveren via SSH.
2. Kør `sudo kfa-change-password`.
3. Skriv en ny, unik kode to gange. Vent på OK. Vælg mindst 16 tegn som i A4.
4. Åbn et nyt privat vindue. Kontrollér at den forrige kode afvises og den nye virker med brugeren KFA.

Ingen genstart eller GitHub-ændring. Nye forsøg bruger straks den nye fil. En åben app kontrollerer versionen cirka hvert 15. sekund og lukker forbindelsen ved skift eller manglende fil. Travle apps kan reagere senere. Allerede viste eller hentede data forsvinder ikke. Luk fanen og åbn appens normale adresse igen. Ved mistanke om misbrug kan du straks efter skiftet køre `sudo systemctl restart shiny-server` for at afbryde alle Shiny-sessioner.

## C. Sådan tilføjer jeg adgangskodebeskyttelse til en ny app

**GitHub** – læg app.R i en mappe på samme niveau som bivirkninger. Brug denne skabelon. Behold appens eksisterende indhold inden i fluidPage og server.

```r
library(shiny)
library(shinymanager)
source("../auth/kfa.R", local = TRUE, encoding = "UTF-8")

ui <- secure_app(fluidPage(textOutput("besked")))

server <- function(input, output, session, auth) {
  output$besked <- renderText(paste("Logget ind som", auth$user))
}

shinyApp(ui, kfa_server(server))
```

Tilføj mappenavnet i listen protected i auth/test_apps.py. Kør testen fra roden med `python3 auth/test_apps.py`. Test den direkte adresse i privat vindue efter udgivelsen. Hold private filer væk fra www, addResourcePath, Git og offentlige mapper. Selve koden og data, der lægges i GitHub, kan alle læse.

## D. Hvad gør jeg, hvis noget går galt?

**Før merge** – stop ved fejl. Brug disse kontroller i SSH. De viser ikke koder.

```bash
command -v Rscript
id shiny
systemctl list-unit-files 'shiny*'
sudo find /srv /opt -type f -path '*/bivirkninger/app.R' -print
sudo find /srv /opt -type d -name .git -print
systemctl list-timers monitorering-priser.timer --no-pager
```

- **Anden konto, sti eller tjeneste** – opsætningen er lavet til Linux, /usr/bin/Rscript, shiny med gruppen shiny og Git-mappen /srv/shiny-server/kfaapps. Hvis serveren bruger noget andet, så få serveransvarlig til at bekræfte den faktiske installationsmetode og tilpasse stier og konto før merge. Giv aldrig alle læseadgang.
- **Prisjobbet er ikke aktiveret eller cron viser 1** – følg [prisjobbets vejledning](monitorering/docs/DAILY_TARIFF.md) sammen med serveransvarlig, før du skifter. Et gammelt selvstændigt fetch_data2.R-job uden miljøvariabler stopper efter opdateringen.
- **Mappen kfa-login-setup findes allerede** – kør `cd "$HOME/kfa-login-setup" && git pull --ff-only origin security/central-login` før merge og gentag testene i A3. Efter merge kan en ny kopi hentes med `cd "$HOME" && git clone https://github.com/kfaauh/kfaapps.git kfa-login-recovery`. Brug da kfa-login-recovery i stedet for kfa-login-setup.
- **Pakker mangler** – kør `sudo -u shiny /usr/bin/Rscript --vanilla -e 'print(.libPaths()); print(sapply(c("shiny","shinymanager","scrypt"),requireNamespace,quietly=TRUE))'`. Der skal stå TRUE tre gange. Få manglende pakker installeret i serverens fælles R-bibliotek. Ved gamle versioner skal secure_server understøtte keep_token og timeout.
- **Forkert kode eller for mange forsøg** – vent et minut, åbn en ny privat fane uden gamle parametre i adressen, og brug KFA med store bogstaver. Ti fejl på ét minut giver en kort fælles pause i den pågældende R-proces. Der er ikke en samlet spærring på tværs af apps.
- **Glemt kode, beskadiget fil eller ingen adgang** – kør `sudo kfa-change-password` igen. Den kræver kun din normale sudo-adgang. Hvis kommandoen mangler, gentag A4. Kør derefter `sudo bash "$HOME/kfa-login-setup/auth/verify.sh"`. Ved fortsat fejl skal du få serveransvarlig til at kontrollere Shiny-loggen lokalt. Del ingen rå logfiler.
- **Fejl ved publicering eller adgang uden login** – afbryd straks adgangen til berørte apps hos serveransvarlig. Hvis det ikke kan gøres separat, stopper `sudo systemctl stop shiny-server` alle Shiny-apps midlertidigt. Bevar data og lokale ændringer. Få den nye kode lagt på plads, kontrollér A4 og kør `sudo systemctl start shiny-server` og A6–A7 under begrænset adgang. Genåbn først efter succes. Rul aldrig tilbage til det kompromitterede login.

### Hvad løsningen beskytter

Den fælles kode er egnet som en enkel adgangsbegrænsning til lavrisikoindhold. Alle apps under samme systembruger kan læse hashfilen. En delt konto giver ingen individuel sporbarhed. Shinymanager har 15 minutters inaktivitetsgrænse og gemmer ikke token permanent via keep_token. Timeout er ikke en garanti for, at en åben browser låses præcis efter 15 minutter.

Statistik er fortsat offentlig og har upload, download og SharePoint-funktioner. Der findes Excel-filer i det offentlige repository. Få dataansvarlig til at vurdere filerne, de tilknyttede rettigheder og eventuel historisk eksponering. Brug ikke fælles login alene til patientoplysninger, følsomme personoplysninger, fortrolige aftalepriser eller andre fortrolige data. Inddrag AU/regionens IT om individuel adgang, logning og eventuel netværksbegrænsning.
