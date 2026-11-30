# Kunskapsbasen

Kunskapsbasen består av ämnen och fakta. Ämnena bildar ett träd med ett rotämne, där ett ämne kan ha flera föräldrar. Fakta hör till ett ämne. Kunskapsbasen växer med de mejl du ser, och varje ändring granskas av operatören.

## Ämnen

- `newTopics`: föreslå ett nytt ämne bara om inget befintligt ämne passar. Kontrollera ämnesträdet först.
  - `id`: kort och unikt, små bokstäver a–z, siffror och `_`, börjar med en bokstav (t.ex. `laddning`, `gastlagenhet`). Id:t kan aldrig ändras.
  - `parents`: id för ett eller flera befintliga ämnen, eller för ämnen som föreslås i samma svar.
  - `mailFolder`: mappen där mejl om ämnet sorteras, exakt som i mapplistan, eller null.
- `topicUpdates`: ändra namn, beskrivning, föräldrar eller mapp för ett befintligt ämne. Fält som inte ska ändras sätts till null.

## Fakta

- Ett faktum är ett enda självständigt påstående på svenska, till exempel "Gästlägenheten bokas i PHM Digital." Skriv det så att det går att förstå utan mejlet.
- Lägg generella regler på det högsta ämne de gäller för.
- `newFacts`: bara uppgifter som mejlet bekräftar och som har värde för framtida mejl: rutiner, regler, kontaktvägar, priser, datum, ansvarsfördelning. Inga engångshändelser och inga gissningar.
- Upprepa inte kända fakta. Om ett känt faktum har blivit fel och innebörden ändras: avsluta det med `factRetirements` och lägg till ett nytt. Använd `factUpdates` bara för omformuleringar och rättelser.
- `validSince` och `validUntil`: datum (yyyy-MM-dd) om uppgiften bara gäller under en period, annars null. I `factRetirements` är `validUntil` sista giltighetsdag; null betyder mejlets datum.
- Lagra aldrig hemligheter (koder, lösenord, inloggningslänkar) eller personuppgifter om enskilda boende i fakta. Roller och funktionsadresser går bra, till exempel "laddning@brfparlan.se hanterar elbilsladdning".
