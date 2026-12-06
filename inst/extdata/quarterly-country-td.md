# Quarterly national trading-day contrasts

The six included national calendars cover Czechia (CZ), Germany (DE), Croatia (HR), Italy (IT), Malta (MT) and Romania (RO) from 2000 Q1 through 2035 Q4. The RSA5c fit requires dates for its full estimation span and forecast horizon. Its current default uses zero backcasts and four forecast quarters, allowing observed endpoints through 2034 Q4. [Frozen regressors](quarterly-country-td.csv)

The source is Python Holidays 0.110 by the Vacanza Team and individual contributors. The values use its nationwide public holidays, including observed dates. A calendar snapshot supplies the same holiday rules to every historical refit. Regional holidays and sector-specific working schedules are outside its scope. The model reads the packaged CSV locally. [Python Holidays 0.110](https://pypi.org/project/holidays/0.110/) · [Upstream MIT license and credits](https://github.com/vacanza/holidays/blob/v0.110/LICENSE)

For each country, obtain dates with `holidays.country_holidays(country, years=range(2000, 2036), subdiv=None, categories="public", observed=True, expand=False, language="en_US")`. Count days by weekday within each quarter, assigning each distinct holiday date to Sunday. Subtract the resulting Sunday count from each of the six Monday-through-Saturday counts. From each contrast subtract its mean for the same country and quarter of the year over 2000–2023. The file records the resulting contrasts to 15 significant digits. [Calendar correction in JDemetra+](https://doc.jdemetra.org/a-calendar-correction)

The 864 rows in the frozen file have SHA-256 digest `11d955c0c89502f315313e8592eaef38373099a98a7d881a075585a4f71aa311`.

## Python Holidays license

```text
Copyright (c) Vacanza Team and individual contributors (see CONTRIBUTORS file)
Copyright (c) dr-prodigy <dr.prodigy.github@gmail.com>, 2017-2023
Copyright (c) ryanss <ryanssdev@icloud.com>, 2014-2017

All rights reserved.

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in
all copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN
THE SOFTWARE.
```
