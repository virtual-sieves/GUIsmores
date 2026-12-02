# Third-party notices

## Bundled in the repository

### ExcelJS 4.4.0
`4_GUI/source/exceljs.min.js` is a minified build of ExcelJS, which `4_GUI/GUIsmores.html` bundles so the page can read and write `.xlsx` files offline.

- Copyright (c) 2014-2019 Guyon Roche
- License: MIT (<https://github.com/exceljs/exceljs/blob/master/LICENSE>)
- Source: <https://github.com/exceljs/exceljs>

The distributed ExcelJS build (`dist/exceljs.min.js` of ExcelJS 4.4.0, byte-for-byte identical to the file shipped in the npm package) also contains code from other open-source packages. They are listed in the next section with their licenses and copyright holders.

The MIT license text for ExcelJS:

```
The MIT License (MIT)

Copyright (c) 2014-2019 Guyon Roche

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in all
copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
SOFTWARE.
```

### Packages inside the ExcelJS build
The list below comes from the source map of the official ExcelJS 4.4.0 build and shows every package whose code is in `exceljs.min.js` (ExcelJS's own code is the MIT-licensed part above). All of them use permissive licenses (MIT, ISC or BSD-3-Clause) that are compatible with this project's GPL-3.0-or-later license. JSZip is dual-licensed (MIT or GPL-3.0-or-later); GUIsmores uses it under the MIT license. The copyright holders are taken from each package's license file; the build also carries its own short notices for core-js 3.33.0, ieee754 and safe-buffer.

| Package | License | Copyright holder |
|---|---|---|
| @fast-csv/format | MIT | Copyright (c) 2011-2019 C2FO |
| @fast-csv/parse | MIT | Copyright (c) 2011-2019 C2FO |
| asn1.js | MIT | Copyright (c) 2017 Fedor Indutny |
| base64-js | MIT | Copyright (c) 2014 Jameson Little |
| bn.js | MIT | Copyright Fedor Indutny, 2015 |
| brorand | MIT | Copyright Fedor Indutny, 2014 |
| browser-pack | MIT | James Halliday |
| browserify-aes | MIT | Copyright (c) 2014-2017 browserify-aes contributors |
| browserify-cipher | MIT | Copyright (c) 2014-2017 Calvin Metcalf & contributors |
| browserify-des | MIT | Copyright (c) 2014-2017 Calvin Metcalf, Fedor Indutny & contributors |
| browserify-rsa | MIT | Copyright (c) 2014-2016 Calvin Metcalf & contributors |
| browserify-sign | ISC | Copyright (c) 2014-2015 Calvin Metcalf and browserify-sign contributors |
| buffer | MIT | Copyright (c) Feross Aboukhadijeh, and other contributors |
| buffer-xor | MIT | Copyright (c) 2015 Daniel Cousens |
| cipher-base | MIT | Copyright (c) 2017 crypto-browserify contributors |
| core-js | MIT | Copyright (c) 2014-2023 Denis Pushkarev (zloirock.ru) |
| core-util-is | MIT | Copyright Node.js contributors |
| create-ecdh | MIT | Copyright (c) 2014-2017 createECDH contributors |
| create-hash | MIT | Copyright (c) 2017 crypto-browserify contributors |
| create-hmac | MIT | Copyright (c) 2017 crypto-browserify contributors |
| crypto-browserify | MIT | Copyright (c) 2013 Dominic Tarr |
| dayjs | MIT | Copyright (c) 2018-present, iamkun |
| des.js | MIT | Copyright Fedor Indutny, 2015 |
| diffie-hellman | MIT | Copyright (c) 2017 Calvin Metcalf |
| elliptic | MIT | Copyright Fedor Indutny, 2014 |
| events | MIT | Copyright Joyent, Inc. and other Node contributors |
| evp_bytestokey | MIT | Copyright (c) 2017 crypto-browserify contributors |
| fast-csv | MIT | Copyright (c) 2011-2019 C2FO |
| hash-base | MIT | Copyright (c) 2016 Kirill Fomichev |
| hash.js | MIT | Copyright Fedor Indutny, 2014 |
| hmac-drbg | MIT | Copyright Fedor Indutny, 2017 |
| ieee754 | BSD-3-Clause | Copyright 2008 Fair Oaks Labs, Inc. |
| inherits | ISC | Copyright (c) Isaac Z. Schlueter |
| isarray | MIT | Copyright (c) 2013 Julian Gruber |
| jszip | MIT (also offered under GPL-3.0-or-later) | Copyright (c) 2009-2016 Stuart Knightley, David Duponchel, Franz Buchinger, Antonio Afonso |
| lodash.escaperegexp | MIT | Copyright jQuery Foundation and other contributors |
| lodash.groupby | MIT | Copyright jQuery Foundation and other contributors |
| lodash.isboolean | MIT | Copyright 2012-2016 The Dojo Foundation |
| lodash.isequal | MIT | Copyright JS Foundation and other contributors |
| lodash.isfunction | MIT | Copyright JS Foundation and other contributors |
| lodash.isnil | MIT | Copyright 2012-2016 The Dojo Foundation |
| lodash.isundefined | MIT | Copyright 2012-2015 The Dojo Foundation |
| lodash.uniq | MIT | Copyright jQuery Foundation and other contributors |
| md5.js | MIT | Copyright (c) 2016 Kirill Fomichev |
| miller-rabin | MIT | Copyright Fedor Indutny, 2014 |
| minimalistic-assert | ISC | Copyright 2015 Calvin Metcalf |
| minimalistic-crypto-utils | MIT | Copyright Fedor Indutny, 2017 |
| parse-asn1 | ISC | Copyright (c) 2017, crypto-browserify contributors |
| pbkdf2 | MIT | Copyright (c) 2014 Daniel Cousens |
| process | MIT | Copyright (c) 2013 Roman Shtylman |
| process-nextick-args | MIT | Copyright (c) 2015 Calvin Metcalf |
| public-encrypt | MIT | Copyright (c) 2017 Calvin Metcalf |
| randombytes | MIT | Copyright (c) 2017 crypto-browserify |
| randomfill | MIT | Copyright (c) 2017 crypto-browserify |
| readable-stream | MIT | Copyright Node.js contributors; Copyright Joyent, Inc. and other Node contributors |
| regenerator-runtime | MIT | Copyright (c) 2014-present, Facebook, Inc. |
| ripemd160 | MIT | Copyright (c) 2016 crypto-browserify |
| safe-buffer | MIT | Copyright (c) Feross Aboukhadijeh |
| safer-buffer | MIT | Copyright (c) 2018 Nikita Skovoroda |
| saxes | ISC | Louis-Dominique Dubeau |
| sha.js | MIT AND BSD-3-Clause | Copyright (c) 2013-2018 sha.js contributors |
| stream-browserify | MIT | Copyright (c) James Halliday |
| string_decoder | MIT | Copyright Node.js contributors |
| timers-browserify | MIT | Copyright (c) 2012 J. Ryan Stinnett |
| util | MIT | Copyright Joyent, Inc. and other Node contributors |
| util-deprecate | MIT | Copyright (c) 2014 Nathan Rajlich |
| uuid | MIT | Copyright (c) 2010-2020 Robert Kieffer and other contributors |
| xmlchars | MIT | Copyright Louis-Dominique Dubeau and contributors to xmlchars |

The license texts follow. For the MIT packages the text is the same as the ExcelJS text above, with the copyright holder given in the table.

MIT License (all packages marked MIT):

```
The MIT License (MIT)

Copyright (c) <the copyright holder named in the table above>

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in all
copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
SOFTWARE.
```

ISC License (inherits, browserify-sign, minimalistic-assert, parse-asn1, saxes). Text as published for `inherits`; each package carries its own copyright holder, given in the table:

```
The ISC License

Copyright (c) Isaac Z. Schlueter

Permission to use, copy, modify, and/or distribute this software for any
purpose with or without fee is hereby granted, provided that the above
copyright notice and this permission notice appear in all copies.

THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES WITH
REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF MERCHANTABILITY AND
FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR ANY SPECIAL, DIRECT,
INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES WHATSOEVER RESULTING FROM
LOSS OF USE, DATA OR PROFITS, WHETHER IN AN ACTION OF CONTRACT, NEGLIGENCE OR
OTHER TORTIOUS ACTION, ARISING OUT OF OR IN CONNECTION WITH THE USE OR
PERFORMANCE OF THIS SOFTWARE.
```

BSD-3-Clause License (ieee754; also the BSD-licensed portions of sha.js):

```
Copyright 2008 Fair Oaks Labs, Inc.

Redistribution and use in source and binary forms, with or without modification, are permitted provided that the following conditions are met:

1. Redistributions of source code must retain the above copyright notice, this list of conditions and the following disclaimer.

2. Redistributions in binary form must reproduce the above copyright notice, this list of conditions and the following disclaimer in the documentation and/or other materials provided with the distribution.

3. Neither the name of the copyright holder nor the names of its contributors may be used to endorse or promote products derived from this software without specific prior written permission.

THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
```

### Example data from the R packages
Eleven example workbooks (`Example08` to `Example18`) hold data copied from the example cores that ship with rbacon, clam, rplum and coffee (GPL, version 2 or later, by Maarten Blaauw and co-authors).

## Not bundled, used at run time

GUIsmores does not include the following R packages. They are installed from CRAN on the user's computer by `0_Check_R\0_CHECK_R.bat` and are used under their own licenses (GPL, version 2 or later, for the packages by Maarten Blaauw): rbacon, clam, rplum, coffee, rice, rintcal, and the helper packages openxlsx, data.table, coda and Rcpp. Base R is distributed under the GPL.
