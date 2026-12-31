# Third-party notices

Blood Jolt uses Katamari's integer, number-formatting, Unicode and regex
code. The [Katamari notices](../katamari/THIRD_PARTY_NOTICES.md) include
the Goose, QuickJS and Unicode licenses that accompany these sources.

## Embedded standard library

`src/comp/embedded_stdlib.blood` is generated from the Jolt standard library
via `scripts/gen_embedded_stdlib.bb`. See Jolt's [license](../jolt/LICENSE)
and [notice](../jolt/NOTICE).

## Native power function

The scalar power function in `native/pow.c` adapts the algorithm from
Blood 0.0.26 (`std/math/exp.blood`).

MIT License

Copyright (c) 2026 Anomaly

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
