#!/usr/bin/env python3
"""Generate authoritative QR tables + known-good fixtures from segno (reference
encoder, ISO/IEC 18004 compliant). Output:
  - test/fixtures.sml : known-good matrices + Reed-Solomon codeword vectors
  - /tmp/qr_tables.sml : ECC block table + alignment-position table SML literals

This is a build-time tool; it is NOT vendored into the library and is run by a
human to produce the checked-in fixtures. The library itself is pure SML.
"""
import segno
from segno import encoder, consts

LEVELS = {'L': consts.ERROR_LEVEL_L, 'M': consts.ERROR_LEVEL_M,
          'Q': consts.ERROR_LEVEL_Q, 'H': consts.ERROR_LEVEL_H}
LEVEL_IDX = {'L': 0, 'M': 1, 'Q': 2, 'H': 3}

# --- capture data/EC codeword blocks via make_blocks spy ---
_orig_make_blocks = encoder.make_blocks
_capture = {}

def _spy(ec_infos, buff):
    db, eb = _orig_make_blocks(ec_infos, buff)
    _capture['data'] = [list(b) for b in db]
    _capture['ec'] = [list(b) for b in eb]
    return db, eb

encoder.make_blocks = _spy


def make(content, level, version=None):
    _capture.clear()
    q = segno.make(content, error=level.lower(), version=version,
                   boost_error=False, mask=None, micro=False)
    return q


def matrix_rows(q):
    return [''.join(str(b) for b in row) for row in q.matrix]


# ---------------------------------------------------------------------------
# Fixtures: (label, content, level, forced_version)
FIXTURES = [
    ('hello_q', 'HELLO WORLD', 'Q', 1),          # alphanumeric, classic Thonky example
    ('digits_m', '01234567', 'M', 1),            # numeric, ISO 18004 Annex I example
    ('url_m', 'https://github.com/sjqtentacles/sml-qrcode', 'M', None),  # byte, multi-block
    ('byte_h', 'Standard ML', 'H', None),        # byte mode, EC level H
    ('alpha_l', 'WWW.QRCODE.COM', 'L', None),    # alphanumeric, level L
    # version 5-Q: multiple EC blocks of DIFFERENT data sizes (15 & 16) -> the
    # hardest interleaving case. The content length (50 bytes) makes version 5
    # the *minimal* version at level Q, so it matches the auto-selecting encoder.
    ('multi_q', 'The quick brown fox jumps over the lazy dog. Pack!', 'Q', None),
    # version 7: first version with a version-information pattern.
    ('v7_m', 'Pure Standard ML QR generator: Reed-Solomon GF(256) plus the eight data-mask patterns, on MLton and Poly/ML.', 'M', 7),
]


def sml_bool_matrix(rows):
    lines = []
    for r in rows:
        lines.append('"' + r + '"')
    return '[\n      ' + ',\n      '.join(lines) + '\n    ]'


def int_list(xs):
    return '[' + ','.join(str(x) for x in xs) + ']'


def main():
    out = []
    out.append('(* fixtures.sml -- KNOWN-GOOD QR fixtures.\n')
    out.append('   Generated from segno %s (pure-Python ISO/IEC 18004 reference encoder)\n' % segno.__version__)
    out.append('   via tools/gen_fixtures.py. These are NOT invented: each matrix and codeword\n')
    out.append('   sequence is the exact output of an independent reference encoder, and the\n')
    out.append('   "01234567" v1-M and "HELLO WORLD" v1-Q cases are the canonical worked\n')
    out.append('   examples from ISO/IEC 18004 Annex I and the Thonky QR tutorial. *)\n\n')
    out.append('structure Fixtures =\nstruct\n')
    out.append('  (* Each fixture: label, content, ecLevel index (0=L 1=M 2=Q 3=H),\n')
    out.append('     version, mask chosen by the reference encoder, and the module matrix\n')
    out.append('     as a list of "0/1" strings (row-major, true = dark module). *)\n')
    out.append('  type fixture =\n')
    out.append('    { label : string, content : string, ec : int, version : int,\n')
    out.append('      mask : int, rows : string list }\n\n')

    fixtures_sml = []
    rs_sml = []
    for (label, content, level, ver) in FIXTURES:
        q = make(content, level, ver)
        rows = matrix_rows(q)
        data_blocks = _capture['data']
        ec_blocks = _capture['ec']
        fx = ('    { label = "%s", content = %s, ec = %d, version = %d,\n'
              '      mask = %d,\n      rows = %s }'
              % (label, sml_string(content), LEVEL_IDX[level], q.version,
                 q.mask, sml_bool_matrix(rows)))
        fixtures_sml.append(fx)
        # RS vectors: one per block
        for bi, (d, e) in enumerate(zip(data_blocks, ec_blocks)):
            rs_sml.append('    { label = "%s_blk%d", data = %s, ec = %s }'
                          % (label, bi, int_list(d), int_list(e)))

    out.append('  val fixtures : fixture list =\n  [\n')
    out.append(',\n'.join(fixtures_sml))
    out.append('\n  ]\n\n')

    # Mask-evaluation penalty (N1+N2+N3+N4) of each FINAL matrix, computed by the
    # reference encoder's penalty scorer -- a cross-check for our penalty fn, and
    # (together with the matrix match) evidence that mask SELECTION is correct.
    out.append('  (* Total mask-evaluation penalty (N1+N2+N3+N4) of each final\n')
    out.append('     matrix, per the reference encoder penalty scorer. *)\n')
    pen = []
    for (label, content, level, ver) in FIXTURES:
        q = make(content, level, ver)
        rows = [bytearray(int(c) for c in r) for r in matrix_rows(q)]
        w = len(rows)
        score = sum(encoder.mask_scores(rows, w, w))
        pen.append('    ("%s", %d)' % (label, score))
    out.append('  val maskPenalties : (string * int) list =\n  [\n')
    out.append(',\n'.join(pen))
    out.append('\n  ]\n\n')

    out.append('  (* Reed-Solomon over GF(256): data codewords -> EC codewords, per block,\n')
    out.append('     exactly as produced by the reference encoder. *)\n')
    out.append('  type rsvec = { label : string, data : int list, ec : int list }\n')
    out.append('  val rsVectors : rsvec list =\n  [\n')
    out.append(',\n'.join(rs_sml))
    out.append('\n  ]\n\n')

    # Generator polynomials (alpha-exponent form, sans leading term) for cross-check.
    out.append('  (* Reed-Solomon generator polynomials in alpha-exponent form (the\n')
    out.append('     non-leading coefficients), from the reference encoder GEN_POLY table. *)\n')
    out.append('  val genPolyExp : (int * int list) list =\n  [\n')
    gp = []
    for n in sorted(consts.GEN_POLY.keys()):
        gp.append('    (%d, %s)' % (n, int_list(list(consts.GEN_POLY[n]))))
    out.append(',\n'.join(gp))
    out.append('\n  ]\n\n')

    # GF log/exp cross check samples.
    out.append('  (* GF(256) antilog samples (exp[i] = alpha^i, primitive poly 0x11d). *)\n')
    exp_samples = [(i, consts.GALIOS_EXP[i]) for i in [0, 1, 2, 8, 87, 100, 200, 254, 255]]
    out.append('  val gfExpSamples : (int * int) list = [%s]\n'
               % ','.join('(%d,%d)' % (i, v) for (i, v) in exp_samples))
    log_samples = [(i, consts.GALIOS_LOG[i]) for i in [1, 2, 3, 100, 255]]
    out.append('  val gfLogSamples : (int * int) list = [%s]\n'
               % ','.join('(%d,%d)' % (i, v) for (i, v) in log_samples))

    out.append('end\n')

    with open('test/fixtures.sml', 'w') as f:
        f.write(''.join(out))

    # --- ECC + alignment + format/version tables for the implementation ---
    tab = []
    tab.append('(* generated table literals -- paste into qrcode.sml *)\n\n')
    # ECC table: for versions 1..40, levels L,M,Q,H -> (ecPerBlock, [dataCountPerBlock...])
    tab.append('  (* eccSpec: version 1..40 x level(0=L,1=M,2=Q,3=H) ->\n')
    tab.append('     (ecCodewordsPerBlock, list of data-codeword counts per block) *)\n')
    tab.append('  val eccSpecTable : ((int * int) * (int * int list)) list =\n  [')
    entries = []
    for v in range(1, 41):
        for lname in ['L', 'M', 'Q', 'H']:
            ecs = consts.ECC[v][LEVELS[lname]]
            ecper = ecs[0].num_total - ecs[0].num_data
            blocks = []
            for ec in ecs:
                blocks.extend([ec.num_data] * ec.num_blocks)
            entries.append('((%d,%d),(%d,%s))' % (v, LEVEL_IDX[lname], ecper, int_list(blocks)))
    tab.append('\n    ' + ',\n    '.join(entries))
    tab.append('\n  ]\n\n')
    # Alignment positions: versions 2..40
    tab.append('  val alignTable : (int * int list) list =\n  [')
    al = []
    for v in range(2, 41):
        pos = list(consts.ALIGNMENT_POS[v - 2])
        al.append('(%d,%s)' % (v, int_list(pos)))
    tab.append('\n    ' + ',\n    '.join(al))
    tab.append('\n  ]\n\n')
    # FORMAT_INFO / VERSION_INFO for cross-checking BCH (printed as comments)
    tab.append('(* FORMAT_INFO (index = mask + ecbits<<3; ecbits L=1 M=0 Q=3 H=2):\n')
    tab.append('   ' + ' '.join(str(x) for x in consts.FORMAT_INFO) + ' *)\n')
    tab.append('(* VERSION_INFO (version 7..40):\n')
    tab.append('   ' + ' '.join(str(x) for x in consts.VERSION_INFO) + ' *)\n')

    with open('/tmp/qr_tables.sml', 'w') as f:
        f.write(''.join(tab))

    print('wrote test/fixtures.sml and /tmp/qr_tables.sml')
    for (label, content, level, ver) in FIXTURES:
        q = make(content, level, ver)
        print('  %-10s ver=%2d ec=%s mask=%d mode=%s size=%dx%d'
              % (label, q.version, level, q.mask, q.mode,
                 len(q.matrix), len(q.matrix[0])))


def sml_string(s):
    out = '"'
    for ch in s:
        if ch == '"':
            out += '\\"'
        elif ch == '\\':
            out += '\\\\'
        else:
            out += ch
    return out + '"'


if __name__ == '__main__':
    main()
