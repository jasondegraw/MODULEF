'BENCHMARK MODULEF NUMERO 6 :NAVIER STOKES DANS UNE CAVITE CARREE'
'POIN                                                                '
     4     4                            $ IMPRE NPOINT  $
$   NOP   NOREF(NOP)     X(NOP).            Y(NOP).  $
     1       1         0.000000E+00     0.000000E+00
     2       1         0.100000E+01     0.000000E+00
     3       2         0.100000E+01     0.100000E+01
     4       2         0.000000E+00     0.100000E+01
'LIGN                                                                '
     4     4                            $ IMPRE  NDLM   $
$   NOLIG NOELIG NEXTR1 NEXTR2 NOREFL NFFRON       RAISON $
       1      5      1      2      1      0     0.100000E+01
       2      5      2      3      1      0     0.100000E+01
       3      5      3      4      2      0     0.100000E+01
       4      5      4      1      1      0     0.100000E+01
'QUAC                                                                '
     5     1     1     4     1          $ IMPRE NIVEAU NUDSD NBRELI NS1L
     1                                  $ NOLO
     2                                  $ NOLO
     3                                  $ NOLO
     4                                  $ NOLO
     5     1                            $ IMAX NQUAD
'RETR                                                                '
     5     1     2     2                $ IMPRE NIVEA1 NIVEA2 N
'ADPO                                                                '
     5     2     3     1     0          $ IMPRE NIVEA1 NIVEA2 N1 ISET
     1     1                            $ ISEQ NOESOM
'RENC                                                              '
     2     3     1                      $ IMPRE NIVEA1 NIVEA2
'SAUV                                                                '
     3     1     0                      $ IMPRE NINOPO NTNOPO
 T6NOPO                                  $ NOM DU FICHIER
'FIN                                                                 '
