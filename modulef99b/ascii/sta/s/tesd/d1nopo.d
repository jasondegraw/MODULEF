'BENCHMARK MODULEF NUMERO 1 : RESOLUTION D UN PROBLEME THERMIQUE '
'POIN                                                                '
     2     4                            $ IMPRE NPOINT  $
$   NOP   NOREF(NOP)     X(NOP).            Y(NOP).  $
     1       2         0.000000E+00     0.100000E+01
     2       2         0.600000E+00     0.100000E+01
     3       1         0.600000E+00     0.200000E+01
     4       1         0.000000E+00     0.200000E+01
'LIGN                                                                '
     1     4                            $ IMPRE  NDLM   $
$   NOLIG NOELIG NEXTR1 NEXTR2 NOREFL NFFRON       RAISON $
       1      4      1      2      2      0     0.100000E+01
       2      6      2      3      2      0     0.100000E+01
       3      4      3      4      1      0     0.100000E+01
       4      6      4      1      3      0     0.100000E+01
'QUAC                                                                '
     1     1     1     4    1          $ IMPRE NIVEAU NUDSD NBRELI NS1L
 $ LISTE DES LIGNES DU CONTOUR :
     1   2   3   4
     4     0                            $ IMAX NQUAD
'SYMD                                                                '
     1     1     4                      $ IMPRE NIVEA1 NIVEA2
     0     0                            $ NBNNF NBNNSD
  0.00000E+00  0.10000E+01 -0.10000E+01 $ A. B. C.
'ADPO '
   1 4 5 1 0 0 1
'RENC                                                                '
     1     5     3                      $ IMPRE NIVEA1 NIVEA2
'SAUV                                                                '
     1     3     0                      $ IMPRE NINOPO NTNOPO
 T1NOPO                                 $ NOM DU FICHIER
'F                                                                   '
