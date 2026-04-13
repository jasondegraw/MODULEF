'BENCHMARK MODULEF NUMERO 4 :TEST DE THERMIQUE'
COURBES
     1                                 $ IMPRE 
     COURBE01(X,Y) = X**2 + (Y-1)**2 - .16 ;
FIN
'POIN                                                                '
     2     5                            $ IMPRE NPOINT  $
$   NOP   NOREF(NOP)     X(NOP).            Y(NOP).  $
     1       2         0.000000E+00     0.000000E+00
     2       2         0.000000E+00     0.600000E+00
     3       2         -.400000E+00     0.100000E+01
     4       2         -.100000E+01     0.100000E+01
     5       2         -.100000E+01     0.000000E+00
'LIGN                                                                '
     2     5                            $ IMPRE  NDLM   $
$   NOLIG NOELIG NEXTR1 NEXTR2 NOREFL NFFRON       RAISON $
       1      6      1      2      2      0     0.100000E+01
       2      6      3      2      1      1     0.100000E+01
       3      6      3      4      2      0     0.100000E+01
       4      9      4      5      2      0     0.100000E+01
       5      9      5      1      2      0     0.100000E+01
'TRIH                                                                '
     2     0     1     5     1          $ IMPRE NIVEAU NUDSD NBRELI NS1L
     1                                  $ NOLO
     2                                  $ NOLO
     3                                  $ NOLO
     4                                  $ NOLO
     5                                  $ NOLO
     1     0     1                      $ NCOMP NBRINT IOPT $
     5                                  $ COMPOSANTE $
'REGU'
     2     0     2                      $ IMPRE NIVEA1 NIVEA2
'RENC                                                                '
     2     2     1                      $ IMPRE NIVEA1 NIVEA2
'SAUV                                                                '
     2     1     0                      $ IMPRE NINOPO NTNOPO
 T4NOPO                                 $ NOM DU FICHIER
'FIN'
