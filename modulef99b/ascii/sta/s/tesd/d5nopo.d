'BENCHMARK MODULEF NUNERO 5 :DEFORMATION-CONTRAINTE PLANE DE LA FLECHE'
'POIN                                                                '
     2     6                            $ IMPRE NPOINT  $
$   NOP   NOREF(NOP)     X(NOP).            Y(NOP).  $
     1       1         0.000000E+00     0.000000E+00
     2       0         0.222222E+01     0.000000E+00
     3       2         0.222222E+01     0.200000E+01
     4       3         0.000000E+00     0.200000E+01
     5       0         0.444444E+01     0.000000E+00
     6       2         0.444444E+01     0.200000E+01
'MANU                                                                '
     2     0     4                      $ IMPRE NIVEAU NE
     3     1     1     2     4          $ TYPE NUDSD NS1 NS2 NS3
     0     0     1                      $ NFA1 NFA2 NFA3
     3     1     2     3     4          $ TYPE NUDSD NS1 NS2 NS3
     0     2     0                      $ NFA1 NFA2 NFA3
     3     1     2     5     3          $ TYPE NUDSD NS1 NS2 NS3
     0     0     0                      $ NFA1 NFA2 NFA3
     3     1     5     6     3          $ TYPE NUDSD NS1 NS2 NS3
     0     2     0                      $ NFA1 NFA2 NFA3
'RETR                                                                '
     2     0     1     2                $ IMPRE NIVEA1 NIVEA2 N
'TRAN                                                                '
     2     1     0                      $ IMPRE NIVEA1 NIVEA2
     2     0                            $ NBNNF NBNNSD
     1     0                            $ L NNF(L)
     3     2                            $ L NNF(L)
  0.44444E+01  0.00000E+00              $  X. Y.
'RECO                                                                '
    2    0    1    2  0.10000E-02    0  $ IMP NIV1 NIV2 NIV3 EPS IOPT
     1     0                            $ NBNNF NBNNSD
     3     1                            $ L NNF(L)
'TUER                                                                '
     2     2                            $ IMPRE  NOMBRE DE SD NOPO EN MC
     0                                  $ NIVEAU
     1                                  $ NIVEAU
'POIN                                                                '
     2     6                            $ IMPRE NPOINT  $
$   NOP   NOREF(NOP)     X(NOP).            Y(NOP).  $
     1       0         0.888888E+01     0.000000E+00
     2       0         0.100000E+02     0.000000E+00
     3       0         0.888888E+01     0.100000E+01
     4       0         0.100000E+02     0.100000E+01
     5       2         0.888888E+01     0.200000E+01
     6       2         0.100000E+02     0.200000E+01
'MANU                                                                '
     2     0     4                      $ IMPRE NIVEAU NE
     3     1     1     2     3          $ TYPE NUDSD NS1 NS2 NS3
     0     0     0                      $ NFA1 NFA2 NFA3
     3     1     2     4     3          $ TYPE NUDSD NS1 NS2 NS3
     0     0     0                      $ NFA1 NFA2 NFA3
     3     1     3     4     5          $ TYPE NUDSD NS1 NS2 NS3
     0     0     0                      $ NFA1 NFA2 NFA3
     3     1     4     6     5          $ TYPE NUDSD NS1 NS2 NS3
     0     2     0                      $ NFA1 NFA2 NFA3
'RECO                                                                '
    2    0    2    1  0.10000E-02    0  $ IMP NIV1 NIV2 NIV3 EPS IOPT
     0     0                            $ NBNNF NBNNSD
'SYMD                                                                '
     2     1     2                      $ IMPRE NIVEA1 NIVEA2
     0     0                            $ NBNNF NBNNSD
  0.00000E+00  0.10000E+01  0.00000E+00 $ A. B. C.
'RECO                                                                '
    2    1    2    0  0.10000E-02    0  $ IMP NIV1 NIV2 NIV3 EPS IOPT
     0     0                            $ NBNNF NBNNSD
'SYMD                                                                '
     2     0     1                      $ IMPRE NIVEA1 NIVEA2
     1     0                            $ NBNNF NBNNSD
     1     3                            $ L NNF(L)
  0.10000E+01  0.00000E+00 -0.10000E+02 $ A. B. C.
'RECO                                                                '
    2    0    1    2  0.10000E-02    0  $ IMP NIV1 NIV2 NIV3 EPS IOPT
     0     0                            $ NBNNF NBNNSD
'ADPO                                                                '
     2     2     1     1     0          $ IMPRE NIVEA1 NIVEA2 N1 ISET
     0     1                            $ ISEQ NOESOM
'RENC                                                                '
     2     1     0                      $ IMPRE NIVEA1 NIVEA2
'SAUV                                                                '
     2     0     0                      $ IMPRE NINOPO NTNOPO
 T5NOPO                                 $ NOM DU FICHIER
'FIN                                                                 '
