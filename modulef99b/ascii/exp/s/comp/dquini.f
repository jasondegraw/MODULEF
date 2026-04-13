      SUBROUTINE DQUINI(NFOUT)
 100  FORMAT('$ CELLULE RECT. FIBRE QUINCONCE RESIN INCOMPRESSIBLE $',/,
     &       '!NOLIG1=A/HDIST+3',/,'!NOLIG2=(LX/2.-A)/HDIST+3',/,
     &       '!NOLIG3=(LY/2.-B)/HDIST+2',/,'!NOLIG4=B/HDIST+3',/,
     &       '!NOLIG5=A/HDIST+3',/,'!NOLIG6=(LX/2.-A)/HDIST+3',/,
     &       '!NOLIG7=(LY/2.-B)/HDIST+2',/,'!NOLIG8=B/HDIST+3',/,
     &       '!NOLIG9=INT(NOLIG1)+INT(NOLIG8)-1',/,'!NOLI10=NOLIG9',/,
     &       '!IMAX=INT(NOLIG2)+INT(NOLIG3)-1'  )
 200  FORMAT('COURBES',/,'  0                          $ IMPRE ',/,
     &       ' COURBE01(X,Y)= ',/,' (-X/A)**N+(-Y/B)**N-1.; ',/,
     &       ' COURBE10(X,Y)= ',/,
     &       ' ((X+LX/2.)/A)**N+((Y+LY/2.)/B)**N-1.; ',/,'FIN' )
 300  FORMAT('POINTS',/,'     0     8              $ IMPRE NPOINT  $',/,
     &       '$   NOP   NOREF(NOP)     X(NOP).            Y(NOP).  $',/,
     &       '     1       6          -LX/2.             -LY/2.     ',/,
     &       '     2       4          -LX/2.+A           -LY/2.     ',/,
     &       '     3       4          0.000000E+00       -LY/2.     ',/,
     &       '     4       1          0.000000E+00       -B         ',/,
     &       '     5       0          0.000000E+00    0.000000E+00  ',/,
     &       '     6       1         -A               0.000000E+00  ',/,
     &       '     7       5         -LX/2.           0.000000E+00  ',/,
     &       '     8       5         -LX/2.              -LY/2.+B   '  )
 400  FORMAT('LIGNES',/,'    0     10              $ IMPRE  NDLM   $',/,
     &       '$ NOLIG NOELIG NEXTR1 NEXTR2 NOREFL NFFRON  RAISON $',/,
     &       '    1   NOLIG1   1      2      4      0   0.100000E+01',/,
     &       '    2   NOLIG2   2      3      4      0   0.100000E+01',/,
     &       '    3   NOLIG3   3      4      0      0   0.100000E+01',/,
     &       '    4   NOLIG4   4      5      0      0   0.100000E+01',/,
     &       '    5   NOLIG5   5      6      0      0   0.100000E+01',/,
     &       '    6   NOLIG6   6      7      0      0   0.100000E+01',/,
     &       '    7   NOLIG7   7      8      5      0   0.100000E+01',/,
     &       '    8   NOLIG8   8      1      5      0   0.100000E+01',/,
     &       '    9   NOLIG9   2      8     10     10   0.100000E+01',/,
     &       '    10  NOLI10   6      4      1      1   0.100000E+01'  )
 500  FORMAT('TRIH_QUART_CERCLE_INFERIEUR',/,
     &       '    0    1    1    3    1    $ IMP NIV NUDSD NBLI NS1L',/,
     &       ' $ LISTE DES LIGNES DU CONTOUR :',/,
     &       '    1    9    8',/,
     &       '    1    0    1              $ NCOMP NBRINT IOPT $',/,
     &       '    3                        $ COMPOSANTE $',/,
     &       'QUACOU_QUART_RESINE',/,
     &       '    0    2    2    6    1    $ IMP NIV NUDSD NBLI NS1L',/,
     &       ' $ LISTE DES LIGNES DU CONTOUR :',/,
     &       '    2    3   10    6    7     9',/,
     &       ' IMAX         1              $ IMAX NQUAD' )
 600  FORMAT('RECOLLEMENT_DES_2_MAILLAGES_PRECEDENTS',/,
     &       '    0    1    2    3  0.10000E-02    1  ',
     &                               ' $ IMP NIV1 NIV2 NIV3 EPS IOPT',/,
     &       '    0    0                   $ NBNNF NBNNSD' )
 700  FORMAT('TRIH_QUART_CERCLE_INFERIEUR',/,
     &       '    0    4    1    3    1    $ IMP NIV NUDSD NBLI NS1L',/,
     &       ' $ LISTE DES LIGNES DU CONTOUR :',/,
     &       '    4    5    10',/,
     &       '    1    0     1             $ NCOMP NBRINT IOPT $',/,
     &       '    3                        $ COMPOSANTE $'  )
 800  FORMAT('RECOLLEMENT_DES_2_MAILLAGES_PRECEDENTS',/,
     &       '    0    3    4    5  0.10000E-02    1  ',
     &                               ' $ IMP NIV1 NIV2 NIV3 EPS IOPT',/,
     &       '    0    0                   $ NBNNF NBNNSD' )
 900  FORMAT('SYMD',/,
     &       '    0    5    6              $ IMPRE NIVEA1 NIVEA2',/,
     &       '    1    0                   $ NBNNF NBNNSD',/,
     &       '    4    2                   $ L NNF(L)',/,
     &       '    0.00000E+00  0.10000E+01  0.00000E+00  $ A. B. C.' )
 1000 FORMAT('RECOLLEMENT_DES_2_MAILLAGES_PRECEDENTS',/,
     &       '    0    5    6    7  0.10000E-02    1  ',
     &                               ' $ IMP NIV1 NIV2 NIV3 EPS IOPT',/,
     &       '    0    0                   $ NBNNF NBNNSD' )
 1100 FORMAT('SYMD',/,
     &       '    0    7    8              $ IMPRE NIVEA1 NIVEA2',/,
     &       '    1    0                   $ NBNNF NBNNSD',/,
     &       '    5    3                   $ L NNF(L)',/,
     &       '    0.10000E+01  0.00000E+00  0.00000E+00  $ A. B. C.' )
 1200 FORMAT('RECOLLEMENT_DES_2_MAILLAGES_PRECEDENTS',/,
     &       '    0    7    8    9  0.10000E-02    1  ',
     &                               ' $ IMP NIV1 NIV2 NIV3 EPS IOPT',/,
     &       '    1    0                   $ NBNNF NBNNSD',/,
     &       '   10    1                   $ L NNF(L)' )
 1300 FORMAT('TUER_LES_S.D.NOPO_DE_NIVEAU_1_2_3_4_5_6_7_8',/,
     &       '    0    8                   $ IMP NB DE SD NOPO EN MC',/,
     &       '    1    2    3    4    5    6   7   8  $ NIVEAU' )
 1400 FORMAT('RENC',/,
     &       '    0    9    1              $ IMPRE NIVEA1 NIVEA2' )
 1500 FORMAT('ADPOIN',/,
     &       '    0    9   10    0    0    $ IMP NIVE1 NIVE2 N1 ISET',/,
     &       '    1    1                   $ ISEQ NOESOM' )
 1600 FORMAT('RENC',/,
     &       '    0   10    2           $ IMPRE NIVEA1 NIVEA2' )
 1700 FORMAT('TUER_LES_S.D.NOPO_DE_NIVEAU_9_10',/,
     &       '    0    2                   $ IMP NB DE SD NOPO EN MC',/,
     &       '    9   10                   $ NIVEAU' )
 1800 FORMAT('SAUV',/,
     &       '    0     1     0            $ IMPRE NINOPO NTNOPO',/,
     &       ' SDNOPO                      $ NOM DU FICHIER',/,
     &       'SAUV',/,
     &       '    0     2     0            $ IMPRE NINOPO NTNOPO',/,
     &       ' SDNOPI                      $ NOM DU FICHIER',/,
     &       'FIN '  )
C
      WRITE(NFOUT,100)
      WRITE(NFOUT,200)
      WRITE(NFOUT,300)
      WRITE(NFOUT,400)
      WRITE(NFOUT,500)
      WRITE(NFOUT,600)
      WRITE(NFOUT,700)
      WRITE(NFOUT,800)
      WRITE(NFOUT,900)
      WRITE(NFOUT,1000)
      WRITE(NFOUT,1100)
      WRITE(NFOUT,1200)
      WRITE(NFOUT,1300)
      WRITE(NFOUT,1400)
      WRITE(NFOUT,1500)
      WRITE(NFOUT,1600)
      WRITE(NFOUT,1700)
      WRITE(NFOUT,1800)
      RETURN
      END
