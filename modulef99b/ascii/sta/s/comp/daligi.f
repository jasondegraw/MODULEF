      SUBROUTINE DALIGI(NFOUT)
 100  FORMAT('$      CELLULE RECTANGULAIRE RESINE INCOMPRESSIBLE  $',/,
     &       '!NOLIG1=(LX/2.)/HDIST+2',/,'!NOLIG2=(LY/2.-B)/HDIST+3',/,
     &       '!NOLIG3=B/HDIST+2',/,'!NOLIG4=A/HDIST+2',/,
     &       '!NOLIG5=NOLIG2',/,'!NOLIG6=(LY/2.)/HDIST+2',/,
     &       '!NOLIG7=INT(NOLIG1)+INT(NOLIG6)-1' )
 200  FORMAT('COURBES',/,'  0                          $ IMPRE ',/,
     &       'COURBE01(X,Y)= ',/,' (-X/A)**N+(-Y/B)**N-1.;',/,'FIN' )
 300  FORMAT('POINTS',/,'     0     6              $ IMPRE NPOINT  $',/,
     &       '$   NOP   NOREF(NOP)     X(NOP).            Y(NOP).  $',/,
     &       '     1       6          -LX/2.             -LY/2.     ',/,
     &       '     2       4         0.000000E+00        -LY/2.     ',/,
     &       '     3       1         0.000000E+00        -B         ',/,
     &       '     4       0         0.000000E+00     0.000000E+00  ',/,
     &       '     5       1         -A               0.000000E+00  ',/,
     &       '     6       5         -LX/2.           0.000000E+00  ' )
 400  FORMAT('LIGNES',/,'    0     7               $ IMPRE  NDLM   $',/,
     &       '$ NOLIG NOELIG NEXTR1 NEXTR2 NOREFL NFFRON  RAISON $',/,
     &       '    1   NOLIG1   1      2      4      0   0.100000E+01',/,
     &       '    2   NOLIG2   2      3      0      0   0.750000E+00',/,
     &       '    3   NOLIG3   3      4      0      0   0.125000E+01',/,
     &       '    4   NOLIG4   4      5      0      0   0.750000E+00',/,
     &       '    5   NOLIG5   5      6      0      0   0.125000E+01',/,
     &       '    6   NOLIG6   6      1      5      0   0.100000E+01',/,
     &       '    7   NOLIG7   5      3      1      1   0.100000E+01' )
 500  FORMAT('QUACOU',/,
     &       '    0    1    2    5    1    $ IMP NIV NUDSD NBLI NS1L',/,
     &       ' $ LISTE DES LIGNES DU CONTOUR :',/,
     &       '    2    7    5    6    1',/,
     &       '    NOLIG2      1            $ IMAX NQUAD',/,
     &       'TRIH',/,
     &       '    0    2    1    3    1    $ IMP NIV NUDSD NBLI NS1L',/,
     &       '$ LISTE DES LIGNES DU CONTOUR :',/,
     &       '    3    4    7',/,
     &       '    1    0    1              $ NCOMP NBRINT IOPT $',/,
     &       '    3                        $ COMPOSANTE $')
 600  FORMAT('RECOLLEMENT_DES_2_MAILLAGES_PRECEDENTS',/,
     &       '    0    1    2    3  0.10000E-02    1  ',
     &                               ' $ IMP NIV1 NIV2 NIV3 EPS IOPT',/,
     &       '    0    0                   $ NBNNF NBNNSD' )
 700  FORMAT('SYMD',/,
     &       '    0    3    4              $ IMPRE NIVEA1 NIVEA2',/,
     &       '    1    0                   $ NBNNF NBNNSD',/,
     &       '    4    2                   $ L NNF(L)',/,
     &       '    0.00000E+00  0.10000E+01  0.00000E+00   $ A. B. C.' )
 800  FORMAT('RECOLLEMENT_DES_2_MAILLAGES_PRECEDENTS',/,
     &       '    0    3    4    5  0.10000E-02    1 ',
     &                               ' $ IMP NIV1 NIV2 NIV3 EPS IOPT',/,
     &       '    0    0                   $ NBNNF NBNNSD' )
 900  FORMAT('SYMD',/,
     &       '    0    5    6              $ IMPRE NIVEA1 NIVEA2',/,
     &       '    1    0                   $ NBNNF NBNNSD',/,
     &       '    5    3                   $ L NNF(L)',/,
     &       '    0.10000E+01  0.00000E+00  0.00000E+00   $ A. B. C.' )
 1000 FORMAT('RECOLLEMENT_DES_2_MAILLAGES_PRECEDENTS',/,
     &       '    0    5    6    7  0.10000E-02    1  ',
     &                               ' $ IMP NIV1 NIV2 NIV3 EPS IOPT',/,
     &       '    0    0                   $ NBNNF NBNNSD' )
 1100 FORMAT('TUER_LES_S.D.NOPO_DE_NIVEAU_1_2_3_4_5_6',/,
     &       '    0    6                   $ IMP NB DE SD NOPO EN MC',/,
     &       '    1    2    3    4    5    6    $ NIVEAU' )
 1200 FORMAT('RENC',/,
     &       '    0    7    1              $ IMPRE NIVEA1 NIVEA2' )
 1300 FORMAT('ADPOIN',/,
     &       '    0    7    8    0    0    $ IMP NIVE1 NIVE2 N1 ISET',/,
     &       '    1    1                   $ ISEQ NOESOM' )
 1400 FORMAT('RENC',/,
     &       '    0    8    2           $ IMPRE NIVEA1 NIVEA2' )
 1500 FORMAT('TUER_LES_S.D.NOPO_DE_NIVEAU_7_8',/,
     &       '    0    2                   $ IMP NB DE SD NOPO EN MC',/,
     &       '    7    8                   $ NIVEAU' )
 1600 FORMAT('SAUV',/,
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
      RETURN
      END
