      SUBROUTINE IMNOP2(NOP2)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  IMRESSION DU TABLEAU 2 DE LA SD NOPO
C  ---
C  ...................................................................
      DIMENSION NOP2(*)
      CHARACTER*11 TEXTE
C
      IMPRIM = IINFO('I')
C
      NCOPNP = NOP2( 4  )
      NE     = NOP2( 5  )
      NOE    = NOP2( 15 )
      NP     = NOP2( 22 )
      NTY    = NOP2( 23 )
      NTACOO = NOP2( 27 )
C
      CALL TYPCLA(NTY,NM1,NM2)
      WRITE (IMPRIM,1020) (NOP2(I),I=1,3)
      IF (NCOPNP .EQ. 1) WRITE (IMPRIM,1251) NOP2(4)
      IF (NCOPNP .NE. 1) WRITE (IMPRIM,1252) NOP2(4)
      WRITE (IMPRIM,1253) NE
      IF ( NOP2(6)  .NE. 0 ) WRITE(IMPRIM,1201) NOP2(6)
      IF ( NOP2(7)  .NE. 0 ) WRITE(IMPRIM,1202) NOP2(7)
      IF ( NOP2(8)  .NE. 0 ) WRITE(IMPRIM,1203) NOP2(8)
      IF ( NOP2(9)  .NE. 0 ) WRITE(IMPRIM,1204) NOP2(9)
      IF ( NOP2(10) .NE. 0 ) WRITE(IMPRIM,1205) NOP2(10)
      IF ( NOP2(11) .NE. 0 ) WRITE(IMPRIM,1206) NOP2(11)
      IF ( NOP2(12) .NE. 0 ) WRITE(IMPRIM,1207) NOP2(12)
      IF ( NOP2(13) .NE. 0 ) WRITE(IMPRIM,1208) NOP2(13)
      WRITE (IMPRIM,1209) (NOP2(I),I=14,16)
      NBNINT = 0
      DO 10 I=17,21
         NBNINT = NBNINT + NOP2( I )
   10 CONTINUE
      IF (NBNINT .EQ. 0) GO TO 15
      WRITE (IMPRIM,1216)
      IF ( NOP2(17) .NE. 0 ) WRITE(IMPRIM,1210) NOP2(17)
      IF ( NOP2(18) .NE. 0 ) WRITE(IMPRIM,1211) NOP2(18)
      IF ( NOP2(19) .NE. 0 ) WRITE(IMPRIM,1212) NOP2(19)
      IF ( NOP2(20) .NE. 0 ) WRITE(IMPRIM,1213) NOP2(20)
      IF ( NOP2(21) .NE. 0 ) WRITE(IMPRIM,1214) NOP2(21)
   15 CONTINUE
      IF (NCOPNP .EQ. 0 .OR. NOE .NE. NP) WRITE (IMPRIM,1215) NP
      WRITE (IMPRIM,1217) NM1,NM2
      WRITE (IMPRIM,1021 ) (NOP2(I),I=24,26)
      IF (NTACOO .LE. 1) GO TO 16
      IF (NTACOO .GE. 3) GO TO 17
      WRITE (IMPRIM,1023) NTACOO
      GO TO 18
   16 CONTINUE
      WRITE (IMPRIM,1022) NTACOO
      GO TO 18
   17 CONTINUE
      WRITE (IMPRIM,1024) NTACOO
   18 CONTINUE
C
C1020 FORMAT(/' TABLE  N O P 2 '/1X,14('-')/                            #GB
C    +       ' MESH CHARACTERISTICS : '//                               #GB
C    +       ' SPACE DIMENSION                        (NDIM ) : ',I6/   #GB
C    +       ' MAXIMUM NUMBER OF REFERENCES           (NDSR ) : ',I6/   #GB
C    +       ' MAXIMUM NUMBER OF SUB-DOMAINS          (NDSD ) : ',I6)   #GB
C1251 FORMAT(' NODES AND POINTS COINCIDE             (NCOPNP) : ',I6)   #GB
C1252 FORMAT(' NODES AND POINTS DO NOT COINCIDE      (NCOPNP) : ',I6)   #GB
C1253 FORMAT(' NUMBER OF ELEMENTS IN THE MESH         (NE   ) : ',I6)   #GB
C1201 FORMAT(' NUMBER OF POINTS                       (NEPO ) : ',I6)   #GB
C1202 FORMAT(' NUMBER OF SEGMENTS                     (NSEG ) : ',I6)   #GB
C1203 FORMAT(' NUMBER OF TRIANGLES                    (NTRI ) : ',I6)   #GB
C1204 FORMAT(' NUMBER OF QUADRANGLES                  (NQUA ) : ',I6)   #GB
C1205 FORMAT(' NUMBER OF TETRAHEDRA                   (NTET ) : ',I6)   #GB
C1206 FORMAT(' NUMBER OF PENTAHEDRA                   (NPENT) : ',I6)   #GB
C1207 FORMAT(' NUMBER OF HEXAHEDRA                    (NHEX ) : ',I6)   #GB
C1208 FORMAT(' NUMBER OF SUPER-ELEMENTS               (NSUP ) : ',I6)   #GB
C1209 FORMAT(' NUMBER OF BOUNDARY ELEMENTS            (NEF  ) : ',I6/   #GB
C    +       ' NUMBER OF NODES                        (NOE  ) : ',I6/   #GB
C    +       ' NUMBER OF NODES PER SEGMENT (NO EXTREMITIES)   : ',I6)   #GB
C1216 FORMAT(' NUMBER OF INTERNAL NODES     : ')                        #GB
C1210 FORMAT(' AT EACH TRIANGLE                       (ISET ) : ',I6)   #GB
C1211 FORMAT(' AT EACH QUADRILATERAL                  (ISEQ ) : ',I6)   #GB
C1212 FORMAT(' AT EACH TETRAHEDRON                    (ISETE) : ',I6)   #GB
C1213 FORMAT(' AT EACH PENTAHEDRON                    (ISEPE) : ',I6)   #GB
C1214 FORMAT(' AT EACH HEXAHEDRON                     (ISEHE) : ',I6)   #GB
C1215 FORMAT(' NUMBER OF POINTS                        (NP  ) : ',I6)   #GB
C1217 FORMAT(' TYPE OF COORDINATE VALUES             (NTYCOO) : ',2A4)  #GB
C1021 FORMAT(' MAX DIFFERENCE +1 BETWEEN 2 NODES OF AN ELEMENT :',I6/   #GB
C    +       ' NUMBER OF COARSE ELEMENTS             (NBEGM ) : ',I6/   #GB
C    +       ' NUMBER OF WORDS IN ARRAY NOP5         (LNOP5 ) : ',I6)   #GB
C1022 FORMAT(' REFERENCE AXIS    X,Y,Z               (NTACOO) : ',I6)   #GB
C1023 FORMAT(' REFERENCE AXIS    R,TETA,Z            (NTACOO) : ',I6)   #GB
C1024 FORMAT(' REFERENCE AXIS    R,TETA,PHI          (NTACOO) : ',I6)   #GB
C
 1020 FORMAT(/' TABLEAU  N O P 2 '/1X,16('-')/                          #F
     +       ' CARACTERISTIQUES DU MAILLAGE : '//                       #F
     +       ' DIMENSION DE L''ESPACE                  (NDIM ) : ',I6/  #F
     +       ' MAXIMUM DES NUMEROS DE REFERENCE       (NDSR ) : ',I6/   #F
     +       ' MAXIMUM DES NUMEROS DE SOUS-DOMAINE    (NDSD ) : ',I6)   #F
 1251 FORMAT(' NOEUDS ET POINTS COINCIDENT PARTOUT   (NCOPNP) : ',I6)   #F
 1252 FORMAT(' NOEUDS ET POINTS NE COINCIDENT PAS    (NCOPNP) : ',I6)   #F
 1253 FORMAT(' NOMBRE D''ELEMENTS DU MAILLAGE          (NE   ) : ',I6)  #F
 1201 FORMAT(' NOMBRE DE POINTS                       (NEPO ) : ',I6)   #F
 1202 FORMAT(' NOMBRE DE SEGMENTS                     (NSEG ) : ',I6)   #F
 1203 FORMAT(' NOMBRE DE TRIANGLES                    (NTRI ) : ',I6)   #F
 1204 FORMAT(' NOMBRE DE QUADRANGLES                  (NQUA ) : ',I6)   #F
 1205 FORMAT(' NOMBRE DE TETRAEDRES                   (NTET ) : ',I6)   #F
 1206 FORMAT(' NOMBRE DE PENTAEDRES                   (NPENT) : ',I6)   #F
 1207 FORMAT(' NOMBRE DE HEXAEDRES                    (NHEX ) : ',I6)   #F
 1208 FORMAT(' NOMBRE DE SUPER-ELEMENTS               (NSUP ) : ',I6)   #F
 1209 FORMAT(' NOMBRE D''ELEMENTS FRONTALIERS          (NEF  ) : ',I6/  #F
     +       ' NOMBRE DE NOEUDS                       (NOE  ) : ',I6/   #F
     +       ' NOMBRE DE NOEUDS PAR SEGMENT (HORS EXTREMITES) : ',I6)   #F
 1216 FORMAT(' NOMBRE DE NOEUDS INTERNES    : ')                        #F
 1210 FORMAT(' A CHAQUE TRIANGLE                      (ISET ) : ',I6)   #F
 1211 FORMAT(' A CHAQUE QUADRANGLE                    (ISEQ ) : ',I6)   #F
 1212 FORMAT(' A CHAQUE TETRAEDRE                     (ISETE) : ',I6)   #F
 1213 FORMAT(' A CHAQUE PENTAEDRE                     (ISEPE) : ',I6)   #F
 1214 FORMAT(' A CHAQUE HEXAEDRE                      (ISEHE) : ',I6)   #F
 1215 FORMAT(' NOMBRE DE POINTS                        (NP  ) : ',I6)   #F
 1217 FORMAT(' TYPE DES VALEURS DES COORDONNEES      (NTYCOO) : ',2A4)  #F
 1021 FORMAT(' DIFFERENCE MAX + 1 ENTRE 2 NOEUDS D''UN ELEMENT : ',I6/  #F
     +       ' NOMBRE D''ELEMENTS GROSSIERS           (NBEGM ) : ',I6/  #F
     +       ' NOMBRE DE MOTS DU TABLEAU NOP5        (LNOP5 ) : ',I6)   #F
 1022 FORMAT(' AXES DE REFERENCE X,Y,Z               (NTACOO) : ',I6)   #F
 1023 FORMAT(' AXES DE REFERENCE R,TETA,Z            (NTACOO) : ',I6)   #F
 1024 FORMAT(' AXES DE REFERENCE R,TETA,PHI          (NTACOO) : ',I6)   #F
C
      END
