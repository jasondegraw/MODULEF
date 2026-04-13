      SUBROUTINE IMPPON(M,XM,DM,NFSORT,NOMTAB,IA,LTAB)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : IMPRIMER LE CONTENU DU TABLEAU NOMTAB DU FICHIER POBA
C  ---    SUR L'UNITE NFSORT
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    NFSORT : UNITE LOGIQUE D'IMPRESSION DES RESULTATS
C    NOMTAB : NOM DU TABLEAU A IMPRIMER
C    LTAB   : LONGUEUR DU TABLEAU NOMTAB
C    IA     : ADRESSE DU TABLEAU NOMTAB DANS LE SUPER TABLEAU
C ......................................................................
C     PROGRAMMEUR : B. MULLER   INRIA SEPTEMBRE 1986
C ......................................................................
      CHARACTER*4 NOMTAB
      DOUBLE PRECISION DM(*)
      DIMENSION XM(*),M(*)
  100 FORMAT(//'  IMPRESSION DU TABLEAU  ',A4,/'  NOMBRE DE MOTS : '
     +          ,I6)
  102 FORMAT(5(/1X,12I6),/1X,2I6,/(6G13.5))
  103 FORMAT(/1X,2I6,/1X,(6G13.5))
  104 FORMAT(6G13.5)
  105 FORMAT(/1X,4I6,/1X,(6G13.5))
  106 FORMAT('  DIMENSION= ',I3,3X,' NB POLYNOMES = ',I3,3X,
     + ' NB POINTS INTEGRATION = ',I3/' INDICATEUR DE PRESENCE '/
     + 25X,' DES POIDS = ',I3/25X,' DES VALEURS DES POLYNOMES =',I3/25X,
     +  ' DES DERIVEES =',I3//)
  107 FORMAT(' POIDS DES POINTS D''INTEGRATIONS :'/,(6G13.5))
  108 FORMAT(//' LES VALEURS DES POLYNOMES AUX POINTS D INTEGRATION')
  110 FORMAT(' POINT NUMERO ',I6/(6G13.5))
  109 FORMAT(//' VALEUR DE LA DERIVEE DES POLYNOMES AUX POINTS',
     +      ' D''INTEGRATIONS ')
  111 FORMAT(// ' ADRESSE DE LA 1-ERE VARIABLE DE CHAQUE FACE :'
     + /1X,6I6,/1X,(6G13.5))
  112 FORMAT(//' LES COORDONNEES DES POINTS D INTEGRATION')
  113 FORMAT(' POINT NUMERO ',I6,3(G13.5))
C
       NTY   = IINFO('REEL2')
       CALL TYPMOT(NTY,NBREMO)
      IMPRIM = IINFO('I')
      WRITE(IMPRIM,100) NOMTAB,LTAB
      IF (NFSORT .NE. IMPRIM) WRITE(NFSORT,100) NOMTAB,LTAB
      IF (NOMTAB .EQ. '3T2I' .OR. NOMTAB .EQ. '2T25' .OR.
     +    NOMTAB .EQ. '2T30' ) THEN
       IA1 = IA + 1
      WRITE (NFSORT,103) (M(IA+J-1),J=1,2),(XM(IA1+J),J=1,(LTAB-2))
      ENDIF
      IF (     NOMTAB .EQ. '2P3D'      ) THEN
      IA1 = (IA + 1) /NBREMO
      WRITE (NFSORT,103)
     +  (M(IA+J-1),J=1,2),(DM(IA1+J),J=1,(LTAB-2)/NBREMO)
      ENDIF
      IF (NOMTAB .EQ. '3COQ' .OR. NOMTAB .EQ. 'POIB' .OR.
     +    NOMTAB .EQ. 'POIS' .OR. NOMTAB .EQ. 'PP2S' .OR.
     +    NOMTAB .EQ. 'DP2S' .OR. NOMTAB .EQ. 'VP2S' .OR.
     +    NOMTAB .EQ. 'PB2S' .OR. NOMTAB .EQ. 'DB2S' .OR.
     +    NOMTAB .EQ. 'DPQ1' ) THEN
      IA1 = (IA - 1) / NBREMO
      WRITE (NFSORT,104) (DM(IA1+J),J=1,LTAB/NBREMO)
      ENDIF
      IF (NOMTAB .EQ. '3T2P' .OR. NOMTAB .EQ. '3T1P' .OR.
     +    NOMTAB .EQ. '3T2V' .OR. NOMTAB .EQ. '3T2Q' .OR.
     +    NOMTAB .EQ. '2T2V' .OR. NOMTAB .EQ. '3T2D' .OR.
     +    NOMTAB .EQ. '2T2D' .OR. NOMTAB .EQ. '3T1D' .OR.
     +    NOMTAB .EQ. '3T1Q' .OR. NOMTAB .EQ. 'T2Q2' .OR.
     +    NOMTAB .EQ. '3T2F' .OR. NOMTAB .EQ. '2T1D' .OR.
     +    NOMTAB .EQ. '3T1F' ) THEN
       IA1 = IA -1
      WRITE (NFSORT,104) (XM(IA1+J),J=1,LTAB)
      ENDIF
      IF (NOMTAB .EQ. 'TEP1'.OR .NOMTAB .EQ. 'TEP2'
     +    .OR. NOMTAB .EQ. 'HEQ1'.OR .NOMTAB .EQ. 'PER1'
     +    .OR.NOMTAB .EQ. 'PER2') THEN
        IA1 = (IA + 4)/ NBREMO
        WRITE (NFSORT,105)
     +  (M(IA+J-1),J=1,4),(DM(IA1+J),J=1,(LTAB-2)/NBREMO)
      ENDIF
      IF (NOMTAB .EQ. '2P12' .OR. NOMTAB .EQ. '2P13' .OR.
     +    NOMTAB .EQ. '2P23' .OR. NOMTAB .EQ. '2P25' .OR.
     +    NOMTAB .EQ. '2P25' .OR. NOMTAB .EQ. '2Q13' .OR.
     +    NOMTAB .EQ. '2Q23' .OR. NOMTAB .EQ. '2Q25' .OR.
     +    NOMTAB .EQ. '3P13' .OR. NOMTAB .EQ. '3P23' .OR.
     +    NOMTAB .EQ. '3P25' .OR.
     +    NOMTAB .EQ. '3Q13' .OR. NOMTAB .EQ. '3Q23' .OR.
     +    NOMTAB .EQ. '3Q25' .OR.
     +    NOMTAB .EQ. '3R13' .OR. NOMTAB .EQ. '3R23' .OR.
     +    NOMTAB .EQ. '3R25'  ) THEN
        WRITE (NFSORT,106) (M(IA-1+I),I=1,6)
C
          NPI = M(IA + 2)
          IA1 = (IA + 5)/NBREMO
          IPOID = M(IA + 3)
          IF (IPOID .NE. 0)
     +        WRITE (NFSORT,107) (DM(IA1 + I) ,I = 1 ,NPI)
          IA1 = IA1 + NPI
          IPOLY = M(IA + 4)
          IF (IPOLY .NE. 0) THEN
             NBPOLY = M(IA + 1)
             WRITE(NFSORT,108)
             DO 10 J = 1 , NPI
               WRITE (NFSORT,110) J, (DM(IA1 + I) ,I = 1 ,NBPOLY)
               IA1 = IA1 + NBPOLY
   10        CONTINUE
          ENDIF
          IDPOLY = M(IA + 5)
          IF (IDPOLY .NE. 0) THEN
             LONG = M(IA) * NBPOLY
             WRITE(NFSORT,109)
             DO 20 J = 1 , NPI
               WRITE (NFSORT,110) J ,(DM(IA1 + I) ,I = 1 ,LONG)
               IA1 = IA1 + LONG
   20        CONTINUE
          ENDIF
                    LONG = M(IA)
             WRITE(NFSORT,112)
             DO 21 J = 1 , NPI
               WRITE (NFSORT,113) J ,(DM(IA1 + I) ,I = 1 ,LONG)
               IA1 = IA1 + LONG
   21        CONTINUE
       ENDIF
        IF(NOMTAB .EQ. '5F25' .OR.NOMTAB .EQ. '6F25' .OR.
     +     NOMTAB .EQ. '7F25') THEN
           IA1 = (IA + 6)/NBREMO
         WRITE (NFSORT,111)
     + (M(IA+J-1),J=1,6),(DM(IA1+J),J=1,(LTAB-2)/NBREMO)
         ENDIF
      END
