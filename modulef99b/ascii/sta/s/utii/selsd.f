      SUBROUTINE SELSD(ISELSD,LSSD,NUFAC,*)
C ======================================================================
C BUT : VOIRE SI UNE FACE ES SELECTIONNEE POUR ETRE DESSINEE
C ======================================================================
C ENTREE :
C    ISELSD  :
C     ISELSD(1) = 0  --> TOUS LES SD
C               > 0  -->  NOMBRE DE NUMERO DE SD A DESSINER
C                : ALORS :
C     ISELSD(2:ISELSD(1)+1) NUMERO DES SD A DESSINER
C     GEO4
C     IPF : NUMERO DE LA FACE DANS GEO4
C
C RETOUR NORMAL SI ELLE DOIT ETRE DESSINEE
C RETOUR *1 SINON
C ======================================================================
C PROGRAMMEUR : A.GOLGOLAB INRIA 1988
C ======================================================================
C
      INTEGER ISELSD(*),LSSD(2,*)
C
C
      IF ( ISELSD(1) .EQ. 0 ) RETURN
      ISELF = ISELSD(1)
C
      NSD1 = LSSD(1,NUFAC)
      NSD2 = LSSD(2,NUFAC)
C
      DO 1 I = 2 , ISELF+1
         IF ( ISELSD(I) .EQ. NSD1 .OR. ISELSD(I) .EQ. NSD2 ) RETURN
    1 CONTINUE
C
      RETURN 1
C
      END
