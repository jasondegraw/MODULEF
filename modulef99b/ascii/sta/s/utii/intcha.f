      SUBROUTINE INTCHA(ICAR,CAR,NBCAR)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : DECODER LA CHAINE DE CARACTERES ECRITE DANS LE TABLEAU
C     ENTIER ICAR POUR LA COPIE DANS LA CHAINE DE CARACTERES CAR
C     LE TABLEAU ICAR A ETE CODE PAR LE S.P CHAINT
C
C     IN : ICAR
C     OUT: CAR*(NBCAR)  AVEC NBCAR<LEN(CAR)
C     NBCAR = NB DE CARACTERES UTILISER DANS CAR
C
C     REMARQUE LA LONGUEUR DE LA CHAINE EST STOKEE DANS ICAR
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F. HECHT - INRIA - AVRIL 86
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*(*) CAR,BUF*80
      INTEGER ICAR(*)
      LCAR=LEN(CAR)
      WRITE (BUF(1:4),'(A4)') ICAR(1)
C -- -32 POUR UN BUG SUR SUN CRAY SILICON SI 10 CHARACTER 
C --    ON SAUTE LES CONTROLS EN ASCII 
      LCOP=ICHAR(BUF(1:1))-32
      WRITE (BUF(5:80),'(19A4)') (ICAR(I),I=2,(LCOP+4)/4)
      NBCAR=MIN(LCAR,LCOP)
      CAR=BUF(2:80)
      END
