      SUBROUTINE MAXTAM(M,IAMAX,LMAX)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     ALLOCATION DYNAMIQUE
C     RETOURNER L'ADRESSE ET LA LONGUEUR D'UN TABLEAU DE TAILLE MAXIMALE
C
C PARAMETRES :
C     M      : SUPER-TABLEAU
C     IAMAX  : EN SORTIE, INDICE DU TABLEAU DANS LE SUPER-TABLEAU
C     LMAX   : EN SORTIE, LONGUEUR DU TABLEAU
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F. HECHT - INRIA - AVRIL 86
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION M(*)
      DATA IDEBUT/5/
      NNN = LIBINQ('A')
      LM=M(1)
      LMAX=0
      IAMAX=0
      IA=0
      IB=IDEBUT
   10 IF(IA.GE.IB) GOTO 1000
      IA=IB
      IF(IA.GT.LM) GOTO 100
      IB=M(IA)
      IF(IB.GT.0)GOTO 10
      IB=-IB
      LG=IB-IA-16
      IF(LMAX.GE.LG) GOTO 10
      LMAX=LG
      IAMAX=IA+1
      GOTO 10
  100 IF(IA.NE.LM+1) GOTO 1000
      IF(NNN.GT.1) WRITE(IINFO('I'),10000)M(4),LMAX,IAMAX
10000 FORMAT(' MAXTAM:                          '
     +       ,A4,21X,I9,1X,I9)
C     FIN NORMAL
      RETURN
 1000 WRITE(IINFO('I'),10010)
10010 FORMAT(1X,6('.ERREUR ALDY.')//' MAXTAM: PB DE POINTEUR')
      CALL IMALDY(M)
      CALL ARRET(86)
      STOP
      END
