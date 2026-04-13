      SUBROUTINE PRALLT (M,IMPRE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     ALLOCATION DYNAMIQUE - IMPRIMER TOUS LES TABLEAUX
C
C PARAMETRES :
C     M      : SUPER-TABLEAU
C     IMPRE  : TAUX D'IMPRESSION
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F. HECHT - INRIA - AVRIL 86
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*256 NOM
      DIMENSION M(*)
      DATA IDEBUT/5/
      LM=M(1)
C      IMP=IABS(IMPRE)     OPTIM
      WRITE(IINFO('I'),10001)
      IA=0
      IB=-IDEBUT
    5 IB=-IB
   10 IF(IA.GE.IB) GOTO 300
      IA=IB
      IF(IA.GT.LM) GOTO 100
      IB=M(IA)
      IF(IB.GT.0) GOTO 20
C          LIBRE
      GOTO 5
   20 CALL ZALDY6 (M,IA,NBC,NOM,ITYPE,LONG,IADRES)
      CALL PRTAB0 (M(IADRES),M(IADRES),M(IADRES),NOM(1:NBC)
     +            ,LONG,ITYPE,IADRES,IMPRE)
      GOTO 10
  100 IF(IA.NE.LM+1) GOTO 300
      WRITE(IINFO('I'),9995)
 9995 FORMAT(//' FIN DE L IMPRESSION DES TABLEAUX '//)
      RETURN
  300 CONTINUE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C               ERREUR
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      WRITE(IINFO('I'),9997)
      WRITE(IINFO('I'),9996)
      CALL ARRET(86)
      STOP
10001 FORMAT (/1X,67(1H+),/1X,10(1H+),8X,
     +'DUMP  DE L ALLOCATION DYNAMIQUE',8X,10(1H+)/1X,67(1H+))
 9997 FORMAT (1X,68(1H-))
 9996 FORMAT (1X,' ERREUR DANS LES POINTEURS (IL Y A CERTAINEMENT',
     +' UN DEPASSEMENT DE LONGUEUR D UN TABLEAU '/
     +' STOP DANS LE SOUS PROGRAMME: IMPTAB')
      END
