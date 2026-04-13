      SUBROUTINE IMALDY(M)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :    ALLOCATION DYNAMIQUE - LISTER LES TABLEAUX
C  ---
C  PARAMETRE : LE SUPER-TABLEAU
C  ---------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F. HECHT - INRIA - AVRIL 86
C  ...................................................................
      CHARACTER*256 NOM
      DIMENSION M(*)
      DATA IDEBUT/5/

C
      LM = M(1)
      IMPRIM = IINFO('I')
      WRITE(IMPRIM,1001)
      WRITE(IMPRIM,1000) M(4),M(2)
      IA = 0
      IB = -IDEBUT
    5 IB = -IB
   10 IF(IA.GE.IB) GOTO 300
         IA = IB
         IF(IA.GT.LM) GOTO 100
         IB = M(IA)
         IF(IB.GT.0) GOTO 20
C          LIBRE
         WRITE(IMPRIM,9999)IA,-IB-IA-1
         GOTO 5
   20    CALL ZALDY6 (M,IA,NBC,NOM,ITYPE,LONG,IADRES)
   30    IBIA1=IB-IA-1
         WRITE(IMPRIM,9998) ITYPE,LONG,IADRES,IA,IBIA1,
     +                      (NOM(KK:KK),KK=1,NBC)
      GOTO 10
  100 IF(IA.NE.LM+1) GOTO 300
      WRITE(IMPRIM,9997)
      WRITE(IMPRIM,9995)
      RETURN
  300 CONTINUE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C               ERREUR
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      WRITE(IMPRIM,9997)
      WRITE(IMPRIM,9996)
      CALL ARRET(86)
      STOP
C
C1001 FORMAT (/1X,67(1H+),/1X,10(1H+),11X,                              #GB
C    +'OUTPUT DYNAMIC ALLOCATION',11X,10(1H+)/1X,67(1H+))               #GB
C1000 FORMAT (                                                          #GB
C    +/' LONGUEUR IS THE NUMBER OF WORDS REQUESTED'                     #GB
C    +/' ADRESSE IS THE RETURN ADDRESS'                                 #GB
C    +/' IAMARQUE IS THE ADDRESS OF THE ARRAY DESCRIBER',A4             #GB
C    +/' NB  MOTS IS THE NUMBER OF WORDS ACTUALLY USED'                 #GB
C    +/' THE LAST WORDS USED IN THE SUPER ARRAY IS :'                   #GB
C    +,I12//1X,68(1H-)/1X,                                              #GB
C    +'| SPACE    | TYPE | LONGUEUR | ADRESSE  | IAMARQUE |',           #GB
C    +' NB  MOTS | NOM  ',/,1X,68(1H-))                                 #GB
C9999 FORMAT (1X,'| FREE     | .... | ........ | ........ |'            #GB
C    +,1X,I8,' | ',I8,' |  ....')                                       #GB
C9998 FORMAT (1X,'| OCCUPIED | ',I4,' |',4(1X,I8,' |'),' ',32A1)        #GB
C9997 FORMAT (1X,68(1H-))                                               #GB
C9996 FORMAT (1X,' ERROR IN THE POINTERS (THERE IS CERTAINLY AN',       #GB
C    +' OVERFLOW IN LENGTH OF AN ARRAY '/                               #GB
C    +' STOP IN THE SUBROUTINE: IMALDY')                                #GB
C9995 FORMAT(1X,'| SPACE    | TYPE | LONGUEUR | ADRESSE  | IAMARQUE |', #GB
C    +' NB  MOTS | NOM  ',/,1X,68(1H-))                                 #GB
C
 1001 FORMAT (/1X,67(1H+),/1X,10(1H+),8X,                               #F
     +'IMPRESSION ALLOCATION DYNAMIQUE',8X,10(1H+)/1X,67(1H+))          #F
 1000 FORMAT (                                                          #F
     +/' LONGUEUR EST LE NOMBRE DE MOTS DEMANDES'                       #F
     +/' ADRESSE  EST L''ADRESSE RETOURNEE'                             #F
     +/' IAMARQUE EST L''ADRESSE DU DESCRIPTEUR DE TABLEAU ',A4         #F
     +/' NB  MOTS EST LE NOMBRE DE MOTS REELLEMENT UTILISES'            #F
     +/' LE DERNIER MOT UTILISE DANS LE SUPER-TABLEAU EST :'            #F
     +,I12//1X,68(1H-)/1X,                                              #F
     +'| ESPACE | TYPE | LONGUEUR | ADRESSE  | IAMARQUE |',             #F
     +' NB  MOTS | NOM  ',/,1X,68(1H-))                                 #F
 9999 FORMAT (1X,'| LIBRE  | .... | ........ | ........ |'              #F
     +,1X,I8,' | ',I8,' |  ....')                                       #F
 9998 FORMAT (1X,'| OCCUPE | ',I4,' |',4(1X,I8,' |'),' ',32A1)          #F
 9997 FORMAT (1X,68(1H-))                                               #F
 9996 FORMAT (1X,' ERREUR DANS LES POINTEURS (IL Y A CERTAINEMENT',     #F
     +' UN DEPASSEMENT DE LONGUEUR D UN TABLEAU '/                      #F
     +' STOP DANS LE SOUS PROGRAMME: IMALDY')                           #F
 9995 FORMAT(1X,'| ESPACE | TYPE | LONGUEUR | ADRESSE  | IAMARQUE |',   #F
     +' NB  MOTS | NOM  ',/,1X,68(1H-))                                 #F
C
      END
