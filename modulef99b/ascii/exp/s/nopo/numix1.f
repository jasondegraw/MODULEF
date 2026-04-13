      SUBROUTINE NUMIX1(NE,NCOPNP,MUNE,NOP5,NECN,MM,NREF,NOE,N1,
     +                  ISET,ISEQ)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DETERMINE LE TABLEAU NECN,AINSI DEFINI:
C  ---   K=MUNE(I),NECN(K+L) CONTIENT L'ADRESSE DE NNO DANS NOP5 DU
C        L IEME ELEMENT CONTENANT LE NOEUD I AINSI QUE LE TABLEAU NREF
C        NUMEROS DE REFERENCE DES NOEUDS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES :
C  ----------
C  LE TABLEAU MUNE CALCULE DANS TAVOI1
C  LE TABLEAU NOP5 DE LA  S.D NOPO
C  MM : PARAMETRE QUI DONNE LA LONGUEUR DU TABLEAU NECN
C  LE TABLEAU NECN ( SORTIE )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :
C  ...................................................................
      DIMENSION MUNE(NOE+1),NOP5(*),NECN(MM),NREF(NOE)
C     INITIALISATION DES TABLEAUX NECN,NREF
      DO 1 I=1,MM
         NECN(I) = 0
    1 CONTINUE
      DO 2 I=1,NOE
         NREF(I) = 0
    2 CONTINUE
      IA = 0
      DO 3 NEL=1,NE
         NNO  = NOP5(IA+4)
         NMAE = NOP5(IA+2)
         NCGE = NOP5(IA+1)
         IAN  = IA+4
         DO 4 J=1,NNO
            NONO = NOP5(IAN+J)
            DO 5 K = MUNE(NONO)+1 ,MUNE(NONO+1)
              IF (NECN(K) .EQ. 0) THEN
                 NECN(K) = IAN
                 GO TO 4
              END IF
5           CONTINUE
    4    CONTINUE
         IA = IAN + NNO
         IF (NCOPNP .NE. 1) IA = IA+NOP5(IA+1) +1
C
C        TRAITEMENT DES NUMEROS DE FRONTIERE
C        -----------------------------------
         IF (NMAE .NE. 0) THEN
            INING = NOP5(IA+1)
            IF (INING .EQ. 3) THEN
C              NUMEROS DE REFERENCE DES SOMMETS SEULEMENT
C              IAA NEGATIF ==> FAUX
               IAA = -1
               IAS = IA+1
               LA  = 0
            ELSE IF (INING .EQ. 2) THEN
C              NUMEROS DE REFERENCE DES SOMMETS ET ARETES
               IAA = IA+1
               LA  = NBARET(NCGE)
               IAS = IA + LA +1
            END IF
            LS = NBSOME(NCGE)
            DO 6  I = 1,LS
               NREF(NOP5(IAN+I)) = NOP5(IAS+I)
    6       CONTINUE
            DO 7 I = 1,LA
            DO 7 J = 1,N1
               NREF(NOP5(IAN+LS+(I-1)*N1+J)) = NOP5(IAA+I)
    7       CONTINUE
            IA = IA + NMAE
         END IF
    3 CONTINUE
      END
