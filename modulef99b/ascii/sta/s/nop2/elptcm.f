      SUBROUTINE ELPTCM(M,IA2,IA4,ITEL,IPOS,IREF,ITRAV,NBT)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : TROUVER LES ELEMENTS AYANT UNE ARETE COMMUNE REFERENCEE A IREF
C   ---   STOCKER LES ADRESSES DE TOUS LES ELEMENTS
C    PARAMETRES :
C    ----------
C  ITEL(2,*)     : TABLEAU DES ELEMENTS
C  IPOS(NBELT+1) : TABLEAU DES ADRESSES
C  ITRAV(*)    : TABLEAU DE TRAVAIL
C  NBT           : NOMBRE D ELEMENTS TROUVES
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    PROGRAMMEUR : S.FAYOLLE                   INRIA   1986
C  ....................................................................
      DOUBLE PRECISION COORP
      DIMENSION ITEL(2,*),IPOS(*),NONO(10),NOPOI(10),NREF(20),
     +          ITRAV(*),M(*),COORP(10),NZNOPO(19)
      COMMON/ALNOPO/NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     +                     NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     +                     NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      EQUIVALENCE (NZNOPO(1),NENOPO)
  100 FORMAT(/,' %% ERREUR ELPTCM : IL Y A',I6, ' POINTS DE MEME ',
     +       'REFERENCE ')
  110 FORMAT(/,' %% ERREUR ELPTCM : IL N Y A PAS',I6, ' ELEMENTS ',
     +       'TROUVES ')
  120 FORMAT(' %% ERREUR ELPTCM : PAS D ELEMENT DE RACCORD , MAUVAIS'
     +,' NUMERO DE REFERENCE !')
      IMPRIM = IINFO('IMPRIMANTE')
C  INITIALISATION
      NBELT = M(IANOP2+4)
      CALL AZEROI(2,2*NBELT,1,ITEL)
      CALL AZEROI(NBELT+1,1,1,IPOS)
      CALL AZEROI(2*NBELT,1,1,ITRAV)
      KREF = 0
C  BOUCLE SUR LES ELEMENTS
      IA = IANOP5
      IPOS(1) = IA
        DO 1 I=1,NBELT
C  ON STOCKE L ADRESSE
C  ON CHERCHE SI IL Y A LA REFERENCE
        CALL CLNOPO(M,M,IA2,IA4,IA,NCGE,NDSDE,NNO,NONO,NPO,NOPOI,
     +              COORP,NREF)
        IPOS(I+1) = IA
        NOAR = 0
          IF(NREF(1) .EQ. IREF) NOAR = NOAR + 1
          IF(NREF(2) .EQ. IREF) NOAR = NOAR + 2
          IF (NOAR .EQ. 0) GO TO 1
C  VERIFICATION
          IF (NOAR .GT. 2) THEN
            WRITE(IMPRIM,100) NOAR
            STOP
          END IF
C  ON CHERCHE SI L ELEMENT EST ASSOCIE A UN ELEMENT DEJA REPERE
        NP1  = NOPOI(NOAR)
          DO 2 J=1,KREF
            IF(ITRAV(J) .EQ. NP1 ) THEN
              ITEL(2,J)    = I
              ITEL(2,KREF+1) = ITEL(1,J)
              GO TO 3
            END IF
    2     CONTINUE
C  ON STOCKE
    3   CONTINUE
        KREF = KREF + 1
        ITEL(1,KREF)  = I
        ITRAV(KREF) = NP1
    1 CONTINUE
C  VERIFICATION
      NBT = KREF
        IF (NBT .EQ. 0) THEN
          WRITE(IMPRIM,120)
          STOP
        END IF
        DO 4 I=1,NBT
          IF (ITEL(2,I) .EQ. 0) THEN
            WRITE(IMPRIM,110) NBT
            STOP
          END IF
    4   CONTINUE
C
      END
