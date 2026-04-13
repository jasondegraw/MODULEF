      SUBROUTINE DE3DT2 (NOPOI,NCGE,NU,NBE,OPTION)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C             S.P. DE3DT2
C             -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DECOUP UN ELEMENT TRIDIM ( PENTAEDRE OU HEXAEDRE ) EN TETRAEDRE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES EN ENTRE :
C   NOPOI  : POINTS DE L'ELEMENT
C   G3     : POINTEUR DES FACES DE L'ELEMENT (GENERE PAR SP COELFA)
C   NG4    : FACES DU MAILLAGE 3D ( GENERE PAR SP COELFA )
C   IDF(I) : TABLEAU DE DECOUP DE LA  FACE I
C                   0 N'EST PAS DECOUPE
C                   1  EST DECOUPE PAR LA PREMIERE DIAGONAL
C                   2  EST DECOUPE PAR LA SECONDE  DIAGONAL
C  PARAMETRES EN SORTIE :
C   NBE    : N
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F. HECHT INRIA
C              MODIFIER 4 / 1986
C ......................................................................
      INTEGER NOPOI(*),NU(4,*),OPTION,NCGE,NBE
      INTEGER IDL(6),PF,NLF(4,15),KPF(4:6)
      INTEGER IINFO,IMPRIM
      INTEGER I,J,K,KFACE,KX,NBFE
      DATA NLF /1,3,2,0, 1,4,3,0, 1,2,4,0, 2,3,4,0,
     +          1,3,2,0, 1,4,6,3, 1,2,5,4, 4,5,6,0, 2,3,6,5,
     +          1,4,3,2, 1,5,8,4, 1,2,6,5, 5,6,7,8, 2,3,7,6, 3,4,8,7/
      DATA KPF/0,4,9/
      IMPRIM = IINFO('I')
      NBFE=NCGE-1
C                         ELEMENT EST IL UN PENTAHEDRE OU UN HEXAEDRE
C                         -------------------------------------------
      IF(NCGE.EQ.5) THEN
        NBE=1
        DO 10 I=1,4
         NU(I,1)=I
   10   CONTINUE
        RETURN
      ELSEIF(NCGE.EQ.6) THEN
C  ------------------    PENTAEDRE ---------
C       PRINT *,'PENT NOPOI =',(NOPOI(I),I=1,6)
       NBFE = 5
      ELSEIF(NCGE.EQ.7) THEN
C  ------------------    HEXAEDRE ---------
C       PRINT *,'HEX NOPOI =',(NOPOI(I),I=1,8)
       NBFE = 6
      ELSE
        WRITE(IMPRIM,*)' FATAL ERROR DE3DT2 : ANS LE MAILLAGE IL Y A UN'
     +                 ,' ELEMENT DE TYPE ',NCGE,' INCONNU'
        CALL ARRET(84)
        STOP 'FATAL ERREUR DANS : DE3DT2'
      END IF
C                                  OUI
C                                  ---
C                CALCUL DES  DECOUPES DES FACES CARREES DE L'ELEMENT
C                -----------------------------------------------
      KFACE=0
      PF  = KPF(NBFE)
      DO 30 I=1,NBFE
       PF = PF +1
       IF(NLF(4,PF).NE.0) THEN
         KFACE=KFACE+1
         K =1
         KX=NOPOI(NLF(1,PF))
         DO 20 J=2,4
          IF(OPTION.GT.0.AND.KX.GT.NOPOI(NLF(J,PF))) THEN
            KX = NOPOI(NLF(J,PF))
            K = J
          ELSEIF(OPTION.LE.0.AND.KX.GT.NOPOI(NLF(J,PF))) THEN
            KX = NOPOI(NLF(J,PF))
            K = J
          ENDIF
   20     CONTINUE
         IF(K.EQ.2.OR.K.EQ.4) THEN
           IDL(KFACE)=2
         ELSE
           IDL(KFACE)=1
         ENDIF
C         PRINT *,'   FACE4 = ',KFACE,' IDL = ',IDL(KFACE),' SOMM ='
C     &          ,(NOPOI(NLF(J,PF)),J=1,4),' K = ',K
       ENDIF
   30 CONTINUE
      IF(NBFE.EQ.5) THEN
        CALL DPENT1(IDL,NU,NBE,OPTION)
      ELSE
        CALL DHEXT1(IDL,NU,NBE,OPTION)
      END IF
C      ---------------------------------------------------
C       SI NBE EST NULLE ALORS LA DECOUPE EST IMPOSSIBLE
C       IMPOSSIBLE => CAS NON TRAITE => STOP
C      ---------------------------------------------------
      IF(NBE.EQ.0) THEN
        WRITE(IMPRIM,*)' ERREUR : LA DECOUPE EST IMPOSSIBLE '
     +                 ,' LA DECOUPE DES FACE EST :',IDL
        WRITE(IMPRIM,*)' LE NOMBRE DE FACE DE L''ELEMENT EST : ',NBFE
        STOP 'FATAL ERREUR DANS :DE3DT2'
      END IF
      END
