      SUBROUTINE DPENT1 (IDL,NU,NBE,OPTION)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                S.P. DPENT1
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DECOUPE UN PENTAEDRE EN 3 TETREADRES SUIVANT LA DECOUPE DES 3
C  ---   FACES FRONTIERES A 4 COTES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES EN ENTRE :
C   IDL : PARAMETRE DE DECOUPE DE FACE CALCULER COMME CECI :
C        SI IDL(I) = 0 ALORS LA FACE N'EST PAS  DECOUPEE
C        IDL(1)= 1 SI LA FACE 1463 EST DECOUPE PAR L'ARETE 16 ,SINON 2
C        IDL(2)= 1 SI LA FACE 1254 EST DECOUPE PAR L'ARETE 15 ,SINON 2
C        IDL(3)= 1 SI LA FACE 2365 EST DECOUPE PAR L'ARETE 26 ,SINON 2
C          ID = I1 + I2 * 2 + I3 * 4
C  PARAMETRES EN SORTIE :
C   NBE : NBE DE TETRAEDRE DE LA DECOUPE
C           NBE = 0 => DECOUP IMPOSSIBLE
C           NBE = 3 => DECOUP POSSIBLE LE TABLEAU NU EST GENERE
C   NU(1:4,1:NBE) : TABLEAU DE NUMERO DES SOMMET 3 TETRAEDRES DANS LE
C                   PENTAEDRE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F. HECHT INRIA
C ......................................................................
      INTEGER IDL(*),NU( *),OPTION,IDP(8)
      INTEGER PDD(0:7),MU(12,6)
      DATA PDD /1,0,2,3,4,5,0,6/
      DATA (MU(I, 1),I=1,12) /1,6,2,3,    1,5,2,6,    1,6,4,5/
      DATA (MU(I, 2),I=1,12) /1,6,2,3,    1,4,2,6,    2,6,4,5/
      DATA (MU(I, 3),I=1,12) /1,4,2,3,    2,6,3,4,    2,6,4,5/
      DATA (MU(I, 4),I=1,12) /1,5,2,3,    1,5,3,6,    1,6,4,5/
      DATA (MU(I, 5),I=1,12) /1,5,2,3,    1,5,3,4,    3,6,4,5/
      DATA (MU(I, 6),I=1,12) /1,4,2,3,    2,5,3,4,    3,6,4,5/
C ----------------------------------------------------------------------
C      CALCUL DES DECOUPES POSSIBLE DU PENTAEDRE
      IDF=-1
      NBDP=0
      DO 1 I3=1,2
      DO 1 I2=1,2
      DO 1 I1=1,2
       IDF=IDF+1
       IF(      PDD(IDF).NE.0
     +     .AND. (  IDL(1).EQ.0  .OR.  IDL(1).EQ.I1 )
     +     .AND. (  IDL(2).EQ.0  .OR.  IDL(2).EQ.I2 )
     +     .AND. (  IDL(3).EQ.0  .OR.  IDL(3).EQ.I3 )) THEN
         NBDP=NBDP+1
         IDP(NBDP)=IDF
       ENDIF
    1 CONTINUE
      IF(NBDP.EQ.0) THEN
       NBE=0
      ELSE
       NBE=3
       IDF=IDP(1)
       IDECOU=PDD(IDF)
       I=IDF
       J=I/4
       I=I-4*J
       IDL(3)=J+1
       J=I/2
       IDL(2)=J+1
       IDL(1)=I-2*J+1
       DO 10 I=1,12
        NU(I)=MU(I,IDECOU)
   10  CONTINUE
      END IF
      END
