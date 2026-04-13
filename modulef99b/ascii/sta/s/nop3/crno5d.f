      SUBROUTINE CRNO5D (N5,NE,N5S,LN5S,NES,NEST,NEFS,OPTION)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. CRNO5D
C                  -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CREER LE TABLEAU 5 NOPO ( NOP5 )
C  ---
C     IN :
C              N5    TABLEAU NOPO5 ENTRE
C              NE    NB D'ELEMENTS
C              LN5S  NB DE MOTS MAXIMAL DU TABLEAU NO5S (NOPO 5 SORTIE)
C              OPTION  PARAMETRE D'OPTIONS
C     OUT:
C              NO5S  TABLEAU NOPO 5 DECOUPE EN TETRADRES OU TRIANGLES
C              NES   NB D'ELEMENTS TETRAEDRE DE LA SD NOPO DECOUPEE
C              NEST  NB D'ELEMENTS TRIANGLES DE LA SD NOPO DECOUPEE
C              NEFS  NB D'ELEMENTS FRONTIERES
C              LN5S  NB DE MOTS UTILISER DANS NO5S
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F. HECHT INRIA
C              MODIFIER 4/1886
C   RAJOUT DES QUADRANGLES -> TRIANGLES   TECHSONIC 1994
C ......................................................................
      INTEGER N5(*)
      INTEGER N5S(LN5S)
      INTEGER POINT(8),NOEUD(8),REF(26),OPTION
      INTEGER N5L(23),NU(4,6),IN5
      INTEGER PF(6:7),PFPH(6:8),FACEPH(4,11),FACETE(3,4)
      INTEGER PA(6:7),PAPH(6:8),ARETPH(2,21),ARETTE(2,6)
      LOGICAL BON
      DATA PF,PFPH /15,15,  0,5,11/
      DATA FACEPH / 1,2,3,0,  1,3,4,6,  1,2,4,5,  4,5,6,0,  2,3,5,6
     +            , 1,2,3,4,  1,4,5,8,  1,2,5,6,  5,6,7,8,  2,3,6,7
     +            , 3,4,7,8/
      DATA PA,PAPH /6,-1,    0,9,21/
      DATA ARETPH / 1,2, 2,3, 1,3,   1,4, 2,5, 3,6,   4,5, 5,6, 4,6
     +            , 1,2, 2,3, 3,4, 1,4,   1,5, 2,6, 3,7, 4,8
     +            , 5,6, 6,7, 7,8, 5,8/
      DATA FACETE /1,2,3,  1,3,4  ,1,2,4,  2,3,4/
      DATA ARETTE /1,2,  2,3,  1,3,  1,4,  2,4,  3,4/
      IMPRIM = IINFO('I')
      IN5   = 1
      I5S   = 0
      NES   = 0
      NEST  = 0
      NEFS  = 0
      DO 100 IE = 1,NE
         CALL CLNOQ5 (N5,IN5,1,NCGE,NSD,NBP,POINT,NBN,NOEUD,REF)
         IF (NCGE.EQ.3 .OR. NCGE.EQ.4) THEN
C ----------------------------------------------------------
C --- CAS DE TRIANGLES OU QUADRANGLES  ---------------------
C ----------------------------------------------------------
            IF (NCGE.EQ.3) THEN
               NBE = 1
               NU(1,1) = 1
               NU(2,1) = 2
               NU(3,1) = 3
            ELSE
               NBE = 2
C---DECOUPE : LE CHOIX DE LA DIAGONALE EST BASE SUR :
C----          ' LE 1ER NOEUD EST CELUI DE PLUS PETIT NUMERO '
               IMIN = 1
               NNMIN = POINT(1)
               DO 150 I=2,4
                  IF (POINT(I).LT.NNMIN) THEN
                     IMIN = I
                     NNMIN = POINT(I)
                  END IF
 150           CONTINUE
               NU(1,1) = 1
               NU(2,1) = 2
               NU(2,2) = 3
               NU(3,2) = 4
               IF (IMIN.EQ.1 .OR. IMIN.EQ.3) THEN
                  NU(3,1) = 3
                  NU(1,2) = 1
               ELSE
                  NU(3,1) = 4
                  NU(1,2) = 2
               END IF
            END IF
            NEST = NEST + NBE
            DO 160 IED = 1,NBE
               N5L(1) =  3   ! NCGE
               N5L(2) =  7   ! NMAE
               N5L(3) = NSD   
               N5L(4) = 3    ! NPO
               N5L(8) = 2    ! INING
               DO 130 I=1,3
 130              N5L(4+I) = POINT( NU(I,IED) )
C ---------------- LES REFS --------------------------------
C  -     REF DES SOMMETS -------------------
               DO 134 I=1,3
                  N5L(11+I) = REF(NU(I,IED))
 134           END DO
C  -     REF DES ARETES -------------------
               IF (NCGE.EQ.3) THEN
                  DO 136 I=1,3
                     N5L(8+I) = REF(3+I)
 136              CONTINUE
               ELSE
                  IF (IMIN.EQ.1.OR.IMIN.EQ.3) THEN
                     IF (IED.EQ.1) THEN
                        N5L(9) = REF(5)
                        N5L(10) = REF(6)
                        N5L(11) = 0
                     ELSE
                        N5L(9) = 0
                        N5L(10) = REF(7)
                        N5L(11) = REF(8)
                     END IF
                  ELSE
                     IF (IED.EQ.1) THEN
                        N5L(9) = REF(5)
                        N5L(10) = 0
                        N5L(11) = REF(8)
                     ELSE
                        N5L(9) = REF(6)
                        N5L(10) = REF(7)
                        N5L(11) = 0
                     END IF
                  END IF
               END IF
C-----FIN DE CALCULE DES REF
               CALL COMNO5 (N5L,1,N5L,L5S)
               IF(N5L(2).NE.0)  NEFS = NEFS + 1
               IF ( I5S+L5S.GT.LN5S) THEN
                  WRITE(IMPRIM,*)' NOPO5 SORTIE EST TROP COURT STOP ',
     +                     LN5S,I5S+L5S
                  WRITE(IMPRIM,*)' FATAL ERREUR : CRNO5D'
                  CALL ARRET(99)
                  STOP ' FATAL ERREUR : CRNO5D '
               END IF
               DO 170 I =1,L5S
                  I5S = I5S + 1
                  N5S(I5S) = N5L(I)
 170           CONTINUE
 160        CONTINUE
         ELSE
C ----------------------------------------------------------
C ---  CAS DE PENTA, TETRA OU HEXA  ------------------------
C ----------------------------------------------------------
            CALL DE3DT2 (POINT,NCGE,NU,NBE,OPTION)
            NES = NES + NBE
            DO 60 IED = 1,NBE
               N5L(1) =       5
               N5L(2) =      15
               N5L(3) =     NSD
               N5L(4) =       4
               N5L(9)=        1
               DO 30 I = 1,4
                  N5L(4+I) =  POINT(   NU(I,IED) )
   30          CONTINUE
C ---------------- LES REFS --------------------------------
C  -     REF DES SOMMETS -------------------
               DO 34 I=1,4
                  N5L(19+I)=REF(NU(I,IED))
C  -     REF DES FACES ---------------------
                  IF(NCGE.EQ.5) THEN
C-----ELEMENT D'ORIGNE EST UN TETRAEDRE
                     N5L(9+I)=REF(10+I)
                  ELSE
C-----ELEMENT D'ORIGNE EST UN PENTAHEDRE OU UN HEXAEDRE
                     DO 33 JJ=PFPH(NCGE)+1,PFPH(NCGE+1)
                        DO 32 J1=1,3
                           DO 31 J2=1,4
                              IF(FACEPH(J2,JJ).EQ.
     +                          NU(FACETE(J1,I),IED)) GOTO 32
   31                      CONTINUE
                           GOTO 33
   32                   CONTINUE
                        N5L(9+I)=REF(PF(NCGE)+JJ)
                        GOTO 34
   33                CONTINUE
                     N5L(9+I)=0
                  END IF
   34          CONTINUE
C
C       REFS DES ARETES
C       ---------------
               DO 40 I=1,6
                  IF(NCGE.EQ.5) THEN
                     N5L(13+I)=REF(4+I)
                  ELSE
                     I1=NU(ARETTE(1,I),IED)
                     I2=NU(ARETTE(2,I),IED)
                     II=MIN(I1,I2)
                     IA=MAX(I1,I2)
C-------L'ARETE EST TELLE UNE ARETE DE L'ELEMENT INITIAL
                     DO 35 JJ=PAPH(NCGE)+1,PAPH(NCGE+1)
                        IF(ARETPH(1,JJ).EQ.II .AND.
     +                            ARETPH(2,JJ).EQ.IA) THEN
                           N5L(13+I)=REF(PA(NCGE)+JJ)
                           GOTO 40
                        END IF
   35                CONTINUE
C-------L'ARETE EST TELLE INCLUCE DANS UN FACE D'ELEMENT INITIAL
                     DO 38 JJ=PFPH(NCGE)+1,PFPH(NCGE+1)
                        DO 37 I1=1,4
                           IF(FACEPH(I1,JJ).EQ.II) THEN
                              DO 36 I2=I1+1,4
                                 IF(FACEPH(I2,JJ).EQ.IA) THEN
                                    N5L(13+I)=REF(PF(NCGE)+JJ)
                                    GOTO 40
                                 END IF
   36                         CONTINUE
                              GOTO 38
                           END IF
   37                   CONTINUE
   38                CONTINUE
                     N5L(13+I)=0
                  END IF
   40          CONTINUE
C
C     FIN DE CALCULE DES REF
C
               CALL COMNO5 (N5L,1,N5L,L5S)
               IF(N5L(2).NE.0)  NEFS = NEFS + 1
               IF ( I5S+L5S.GT.LN5S) THEN
                  WRITE(IMPRIM,*)' NOPO5 SORTIE EST TROP COURT STOP ',
     +                     LN5S,I5S+L5S
                  WRITE(IMPRIM,*)' FATAL ERREUR : CRNO5D'
                  CALL ARRET(99)
                  STOP ' FATAL ERREUR : CRNO5D '
               END IF
               DO 50 I =1,L5S
                  I5S = I5S + 1
                  N5S(I5S) = N5L(I)
   50          CONTINUE
   60       CONTINUE
         END IF
  100 CONTINUE
      LN5S = I5S
      END
