      SUBROUTINE NPONOF ( NTYPE,NULOFA,MAIC,MAID,MAIE,NCGE,NNO,NPO )
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DONNER LE NOMBRE DE POINTS ET DE NOEUDS D'UNE FACE D'UN
C        ELEMENT 3D ( CA MARCHE AUSSI EN 2D )
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREE :
C  ------
C     NTYPE : POINTEUR DANS MAIC,MAID,MAIE DU TYPE D'ELEMENT
C     MAIC , MAID , MAIE
C  SORTIE :
C  ------
C     NCGE: CODE GEOMETRIQUE DE L'ELEMENT
C     NNO : NOMBRE DE POINTS D'UNE FACE
C     NPO : NOMBRE DE POINTS D'UNE FACE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : ARDESHIR GOLGOLAB   INRIA AOUT-1987
C =====================================================================
C
      DIMENSION MAIC(*),MAIE(*),MAID(*)
C
  600  FORMAT (1X,' %% ERREUR NPONOF : PENTAEDRE ',I2,' NOEUDS ET '
     +        ,I2,' POINTS INCONNU.' )
C
      NCGE = MAIC ( NTYPE )
      NNO3 = MAID ( NTYPE )
      NPO3 = MAIE ( NTYPE )
      GOTO ( 1 , 1 , 3 , 3 , 5 , 6 , 7 , 8 ) NCGE
C ------- ERREUR DANS MAIL
    1 PRINT *,' %% ERREUR NPONOF : L''ELEMENT DE CODE GEOMETRIQUE :',
     +NCGE,' N''EST PAS UN ELEMENT BI OU TRIDIMENSINNEL.'
      STOP
C ------- CAS D'UN TRIANGLE OU D'UN RECTANGLE
    3 CONTINUE
      NNO = NNO3
      NPO = NPO3
      GOTO 100
C ------- CAS D'UN TETRAEDRE
    5 IF ( NNO3.EQ.4 ) THEN
         NNO = 3
         NPO = 3
         GOTO 100
      ELSE IF ( NNO3.EQ.10 ) THEN
         NNO = 6
         IF ( NPO3.EQ.10 ) THEN
            NPO = 6
            GOTO 100
         ELSE
            NPO = 3
            GOTO 100
         END IF
      END IF
      PRINT *,' %% ERREUR NPONOF : TETRAEDRE AVEC ',NNO3,' NOEUDS ,NON
     + RECONNU PAR CE MODULE.'
      STOP
C ----- CAS D'UN PENTAEDRE
    6 CONTINUE
      IF ( NNO3 .EQ. 6 ) THEN
         IF ( NULOFA.EQ.1 .OR. NULOFA.EQ.4 ) THEN
            NNO = 3
            NPO = 3
            GOTO 100
         ELSE
            NNO = 4
            NPO = 4
            GOTO 100
         ENDIF
      ELSE IF ( NNO3.EQ.15 .AND. NPO3.EQ.6 ) THEN
         IF ( NULOFA.EQ.1 .OR. NULOFA.EQ.4 ) THEN
            NNO = 6
            NPO = 3
            GOTO 100
         ELSE
            NNO = 8
            NPO = 4
            GOTO 100
         ENDIF
      ELSE IF ( NNO3.EQ.15 .AND. NPO3.EQ.15 ) THEN
         IF ( NULOFA.EQ.1 .OR. NULOFA.EQ.4 ) THEN
            NNO = 6
            NPO = 6
            GOTO 100
         ELSE
            NNO = 8
            NPO = 8
            GOTO 100
         ENDIF
      ELSE
         PRINT 600,NNO3,NPO3
         STOP
      ENDIF
C ----- CAS D'UN HEXAEDRE
    7 IF ( NNO3.EQ.8 ) THEN
         NNO = 4
         NPO = 4
         GOTO 100
      ELSE IF ( NNO3.EQ.20 ) THEN
         NNO = 8
         IF ( NPO3.EQ.8 ) THEN
            NPO = 4
            GOTO 100
         ELSE IF ( NPO3.EQ.20 ) THEN
            NPO = 8
            GOTO 100
         ENDIF
      ENDIF
      PRINT *,' %% ERREUR NPONOF : L''HEXAEDRE COMPOSE DE ',NPO3,
     +' POINTS ET DE ',NNO3,' NOEUDS EST INCONNU DE CE MODULE !'
      STOP
C ----- SUPER ELEMENT : CAS NON TRAITE
    8 PRINT *,' %% ERREUR NPONOF : LE SUPER ELEMENT :',NPO3,' POINTS ,
     + ET ',NNO3,' NOEUDS N''EST PAS TRAITE.'
      STOP
  100 CONTINUE
      END
