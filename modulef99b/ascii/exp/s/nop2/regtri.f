      SUBROUTINE REGTRI(NE,NP,COOR,SIMP,VOIS,NPFIX,NEWNUM,SEUIL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : MESURE LA QUALITE DES TRIANGLES GENERES ET REGULARISE LE
C ---   MAILLAGE SI CETTE QUALITE N'EST PAS SATISFAISANTE.
C
C IN :
C --
C NE     : NOMBRE DE TRIANGLES DU MAILLAGE.
C NP     : NOMBRE DE POINTS DU MAILLAGE.
C COOR   : TABLEAU DES COORDONNEES DES POINTS DU MAILLAGE.
C SIMP   : TABLEAU DES NUMEROS DES SOMMETS DES TRIANGLES.
C VOIS   : TABLEAU DES NUMEROS DES ELEMENTS VOISINS DES TRIANGLES.
C NPFIX  : NOMBRE DE POINTS FIXES DU MAILLAGE.
C NEWNUM : TABLEAU AUXILIAIRE.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : E. SEVENO - INRIA 1992     (PL.G. 1993)
C ......................................................................
      INTEGER NE,NP,NPFIX
      INTEGER SIMP(3,NE),VOIS(3,NE),NEWNUM(NP)
      REAL COOR(2,NP)
      INTEGER LONMAX,ITMAX,ISOM,IRET,LONG,I,J,IMPRE,IMPRIM,COIN
      INTEGER LISTE(3000)
      REAL QUALMI,QUALMA,CRIMAX,SEUIL 
C
      IMPRE  = IINFO('BAVARD')
      IMPRIM = IINFO('IMPRIMANTE')
C
C     ----------------  SWAPPING INCONDITIONNEL ("COINS")  : 
C
      DO 4 IEL = 1,NE 
         IS1 = SIMP(1,IEL) 
         IF ( IS1 .GT. 0 ) THEN 
            COIN = 0 
            JELV = 0
            DO 3 J=1,3 
               IELV = VOIS(J,IEL)
               IF ( IELV .LE. 0 ) THEN 
                  COIN = COIN + 1 
               ELSE
                  JELV = J
               END IF
    3       CONTINUE 
            IF ( COIN .EQ. 2 ) THEN 
C              ---   SWAPP A TENTER :
               IA1  = SIMP(JELV,IEL) 
               JELV = VOIS(JELV,IEL) 
               DO 31 J=1,3 
                  IF ( VOIS(J,JELV) .EQ. IEL ) THEN
                     IA2  = SIMP(J,JELV) 
                  END IF
   31          CONTINUE
               CALL SWACOI(IEL,JELV,SIMP,VOIS,COOR,IA1,IA2,IER)
            END IF 
         END IF
    4 CONTINUE 
C
      CALL MESQUA(COOR,SIMP,1,NE,QUALMI,QUALMA)  
C
C     ----------------  DECLENCHEMENT D'UNE OPTIMISATION   : 
C
      IF (QUALMA .GT. SEUIL) THEN
        IF (IMPRE .GT. 3) THEN
          WRITE (IMPRIM,*) '(REGTRI) : OPTIMISATION INTERNE ',NPFIX,NP
        ENDIF
        DO 10 I = NPFIX+1,NP
          NEWNUM(I) = 0
10      CONTINUE
        DO 30 I = 1,NE
          DO 20 J = 1,3
            ISOM = SIMP(J,I)
            IF (ISOM .GT. NPFIX) NEWNUM(ISOM) = I
20        CONTINUE
30      CONTINUE
        LONMAX = 1000
        ITMAX  = 64
        CRIMAX = 1.26
        DO 40 I = NPFIX+1,NP
          LISTE(1) = NEWNUM(I)
          IF ( LISTE(1) .EQ. 0 ) THEN 
             GO TO 40
          END IF
          CALL TASPOI(SIMP,NE,VOIS,I,LISTE,LONG,LONMAX)
          CALL REGPOF(SIMP,LISTE,LONG,COOR,I,ITMAX,CRIMAX,IRET)
          IF (IMPRE .GT. 3) THEN
            IF (MOD(I,1000) .EQ. 0) THEN 
              WRITE (IMPRIM,*) '(REGTRI) : POINT NUMERO',I
            ENDIF
          ENDIF
40      CONTINUE
        CALL MESQUA(COOR,SIMP,1,NE,QUALMI,QUALMA)
      ENDIF
      END

