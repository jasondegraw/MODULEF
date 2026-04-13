      SUBROUTINE LISTES(NCGE,NONO,IARET,IFACE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  : REMPLIR IARET ET IFACE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN  :
C  --
C  NCGE   : CODE DE L' ELEMENT
C  NONO   : NUMERO DES NOEUDS ( GLOBALE )
C  OUT :
C  ---
C  IARET  : TABLEAU DES NUMEROS DES EXTREMITES DES ARETES
C  IFACE  : TABLEAU DES NUMEROS DES NOEUDS DES FACES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGAMMEUR : PL. GEORGE  JUIN 1983  M. VIDRASCU (1984)
C  ...................................................................
      DIMENSION IARET(2,*),IFACE(4,*),NONO(*)
      DIMENSION IFANOE(4,6,5:7),IFARET(2,12,3:7),NPF(6,5:7)
      DATA IFANOE /1,3,2,0, 1,4,3,0, 1,2,4,0, 2,3,4,0,8*0,
     +             1,3,2,0, 1,4,6,3, 1,2,5,4, 4,5,6,0, 2,3,6,5,4*0,
     +             1,4,3,2, 1,5,8,4, 1,2,6,5, 5,6,7,8, 2,3,7,6, 3,4,8,7/
      DATA IFARET/ 1, 2,  2, 3,  3, 1, 18*0,
     +             1, 2,  2, 3,  3, 4,  4, 1, 16*0,
     +             1, 2,  2, 3,  3, 1,  1, 4,  2, 4,  3, 4, 12*0,
     +             1, 2,  2, 3,  3, 1,  1, 4,  2, 5,  3, 6,  4, 5,
     +             5, 6,  6, 4, 6*0,
     +             1, 2,  2, 3,  3, 4,  4, 1,  1, 5,  2, 6,  3, 7,
     +             4, 8,  5, 6,  6, 7,  7, 8,  8, 5/
      DATA NPF  / 3,3,3,3,0,0,  3,4,4,3,4,0, 6*4 /
C    IFANOE(I,J,K) : NUMERO LOCAL DU IEME NOEUD DE LA JIEME FACE
C    ------          DE L'ELEMENT DE TYPE K = NCGE
C    IFARET(I,J,K) : NUMEROS LOCAUX DES EXTREMITES DE LA JEME ARETE DE
C    ---             L'ELEMENT DE TYPE K = NCGE
      NBRE  = NBARET(NCGE)
      DO 1 I=1,NBRE
           IARET(1,I) = NONO(IFARET(1,I,NCGE))
           IARET(2,I) = NONO(IFARET(2,I,NCGE))
    1 CONTINUE
      IF(NCGE.LE.4) RETURN
      NBRE  = NBFACE(NCGE)
      DO 2 I=1,NBRE
      II = NPF(I,NCGE)
      DO 3 J=1,II
           IFACE(J,I) = NONO(IFANOE(J,I,NCGE))
    3 CONTINUE
      IF (II .LT. 4) THEN
          II1 = II + 1
          DO 5 J = II1,4
               IFACE(J,I) = 0
    5     CONTINUE
      END IF
    2 CONTINUE
      END
