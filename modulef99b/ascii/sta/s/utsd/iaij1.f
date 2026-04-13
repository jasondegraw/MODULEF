      FUNCTION IAIJ1(I,J,MUDL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                         FUNCTION  IAIJ1(I,J,MUDL)
C                         -------------------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT:  IAIJ1 EST L'ADRESSE DANS A PROFIL SYMETRIQUE DE A(I,J) POUR I<J
C ---- IAIJ1=0 SI LE COEFFICIENT N'EXISTE PAS DANS LE PROFIL
C
C  PARAMETRES D'ENTREE:
C ----------------------
C  I   : INDICE DE LA LIGNE DE A
C  J   : INDICE DE LA COLONNE DE A
C  MUDL  : MUDL(1)=0  MUDL(I+1)=ADRESSE DANS A DU I-EME COEFFICIENT DIAG
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR: A.PERRONNET LAN 189 ET IRIA PARIS OCTOBRE 1977
C ......................................................................
      DIMENSION MUDL(*)
C
      IF(I-J) 1,2,3
C
    3 IAIJ1=0
      RETURN
C
    2 IAIJ1=MUDL(I+1)
      RETURN
C
    1 J1=MUDL(J+1)
      JH=J1-MUDL(J)-1
      IF((J-JH).GT. I) GOTO 3
      IAIJ1=J1-J+I
      END
