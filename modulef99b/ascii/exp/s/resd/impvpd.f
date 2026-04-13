      SUBROUTINE IMPVPD(VP,N,NC)
C ......................................................................
      DOUBLE PRECISION VP(NC,N)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
    1 FORMAT('0',130('*')/T30,'LES ',I4,' VECTEURS DE ',I6,' COMPOSANTES
     +'/1X,130('*'))
    3       FORMAT('0','VECTEUR ',I4/1X,12('*'))
    4       FORMAT(1X,10G13.5)
C
C   IMPRIME LE TABLEAU VP(NC,N) LIGNES PAR LIGNES
C
      WRITE (IMPRIM,1) NC,N
            DO 2 I=1,NC
            WRITE (IMPRIM,3) I
            WRITE (IMPRIM,4) (VP(I,J),J=1,N)
    2       CONTINUE
      END
