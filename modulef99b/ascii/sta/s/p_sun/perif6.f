      subroutine perif6(icodop, v1, v2, v3, i1, i2, i3, ich, chaine)
c***********************************************************************
c****           subroutine perif6
c****           -----------------
c***********************************************************************
c****    but:        suncore en sortie
c****    ----
c***********************************************************************
c****    programmeur:    m. lapointe
c                        a. golgolab inria fevrier 1989
c***********************************************************************
      save
c
      integer       icodop, i1, i2, i3, ich(*)
      real          v1(*), v2(*), v3(*)
      character*(*) chaine
c
c taille totale de l'ecran en centimetres et en pixels
      real xcm, ycm
      integer xpixel, ypixel
      parameter (xcm=35., ycm=27., xpixel=1152, ypixel=900)
c
c --- coefficients trouves experimentalement
      parameter (coefwidth  = 0.70)
      parameter (coefheight = 0.75)
      parameter (coeftext   = 0.408)
      parameter (coefspace  = 0.19)
      parameter (coefline   = 1.8)
c
      include '/usr/include/f77/usercore77.h'
      integer vsurf, count, color, type, nbcolo,
     *       i, time, is, zcentr,
     *        font, precision,segflag, xorig, yorig
      common /sunsurf/ vsurf(vwsurfsize), xysun(16)
      integer  defcolorindices
      external defcolorindices, core_draw
      integer   arraysize
      parameter (arraysize=100)
      real    epais, xx, yy, charsize, angle, pi, dx, dy,
     *        px(arraysize), py(arraysize),deltax,deltay,
     +        nx,ny
      real    r(0:255), v(0:255), b(0:255)
c
      data count   / 1 /
      data segflag / 0 /
      data is      / -1 /
      data pi      / 3.1415926 /
      data time    / 1000000000 /
c
      go to (1,  2,  3,  4,  5,  6,  7,  8,  9,  10, 11, 12, 13,
     *       14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26,
     *       27, 28, 29, 30, 31, 32,33,34,35,36),icodop
C     {interrogation du device}
c
      if(icodop.lt.0)then
C     { impression dans i1= numero d'o
c
        if(    icodop.eq.-1)then
          call wchari(i1,'SUNCORE         (entrees possibles)')
          return
C     { definition des parametre d'app
c
        elseif(icodop.eq.-2)then
          ich(1)=128
          call rintg('   nombre de couleurs du terminal? (2...256)'
     +      ,ich(1),2,256)
          call wchars('        couleur du fond?')
          call wchars('              noir   .....  0')
          call wchars('              blanc  .....  1')
          call wchars('              gris   .....  2')
          call wchars('              bleu   .....  3')
          call wchars('              jaune  .....  4')
          call wchars('              rose   .....  5')
          call wchars('              brun   .....  6')
          ich(2)=0
          call rintg('choisissez la couleur du fond',ich(2),0,6)
          ich(3)=1100
          call rintg('choisissez la taille de l''ecran en x'
     +       // ' (max habituel = 1152)',ich(3),64,9000)
          ich(4)=800
          call rintg('choisissez la taille de l''ecran en y'
     +       // ' (max habituel =  900)',ich(4),64,9000)
          xorig = 0
          call rintg('origine de l''ecran en x', xorig, 0, 9000)
          yorig = 0
          call rintg('origine de l''ecran en y', yorig, 0, 9000)
          return
C     { parametres par defauts (sans
c
        elseif(icodop.eq.-3)then
C     { nombre de couleur}
c
          ich(1)=128
C     { couleur fond ecran}
c
          ich(2)=0
C     { dx}
c
          ich(3)=1100
C     { dy}
c
          ich(4)=800
          xorig = 0
          yorig = 0
          return
        endif
      endif
      print*,'**  erreur perif6 (sun core): icodop inconnu :',icodop
      return
c
1     continue
c
c     initialisation du logiciel suncore
c     ----------------------------------
      if(count .gt. 1) return
      count = count + 1
c --- taille totale de l'ecran en centimetres
      xysun(1) = xcm
      xysun(2) = ycm
c --- taille totale de l'ecran en pixels
      xysun(3) = float(xpixel)
      xysun(4) = float(ypixel)
c --- taille de la fenetre en pixels
      xysun(5) = float(ich(3))
      xysun(6) = float(ich(4))
c --- taille de la fenetre / taille totale de l'ecran
      xysun(7) = xysun(5) / xysun(3)
      xysun(8) = xysun(6) / xysun(4)
c --- taille de la fenetre en centimetres
      xysun(9)  = xysun(1) * xysun(7)
      xysun(10) = xysun(2) * xysun(8)
c --- taille de la fenetre en 'normalized device coordinates' (ndc)
      xysun(11) = 0.
      xysun(12) = max(xysun(9), xysun(10))
      xysun(13) = xysun(9)  / xysun(12)
      xysun(14) = xysun(10) / xysun(12)
c --- coordonnees d'origine de la fenetre
      xysun(15) = xorig
      xysun(16) = yorig
c --- impression
      do 100 i = 1,16,2
         print *, 'xysun(', i  , ') =', xysun(i  ),
     +         '   xysun(', i+1, ') =', xysun(i+1)
  100 continue
      is = -1
      deltax = 0.
      deltay = 0.
      nbcolo = min(max(ich(1),0),256)
      icouleurfond= min(max(ich(2),0),6)
      call core_init(nbcolo)
      call core_colmap(r, v, b, nbcolo, icouleurfond, color)
c
c     caracteristiques initiales du texte
c     -----------------------------------
      angle = 0.
      dx    = 1.
      dy    = 0.
      font      = stick
      precision = character
      call setfont(font)
      call setcharprecision(precision)
      charsize=0.5
      call setcharsize(charsize*coefwidth, charsize*coefheight)
      call setcharspace(charsize*coefspace)
      type  = 0
      call setlinestyle(type)
      epais=0.1
      call setlinewidth(coefline * epais * (10./xysun(9)))
      call setlineindex(color)
      call settextindex(color)
      call setfillindex(color)
      return
c
2     continue
c
c     caracteristiques graphiques
c     ---------------------------
c     i1 = intensite
c     i2 = clignotement
c     i3 = couleur
c
      if(i3 .eq. color) return
      if(i3 .lt. 0)return
      if(i3 .gt. nbcolo-1) then
         color = nbcolo-1
      else
         color = i3
      end if
      call setlineindex(color)
      call settextindex(color)
      call setfillindex(color)
      return
c
3     continue
c
c     type et epaisseur des lignes
c     ----------------------------
      if(i1.ge.0)then
         type = mod(i1,4)
         if ( type .eq. 0 ) then
            linetype = solid
         else if ( type .eq. 1 ) then
             linetype = dotted
         else if ( type .eq. 2 ) then
            linetype = dashed
         else if ( type .eq. 3 ) then
            linetype = dotdashed
         else
            linetype = solid
         endif
         call setlinestyle(linetype)
      else
         type = -1
      endif
c
      if(v1(1) .lt. 0.0 .or. v1(1) .eq. epais) return
      epais = v1(1)
c     if ( epais .lt. 0.2 ) then
c       call setlinewidth(10.*v1(1)/screendim)
c     else if ( epais .lt. 1. ) then
c       call setlinewidth(20.*v1(1)/screendim)
c     else
c       call setlinewidth(10.*v1(1)/screendim)
c     endif
      call setlinewidth(coefline * epais * (10./xysun(9)))
      return
c
4     continue
c
c     lignes
c     ------
      if(is .ge. 0) then
c
c        sommets de la facette
c        ---------------------
         is = is + 1
         if(is.gt.arraysize) return
         if(is.eq.1) then
           px(is) = v1(1)
           py(is) = v1(2)
           is = is + 1
         endif
         px(is) = v2(1)
         py(is) = v2(2)
         return
      else
        if(type .lt. 0 ) return
         call moveabs2(v1(1), v1(2))
         call lineabs2(v2(1), v2(2))
      endif
      return
c
5     continue
c
c     texte
c     -----
c     i1     = nombre de caracteres
c     v1     = position du texte
c     chaine = text
c
      if(type .lt. 0 ) return
      if(i1 .le. 0) return
      xx = v1(1)
      yy = v1(2)
c
c     certains caracteres sont centres
c     --------------------------------
      if(i1 .eq. 1) then
c        if(chaine(1:1) .eq. '.') then
c           call setmarkersymbol(46)
c        else if(chaine(1:1) .eq. '+') then
c           call setmarkersymbol(43)
c        else if(chaine(1:1) .eq. '*')then
c           call setmarkersymbol(42)
c        else if(chaine(1:1) .eq. 'o') then
c           call setmarkersymbol(111)
c        else if(chaine(1:1) .eq. 'O') then
c           call setmarkersymbol(79)
c        else if(chaine(1:1) .eq. '0') then
c           call setmarkersymbol(48)
c        else if(chaine(1:1) .eq. 'x') then
c           call setmarkersymbol(120)
c        else if(chaine(1:1) .eq. 'X') then
c           call setmarkersymbol(88)
c        else
c           goto 51
c        endif
c        call markerabs2(xx, yy)
c        return
         if(zcentr(chaine(1:1),xx,yy,charsize,core_draw).eq.1)return
      endif
 51   continue
c
c --- call inqtextextent2(chaine(1:i1),ddx,ddy)
c --- rlg = sqrt(ddx**2 + ddy*2)
c --- longueur du texte en cm
      rlg = i1 * charsize
c --- vecteur "horizontal" (axe du trace)  : dx=cos(angle),
c       dy=sin(angle)
c --- vecteur "vertical" (normale a l'axe) : nx, ny
      nx = -dy
      ny =  dx
c --- centrage horizontal
      xx = xx - deltax*rlg*dx
      yy = yy - deltax*rlg*dy
c --- centrage vertical
      xx = xx - deltay*charsize*nx
      yy = yy - deltay*charsize*ny
c --- decalage vers le haut (environ 1/2 hauteur de texte)
      xx = xx + charsize*coeftext*nx
      yy = yy + charsize*coeftext*ny
c
      call moveabs2(xx, yy)
      call text(chaine(1:i1))
      return
c
6     continue
c
c     debut pick-id
c     -------------
c      call setpickid(i1)
      return
c
7     continue
c
c     fin pick-id
c     -----------
      return
c
8     continue
c
c     caracteristique de trace du texte
c     ---------------------------------
c     v1(1) = taille du texte en centimetres
c     v2(1) = angle trace du texte en fraction de pi/2
c     i1    = font
c
      charsize = v1(1)
      call setcharsize(charsize*coefwidth, charsize*coefheight)
c
      angle = v2(1) * pi / 2.0
      dx    = cos(angle)
      dy    = sin(angle)
      call setcharpath2(dx, dy)
      call setcharspace(charsize*coefspace)
      anglup = angle + pi / 2.
      ux = cos(anglup)
      uy = sin(anglup)
      call setcharup2(ux,uy)
c
c     en fait, garder font = stick (seule fonte vraiment lisible)
c     font = max(min(i1,5),0)
c     call setfont(font)
      return
c
9     continue
c
c     debut de la definition d'une facette
c     ------------------------------------
      is = 0
      return
c
10    continue
c
c     fin de la definition d'une facette
c     ----------------------------------
      call polygonabs2(px, py, min(is,arraysize))
      is = -1
      return
c
11    continue
c
c     clean de l'ecran
c     ----------------
c      call delallretainsegs
      call newframe
      return
c
12    continue
c
c     affichage d'un segment
c     ----------------------
c      call inqretainsegname(arraysize, names, nbseg)
c      do 1200 i = 1,nbseg
c      if(names(i) .eq. ich(1)) then
c         call setsegvisibility(ich(1), true)
c         if(i1 .eq. 1) call setseghighlight(ich(1), true)
c         return
c      end if
c1200  continue
      return
c
13    continue
c
c     ouvrir un nouveau segment
c     -------------------------
c      call inqopenretainseg(name)
c      if(name .ne. 0 .and. name .ne. ich(1)) call closeretainseg
c      call inqretainsegname(arraysize, names, nbseg)
c      do 1300 i = 1,nbseg
c      if(names(i) .eq. ich(1)) then
c         call delretainsegment(ich(i))
c         call createretainseg(ich(1))
c         segflag = 1
c         return
c      end if
c1300  continue
c      call createretainseg(ich(1))
c      segflag = 1
      return
c
14    continue
c
c     fermer un segment
c     -----------------
c      call inqopenretainseg(name)
c      if(name .ne. 0) call closeretainseg
c      segflag = 0
      return
c
15    continue
c
c     destruction d'un segment (kill)
c     -------------------------------
c      call inqretainsegname(arraysize, names, nbseg)
c      do 1500 i = 1,nbseg
c      if(names(i) .eq. ich(1)) then
c         call delretainsegment(ich(i))
c         segflag = 0
c         return
c      end if
c1500  continue
      return
c
16    continue
c
c     effacement d'un segment (remove)
c     --------------------------------
c      call inqretainsegname(arraysize, names, nbseg)
c      do 1600 i = 1,nbseg
c      if(names(i) .eq. ich(1)) then
c         call setsegvisibility(ich(1), false)
c         return
c      end if
c1600  continue
      return
c
17    continue
c
c     taille de l'ecran en cm: xmin, xmax, ymin, ymax
c     -----------------------------------------------
      v1(1) = 0.
      v1(2) = xysun(9)
      v1(3) = 0.
      v1(4) = xysun(10)
      return
c
18    continue
c
c     test d'existence d'un segment
c     -----------------------------
c      call inqretainsegname(arraysize, names, nbseg)
c      i2 = 1
c      do 1800 i = 1,nbseg
c      if(ich(1) .eq. names(i)) then
c         i2 = 0
c         return
c      end if
c1800  continue
      return
c
19    continue
c
c     liste des segments existants
c     ----------------------------
c     en entree:
c       i1 = 1 initialisation de la recherche des segments
c       i1 = 0 demande du numero du segment suivant
c     en sortie:
c       i2     = 0 s'il reste un segment dans la liste
c       i2     = 1 la liste des segments est vide
c       ich(1) = nom du segment
c
c      if(i1 .eq. 1) then
c         call inqretainsegname(arraysize, names, nbseg)
c         return
c      end if
c
c      if(nbseg .gt. 0) then
c         i2     = 0
c         ich(1) = names(nbseg)
c         nbseg  = nbseg - 1
c      else
c         i2 = 1
c      end if
      return
c
20    continue
c
c     mise a jour de l'ecran
c     ----------------------
      return
c
21    continue
c
c     fermeture du peripherique
c     -------------------------
c      call inqopenretainseg(name)
c      if(name .ne. 0) call closeretainseg
      count = 0
      call core_term(vsurf)
      return
c
22    continue
c
c     stereo  i1=1 (oui) i1=0 (non)
c     -----------------------------
      i1=0
      return
c
23    continue
c
c     couleur courante (inqcol)
c     -------------------------
      v1(1) = r(color)
      v2(1) = v(color)
      v3(1) = b(color)
      return
c
24    continue
c
c     force v1(1),v2(1),v3(1) [0.,1.] comme couleur courante
c     ------------------------------------------------------
      rr = v1(1)
      vv = v2(1)
      bb = v3(1)
c
      if ( nbcolo .le. 2 ) then
         if ( rr+vv+bb .gt. 0 ) then
            color = 1
         else
            color = 0
         endif
      else
        ecart = 10.
        do 99991 i = 0 , nbcolo-1
        ecart1 = sqrt((r(i)-rr)**2 + (v(i)-vv)**2 + (b(i)-bb)**2)
          if ( ecart1 .lt. ecart ) then
              ecart = ecart1
              indice = i
          endif
99991   continue
c
        color = indice
      endif
c
      call setlineindex(color)
      call settextindex(color)
      call setfillindex(color)
      return
c
25    continue
c
c     renvoie dans i1 le nombre de couleurs possibles
c     -----------------------------------------------
      i1 = nbcolo
      return
c
26    continue
c
c     settbc: force v1(1:),v2(1:),v3(1:) [0...1] dans la table de couleu
c                   entre les indices i1 et i2 inclus
c             renvoie i3=0 si table modifiable sinon i3=-1
c             les indices i1 et i2 varient entre 0 et nbcolo-1
c     --------------------------------------
      i3=0
      j=-1
      k=0
      inf = max(min(i1,i2),0)
      sup = min(max(i1,i2),nbcolo-1)
      do 99992 i = inf , sup
         k = k + 1
         r(i)=min(max(v1(k),0.),1.)
         v(i)=min(max(v2(k),0.),1.)
         b(i)=min(max(v3(k),0.),1.)
99992 continue
      if ( nbcolo .le. 2 ) return
      if (defcolorindices(vsurf, 0, nbcolo-1, r, v, b) .ne. 0 )
     + call core_error('appel de settbc',*999)
      return
c
27    continue
c
c     inqtbc: renvoie dans v1(1:),v2(1:),v3(1:) [0...1]
c             la table de couleur courante entre les indices i1 et i2 in
c             les indices i1 et i2 varient entre 0 et nbcolo-1
c     --------------------------------------
C     {index dans table de couleurs vue de l'observateur}
c
c
C     { index dans r,v,b }
c
c
      k=0
      inf = max(min(i1,i2),0)
      sup = min(max(i1,i2),nbcolo-1)
      do 2700 i= inf , sup
          k=k+1
          v1(k)=r(i)
          v2(k)=v(i)
          v3(k)=b(i)
2700  continue
      return
c
28    continue
c
c     clip hard
c     v1(1:4) = xmin,xmax,ymin,ymax
c     ------------------------------
      call closetempseg()
      if ( i1 .eq. 1 ) then
         xmin = max(v1(1) / xysun(12), 0.)
         xmax = min(v1(2) / xysun(12), xysun(13))
         ymin = max(v1(3) / xysun(12), 0.)
         ymax = min(v1(4) / xysun(12), xysun(14))
c        call mapndctoworld2(xmin,ymin,umin,vmin)
c        call mapndctoworld2(xmax,ymax,umax,vmax)
         umin = xmin * xysun(12)
         umax = xmax * xysun(12)
         vmin = ymin * xysun(12)
         vmax = ymax * xysun(12)
         call setviewport2(xmin,xmax,ymin,ymax)
         call setwindow   (umin,umax,vmin,vmax)
       else
         call setviewport2(0., xysun(13), 0., xysun(14))
         call setwindow   (0., xysun(9) , 0., xysun(10))
       endif
       call createtempseg()
       return
c
29    continue
c
c     effacement selectif (inqfac) (0=oui)
c     ----------------------------
      i1 = 0
      return
c
30    continue
c
c     existence d'entrees (inqcur)  (0=oui)
c     ----------------------------
      i1 = 0
      return
c
31    continue
c
c     qualite maximale des textes (inqmqt)
c     inqmqt: i1=0 si qualitee max du text est hard_ware
c                        (le text soft est plus mauvais que le hard )
c             i1=1 si qualitee max du text est soft_ware
c     ------------------------------------
      i1 = 0
      return
c
32    continue
c
c     centrage du texte
c     -----------------
c
c     ctrtxt centrage des txtc v1(1) => deltax,  v(2)=deltay
      deltax = v1(1)
      deltay = v1(2)
      return
33    continue
c      inquire du nombre maxi de segments geres---------- (s.p. inqsgm)
c         out: i1=nombre maxi de segments geres (0= aucun )
c     si i1 >0 cela signifie que l'on gere correctement toutes les instr
c                                                       ======
c                   12   dsplay
c                   13   openg
c                   14   closeg
c                   15   kill
c                   16   removg
c                   18   inqexs
c                   19   inqnxs
       i1=0
      return
34    continue
c     inqnco : renvoie dans i1 le numero de la couleur courante
      i1=color
      return
35    continue
c     hardcopy (i1 =choix  1 | 2 )
c call exec(...) bloque tous les input devices !
c => on cree un fichier qui est teste par un demon :
c while : ; do
c    if test -f hardcp.tmp ; then
c       screendump -eo screen.tmp
c       rm hardcp.tmp
c    fi
c    sleep 10
c done
      print *, 'perif6 : creation de hardcp.tmp'
      call exec('touch hardcp.tmp')
      return
 
36    CONTINUE
C     COMMENTAIRE
      RETURN
c =====================================
 999  continue
      print*,'> erreur perif6.'
      end
