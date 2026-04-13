      subroutine core_getxyc(x, y, car, mouse, lmouse)
      character*1 car, mouse(3)
c
c entree d'une position et saisie d'un caractere (getxyc)
c -------------------------------------------------------
      include 'key_board.ins'
      include '/usr/include/f77/usercore77.h'
      character*2 str2
      integer time, vsurf
      common /sunsurf/ vsurf(vwsurfsize), xysun(16)
c
      call initializedevice(keyboard, 1)
      call setechosurface(keyboard, 1, vsurf)
      call setecho(keyboard, 1, 0)
      call setkeyboard(1, 2, ' ', 1)
      time = 0
      str2 = '  '
c
c boucle en attente d'un evenement
  100 call awaitkeyboard(time, 1, str2, length)
      if (length .ne. 0) goto 200
      call awaitanybutton(time, numbut)
      if (numbut .ne. 0) goto 200
      goto 100
c
c l'evenement est arrive (clavier ou bouton de la souris)
  200 call awtbuttongetloc2(time, 1, nbid, x, y)
      x = x * xysun(12)
      y = y * xysun(12)
      if (length .ne. 0) then
         car = str2(1:1)
      else if (numbut .eq. 1) then
         car = mouse(1)
      else if (numbut .eq. 2) then
         car = mouse(2)
      else
         car = mouse(3)
      endif
      call terminatedevice(keyboard, 1)
      end
