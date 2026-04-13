#include <string.h>
#include <suntool/sunview.h>
#include <suntool/canvas.h>
#include <suntool/panel.h>
#include <sunwindow/win_ioctl.h>
#include <suntool/wmgr.h>
#include <math.h>
#include "underscore.h"
 
#define i2r(ii)  ((float)min(max(ii,0),255))/255.0
#define r2i(xx)  (int)(min(max(xx,0.),1.)*255.0)

extern int call(zcentr)();

/***********************/
/* variables du masque */
/***********************/

struct { float m1[4][4], m2[4][4], masq[4], matsce[4][4];} f3d1_;
struct { float xmin, xmax, ymin, ymax, onto[4], withn3[6];} f3d5_;

/*************************/
/* definition de l'icone */
/*************************/

static short  icon_data[256] = {
#include <images/sun30.icon>
};
mpr_static(icon_image, 64, 64, 1, icon_data);

/***************************/
/* definition des curseurs */
/***************************/

static short  wait_data[] = {
#include <images/none.cursor>
};
mpr_static(wait_image, 16, 16, 1, wait_data);

static short  car_data[] = {
#include <images/gr_25.cursor>
};
mpr_static(car_image, 16, 16, 1, car_data);

/************************************************/                              /* sous-programme de gestion des entrees-sortie */
/************************************************/

static void evenement();
static void evenement_sour();

Frame frame, framesour;
Canvas canvas;
Icon icon;
Panel coordsour;
Panel_item itsourx, itsoury;
Cursor cursor_input, cursor_wait, cursor_car;
Menu menu_right;
Pixwin *pw;

float pas_grille = 0;

int depth;

Event *event;

struct pixrect *pr = (struct pixrect *) NULL;

Pixfont *font;

int nbcolor, nbcolormem ,color;
int type;
struct pr_brush brush;
struct pr_texture texture;
short int attente = 0, aff_coordsour = 0;

float hauteur, largeur, factconv;


/************************************************************************************/
/*  procedure qui trace un caracter en x,y (c.m.) */
draw1car_sun(c,x,y)
 char *c; 
 float* x;
 float *y;

{char chainetempo[2];
 chainetempo[0]=*c;
 chainetempo[1]=0;
  pw_text(pw, (int) ((*x) * factconv), (int) (hauteur - (*y) * factconv),
         PIX_SRC | PIX_COLOR(color), font, chainetempo);
}  

/************************************************************************************/
/* procedure qui trace un trait x1,y1  x2,y2 en c.m.  */
drawlin_sun(x1,y1,x2,y2)
 float *x1, *y1, *x2, *y2;
{if ( type == 0 ) {
   pw_vector(pw, (int) ((*x1)*factconv), (int) (hauteur - (*y1)*factconv), 
                 (int) ((*x2)*factconv), (int) (hauteur - (*y2)*factconv), 
                 PIX_SRC | PIX_COLOR(color), 1); }
 else if(type>0) {
    pw_line(pw, (int) ((*x1)*factconv), (int) (hauteur - (*y1)*factconv),
                (int) ((*x2)*factconv), (int) (hauteur - (*y2)*factconv),
                 &(brush.width), &(texture.pattern), 
                 PIX_SRC | PIX_COLOR(color)); }
} 

/************************************************************************************/



call(perif20)(icodop, v1, v2, v3, i1, i2, i3, ich, chaine, chainelenght)

int *icodop , *i1 , *i2 , *i3 , ich[] , chainelenght;
float v1[] , v2[] , v3[];
char chaine[];

/*****************************************************************************/
/*                     Driver graphique PIXWIN en C                          */
/*                    gestion du periferique en sortie                       */
/*                 icodop : code de l'instruction graphique                  */
/*****************************************************************************/
/* programmeur : A. MICHEZ CEM USTL MONTPELLIER 12/04/90 tel. 67 14 38 28    */
/*  modif :   Saltel & Hecht INRIA 10/90  tel 39 63 55 14                    */
/*  pour itrct20 + couleur                                                   */
/*****************************************************************************/

#define pi 3.1415926
#define arraysize 100

{

/*****************************/
/* declaration des variables */
/*****************************/

   static Rect rectangle;

   static short int count = 0;

   static int  i,j,k, is;

   static int rr,vv,bb;

   static float deltax = 0,deltay = 0;
  
   double dd,dd1;
   static float taillechar;
   static float sens;
   static int jeux; 
           
   static struct pr_pos vlist[arraysize];


   static double angle;
    /* tables de couleur pour le hard et en float */
   static unsigned char r[256], v[256], b[256];
   static float         rc[256],vc[256],bc[256];

   static char chainetempo[255];

/***************************************/
/* execution de l'instruction 'icodop' */
/***************************************/

   switch( *icodop )
   {

/*********************************************/    
/* dialogue d'initialisation                 */
/*********************************************/
    case -1:
       printf("%6d SUNVIEW PIXRECT (entrees possibles)\n",*i1);
       break;

    case -2:
       printf("Si c'est pas fait, lancez 'sunview' au prealable\n");
       ich[0]=1100;
       ich[1]=800;
       printf("Taille de l'ecran en X. Par defaut %d ? ", ich[0]);
       scanf("%d", &ich[0]);
       printf("Taille de l'ecran en Y. Par defaut %d ? ", ich[1]);
       scanf("%d", &ich[1]);
       break;

    case -3:
       printf("Si c'est pas fait, lancez 'sunview' au prealable\n");
       ich[0]=1100;
       ich[1]=800;
       break;

/**************************************/
/* initialisation du logiciel suncore */
/**************************************/

    case 1 :

       if ( count == 0 )
       {
          count ++;
          type  = 0;
          is = -1; /* pas de facette en cours */
/*
          printf("On est avant get parent\n");
*/
/****************************/
/* Est-on sous suntools ??? */
/****************************/

          if ( we_getparentwindow(chainetempo) )
          {
              printf("\n\nEnvironnement non valide. ");
              printf("Lancez 'sunview' au prealable\n\n");
              exit(0);
          }

/********************************************/
/* taille maximun pour la fenetre graphique */
/********************************************/

          rectangle.r_left = 0;
          rectangle.r_top  = 0;
          rectangle.r_width  = ich[0];
          rectangle.r_height = ich[1];

          factconv = 32;

          icon = icon_create(ICON_IMAGE, &icon_image, 0);

          frame = window_create(NULL, FRAME, FRAME_LABEL, "ACCES",
                                WIN_SHOW, TRUE,
                                FRAME_ICON, icon,
                                FRAME_CLOSED, TRUE,
                                FRAME_OPEN_RECT, &rectangle,
                                FRAME_NO_CONFIRM, TRUE, 0);

/****************************/
/* initialisation du canvas */
/****************************/

          canvas = window_create(frame, CANVAS, WIN_EVENT_PROC, evenement, 0);

/********************************************/
/* initialisation du menu pour bouton droit */
/********************************************/

          menu_right = menu_create(MENU_STRINGS, "Blanc sur noir", 
                                   "Noir sur blanc", "Couleur", 
                                   "Inverse", "Coordonnees", 0, 0);

          menu_set(menu_right, MENU_BOXED, TRUE, 0);

/**********************************/
/* selection des evenements geres */
/**********************************/

          window_set(canvas, WIN_CONSUME_PICK_EVENTS, WIN_NO_EVENTS,
                     WIN_MOUSE_BUTTONS, LOC_MOVE, 0, 0);

          window_set(canvas, WIN_IGNORE_PICK_EVENT, WIN_UP_EVENTS, 0);

          window_set(canvas, WIN_CONSUME_KBD_EVENT, WIN_ASCII_EVENTS, 0);

          window_set(canvas, WIN_CONSUME_KBD_EVENT, KEY_LEFT(5),0);

          window_set(canvas, WIN_CONSUME_KBD_EVENT, KEY_LEFT(7),0);

          window_set(canvas, WIN_IGNORE_KBD_EVENT, WIN_RIGHT_KEYS, 0);

          pw = canvas_pixwin(canvas);

/*******************************/
/* calcul du nombre de couleur */
/*******************************/

          depth = pw->pw_pixrect->pr_depth;

          nbcolor = 1;

          for ( i=1 ; i<=depth ; i++)
             nbcolor *= 2;

          nbcolormem = nbcolor;

/***************************************/
/* definition de la table des couleurs */
/***************************************/

          color=0;   /* noir */
          for(i=0; i<6; i++)
           for(j=0; j<6; j++)
             for(k=0; k<6; k++){
                rc[color]=i/6.;
                vc[color]=j/6.;
                bc[color]=k/6.;
                r[color]=255*rc[color];
                v[color]=255*vc[color];
                b[color]=255*bc[color];
                color++;}
          if(nbcolor<=2)color=1;
          for(; color<nbcolor; color++){
            rc[color]=1.;
            vc[color]=1.;
            bc[color]=1.;
            r[color]=255;
            v[color]=255;
            b[color]=255;}
         color=nbcolor-1 ;  /* blanc */

          pw_setcmsname(pw, "Fortran_3d");

          pw_putcolormap(pw, 0, nbcolor, r, v, b);

          color = nbcolor - 1;
/*******************************/
/* initialisation des curseurs */
/*******************************/
      
          cursor_input = window_get(canvas, WIN_CURSOR);

          cursor_set(cursor_input, CURSOR_OP, 
                                   PIX_SRC ^ PIX_DST ^ PIX_COLOR(color),
                                   CURSOR_SHOW_CURSOR, TRUE, 0);
 
          cursor_wait = cursor_create(CURSOR_IMAGE, &wait_image, 0);

          cursor_set(cursor_wait, CURSOR_OP, 
                                  PIX_SRC ^ PIX_DST ^ PIX_COLOR(color),
                                  CURSOR_SHOW_CURSOR, TRUE, 0);

          cursor_car = cursor_create(CURSOR_IMAGE, &car_image, 0);

          cursor_set(cursor_car, CURSOR_OP, 
                                 PIX_SRC ^ PIX_DST ^ PIX_COLOR(color),
                                 CURSOR_SHOW_CURSOR, TRUE, 0);

          window_set(canvas, WIN_CURSOR, cursor_wait, 0);
/*
          printf("On est apres cursor\n");
*/
/********************************************************/
/* initialisation du panel des coordonnees de la souris */
/********************************************************/

          framesour = window_create(frame, FRAME, 0);

          coordsour = window_create(framesour, PANEL, WIN_X, 0, WIN_Y, 0, 0);

          itsourx = panel_create_item(coordsour, PANEL_MESSAGE,
                                      PANEL_ITEM_X, 5,
                                      PANEL_ITEM_Y, 5,
                                      PANEL_LABEL_STRING,
                                      "X=    0.000 ", 0);

          itsoury = panel_create_item(coordsour, PANEL_MESSAGE,
                                      PANEL_ITEM_X, 5,
                                      PANEL_ITEM_Y, 20,
                                      PANEL_LABEL_STRING, 
                                      "Y=    0.000 ", 0);

          window_fit(coordsour);
          window_fit(framesour);

          if ( aff_coordsour )
             window_set(framesour, WIN_SHOW, TRUE, 0);
          else
             window_set(framesour, WIN_SHOW, FALSE, 0);

/*****************************************************/
/* caracteristiques initiales du texte et des traits */
/*****************************************************/

          taillechar=0.5;
          sens=0.;
          jeux=0;
          font = pf_open("/usr/lib/fonts/fixedwidthfonts/screen.r.14");
          texture.pattern = pr_tex_dotted;
          brush.width = 1;

/****************************************/
/* recuperation de la taille de l'ecran */
/****************************************/

          largeur = (float) ((int) window_get(canvas, WIN_WIDTH) - 1);
          hauteur = (float) ((int) window_get(canvas, WIN_HEIGHT) - 1);

/*********************************************************************/
/* donne la main au notifier pour la gestion de la fenetre graphique */
/*********************************************************************/

          notify_do_dispatch();
          
       } /* if ( count == 0 ) */

       break;

/**********************************************/
/* definition des caracteristiques graphiques */
/*                                            */
/*    i1 = intensite                          */
/*    i2 = clignotement                       */
/*    i3 = couleur                            */
/**********************************************/

    case 2 :
       if(*i3 ==color)break;
       if  (*i3 < 0 )break;
       color= *i3>nbcolor-1 ? nbcolor-1 : *i3 ;
/*
       if ( *i2 == 0 )
          set_highlighting(FALSE);
       else
          set_highlighting(TRUE);
*/
       break;

/*************************/
/* definition des traits */
/*************************/

    case 3 :
       type = *i1;
       switch ( type )
       {
        case 0 :
           break;
        case 1 :
           texture.pattern = pr_tex_dotted;
           break;
        case 2 :
           texture.pattern = pr_tex_dashed;
           break;
        case 3 :
           texture.pattern = pr_tex_dashdot;
           break;
        case 4 :
           texture.pattern = pr_tex_dashdotdotted;
           break;
        case 5 :
           texture.pattern = pr_tex_longdashed;
           break;
       } /* switch ( type ) */
       brush.width = (v1[0]/7) * factconv;
       break;

/********************************/
/* trace d'un segment de droite */
/*                              */
/*    v1[0] : X debut segment   */
/*    v1[1] : Y debut segment   */
/*                  */
/*    v2[0] : X fin segment     */
/*    v2[1] : Y fin segment     */
/********************************/

    case 4 :
       if ( is >= 0 ){
          vlist[is].x = v1[0] * factconv;
          vlist[is].y = hauteur - v1[1] * factconv; 
          is++; 
         }
       else
         if ( type == 0 ){
            pw_vector(pw, (int) (v1[0]*factconv), (int) (hauteur - v1[1]*factconv), 
                          (int) (v2[0]*factconv), (int) (hauteur - v2[1]*factconv), 
                         PIX_SRC | PIX_COLOR(color), 1);
             }
         else if(type>0) {
            pw_line(pw, (int) (v1[0]*factconv), (int) (hauteur - v1[1]*factconv),
                        (int) (v2[0]*factconv), (int) (hauteur - v2[1]*factconv),
                        &(brush.width), &(texture.pattern), 
                        PIX_SRC | PIX_COLOR(color));
             }
       break;

/*********************************/
/* trace d'un texte              */
/*                               */
/* i1     : nombre de caracteres */
/* v1[0]  : X debut du texte     */
/* v1[1]  : Y debut du texte     */
/* chaine : texte                */
/*                               */
/*********************************/

    case 5 :
/* on doit tenir compte de :    taille,sens,jeux, la couleur, le decentrage   */
       if ( (type < 0) || (*i1 <= 0 ) ) break;
       if( (*i1!=1) ||
           (!call(zcentr)(&chaine[0],&v1[0],&v1[1],&taillechar,drawlin_sun))) {
          if(sens==0) {  /* si horizontale  */
             for ( i=0 ; i < *i1 ; i++ )
                 chainetempo[i] = chaine[i];
             chainetempo[i] = 0;
             pw_text(pw, (int) ((v1[0]-deltax*taillechar)*factconv),
                         (int) (hauteur - (v1[1]-deltay*taillechar)*factconv),
                         PIX_SRC| PIX_DST | PIX_COLOR(color), font, chainetempo);
          }
          else {   /*  sens != 0   */
              i=*i1;
              call(ztxt)(chaine,&i,v1,&v1[1],&sens,&deltax,&deltay,&taillechar,draw1car_sun,&chainelenght);
          }
       }
       break;

/*******************************/
/* debut d'une zone designable */
/*******************************/

    case 6 :
       break;

/*****************************/
/* fin d'une zone designable */
/*****************************/

    case 7 :
       break;

/******************************************************/
/* caracteristique du trace des textes                */
/*                                                    */
/* i1    = numero de la police de caractere           */
/* v1[0] = taille des caracteres en centimetres       */
/* v2[0] = angle du texte par rapport a l'horizontale */
/*         en fraction de pi / 2                      */
/*                                                    */
/******************************************************/

    case 8 :

/****************************************/
/* selection de la police de caracteres */
/****************************************/
       if ( v1[0] != taillechar ) {
          taillechar = v1[0];
          pf_close(font);
          if ( taillechar*factconv >= 16. )
             font = pf_open("/usr/lib/fonts/fixewidthfonts/screen.r.16");
          else
          if ( taillechar*factconv >= 14. )
             font = pf_open("/usr/lib/fonts/fixewidthfonts/screen.r.14");
          else
          if ( taillechar*factconv >= 13. )
             font = pf_open("/usr/lib/fonts/fixewidthfonts/screen.r.13");
          else
          if ( taillechar*factconv >= 12. )
             font = pf_open("/usr/lib/fonts/fixewidthfonts/screen.r.12");
          else
             font = pf_open("/usr/lib/fonts/fixewidthfonts/screen.r.11");
          } /* if ( v1[0] != taillechar ) */

        if(*i1 != jeux)
          jeux = *i1;

        if(v2[0]!=sens){
          sens=v2[0];
        }

       break;

/***********************/
/* debut d'une facette */
/***********************/

    case 9 :
       is = 0;
       break;

/*********************/
/* fin d'une facette */
/*********************/

    case 10 :
       pw_polygon_2(pw, 0, 0, 1, &is, vlist, PIX_SRC | PIX_COLOR(color), pr, 0, 0);
       is = -1;
       break;

/*************************/
/* effacement de l'ecran */
/*************************/

    case 11 :
       pw_rop(pw, 0, 0, (int) window_get(canvas, WIN_WIDTH),
              (int) window_get(canvas, WIN_HEIGHT), PIX_CLR,
              pr, 0, 0);
       break;

/********************************************/
/* affichage d'un segment. mise en evidence */
/********************************************/

    case 12 :
       break;

/**************************/
/* ouverture d'un segment */
/**************************/

    case 13 :
       break;

/**************************/
/* fermeture d'un segment */
/**************************/

    case 14 :
       break;

/****************************/
/* destruction d'un segment */
/****************************/

    case 15 :
       break;

/***************************/
/* effacement d'un segment */
/***************************/

    case 16 :
       break;

/***********************************/
/* demande de la taille de l'ecran */
/***********************************/

    case 17 :
       largeur = (float) ((int) window_get(canvas, WIN_WIDTH) - 1);
       hauteur = (float) ((int) window_get(canvas, WIN_HEIGHT) - 1);
       v1[0] = 0.;
       v1[1] = largeur / factconv;      
       v1[2] = 0.;
       v1[3] = hauteur / factconv;
       break;

/*********************************/
/* test d'existence d'un segment */
/*********************************/

    case 18 :
       *i2 = 0;  /* n'existe pas */
       break;

/********************************************************/
/* liste des segments existants                         */
/*                                                      */
/* en entree:                                           */
/*   i1 = 1 initialisation de la recherche des segments */
/*   i1 = 0 demande du numero du segment suivant        */
/* en sortie:                                           */
/*   i2     = 0 s'il reste un segment dans la liste     */
/*   i2     = 1 la liste des segments est vide          */
/*   ich(1) = nom du segment                            */
/********************************************************/

    case 19 :
       *i2 = 1; /* liste vide */
       break;

/**************************/
/* mise a jour de l'ecran */
/**************************/

    case 20 :
       pw_show(pw);
       break;

/**********************************/
/* fin. fermeture du peripherique */
/**********************************/

    case 21 :
       window_destroy(frame);
       count = 0;
       break;

/**************************/
/* passage en mode stereo */
/* i1=0 (oui) i1=1 (non)  */
/**************************/

    case 22 :
       *i1 = 0; /* pas de stereo */
       break;

/********************/
/* couleur courante */
/********************/

    case 23 :
       v1[0]=i2r(r[color]);
       v2[0]=i2r(v[color]);
       v3[0]=i2r(b[color]);
       break;

/**********************************************************/
/* faire une recherche de la couleur la plus proche ...   */
/**********************************************************/

    case 24 :
       if ( nbcolor <= 2 ) 
         color = (v1[0]==0 && v2[0]==0 && v3[0]==0) ?  0 : 1 ;
       else {
             dd = 4.;
             for (i=0; i < nbcolor; i++){
               dd1 =  (rc[i]-v1[0])*(rc[i]-v1[0]) 
                    + (vc[i]-v2[0])*(vc[i]-v2[0]) 
                    + (bc[i]-v3[0])*(bc[i]-v3[0]) ;
               dd1=sqrt(dd1);
              if (dd1 < dd ) {color = i; dd = dd1;}
             }
            }
       break;

/**********************/
/* nombre de couleurs */
/**********************/

    case 25 :
       *i1 = nbcolor;
       break;

/********************************/
/* modifier une table de couleur */
/*

     SETTBC: FORCE V1(1:),V2(1:),V3(1:) [0...1] DANS LA TABLE DE COULEU
                   ENTRE LES INDICES I1 ET I2 INCLUS
             RENVOIE I3=0 SI TABLE MODIFIABLE SINON I3=-1
             LES INDICES I1 ET I2 VARIENT ENTRE 0 ET NBCOLO-1
/********************************/

    case 26 :
      k=0;
      for ( i=max(*i1,0); i<=min(*i2,nbcolor-1); i++ ){
             rc[i]=v1[k];
             vc[i]=v2[k];
             bc[i]=v3[k];
             r[i]=255*rc[i];
             v[i]=255*vc[i];
             b[i]=255*bc[i];
             k++;
              }
       pw_putcolormap(pw, 0, nbcolor, r, v, b);
       *i3=0; /* table modifiable */
       break;

/******************************/
/* nombre de couleur et table */
/*     INQTBC: RENVOIE DANS V1(1:),V2(1:),V3(1:) [0...1]
             LA TABLE DE COULEUR COURANTE ENTRE LES INDICES I1 ET I2 IN
             LES INDICES I1 ET I2 VARIENT ENTRE 0 ET NBCOLO-1
     --------------------------------------
            {INDEX DANS TABLE DE COULEURS VUE DE L'OBSERVATEUR}

           { INDEX DANS R,V,B }
/******************************/

    case 27 :
       k=0;
       for ( i=max(min(*i1,*i2),0) ; i<=min(max(*i1,*i2),nbcolor-1); i++ ){
          v1[k]=rc[i];
          v2[k]=vc[i];
          v3[k]=bc[i];
          k++;
         }
       break;

/*****************************/
/* clip hard  */
/*****************************/

    case 28 :
       break;

/***********************/
/* effacement selectif */
/***********************/

    case 29 :
       *i1 = 0;  /* oui */
       break;

/***********************/
/* existence d'entrees */
/***********************/

    case 30 :
       *i1 = 0;  /* oui */
       break;  

/*******************************/
/* qualite maximale des textes */
/*     INQMQT: I1=0 SI QUALITEE MAX DU TEXT EST HARD_WARE
                        (LE TEXT SOFT EST PLUS MAUVAIS QUE LE HARD )
             I1=1 SI QUALITEE MAX DU TEXT EST SOFT_WARE
/*******************************/

    case 31 :
       *i1 = 0 ;  /* hardware */
       break;

/*********************/
/* centrage du texte */
/*********************/

    case 32 :
      deltax = v1[0];
      deltay = v1[1];
       break;

/*
 *     inquire du nombre maxi de segments geres---------- ( s.p. inqsgm)
 *        out: i1=nombre maxi de segments geres ( 0= aucun )
 *    si i1 >0 cela signifie que l'on gere correctement toutes les instr
 *                                                      ======
 *                  12   dsplay
 *                  13   openg
 *                  14   closeg
 *                  15   kill
 *                  16   removg
 *                  18   inqexs
 *                  19   inqnxs
 */
    case 33 :
       *i1 = 0 ;
       break;

/* inqnco : renvoie dans i1 le numero de la couleur courante */
    case 34 :
       *i1 = color ;
       break;
        
/* hard_copy de l'ecran   i1= choix du dispositif de sortie ( si il y a un choix ?...) */
     case 35:
       printf("Pas de Hard Copy dans perif20 ( PIXWIN ) choix= %d\n",*i1);
       break;
         
/* commentaire dans string de i1 caracteres */
     case 36:  
       break;

/****************/
/* autres codes */
/****************/

    default :
        printf("code de l'operation inconnu dans perif20. code = %d\n",*icodop);
        break;

   } /* switch( *icodop ) */

} /* perif20_ */

/*===========================================================================*/
/*===========================================================================*/


static void
evenement(canvas, ev, arg)
 
Canvas canvas;
Event *ev;
caddr_t arg;

{
   static int i, ouvert;
   static char car[10], chainetempo[30];
   static float sourx, soury;

   event = ev;
 
/******************************************/
/* affichage des coordonnees de la souris */
/******************************************/

   if ( aff_coordsour )
   {
      sourx = event_x(ev) / factconv;
      sourx *= (f3d5_.xmax - f3d5_.xmin) / (f3d1_.masq[1] - f3d1_.masq[0]);
      sourx += f3d5_.xmin; 

      if ( pas_grille != 0 )
      {
         sourx /= pas_grille;

         if ( ceil(sourx)-sourx >= sourx-floor(sourx) )
            sourx = floor(sourx);
         else
            sourx = ceil(sourx);

         sourx *= pas_grille;
      }

      strcpy(chainetempo, "X=");

      if ( (sourx < 0.1) || (sourx > 1000) )
         sprintf(car,"%10.3e",sourx);
      else
         sprintf(car,"%10.3f",sourx);

      strcat(chainetempo, car);
      panel_set(itsourx, PANEL_LABEL_STRING, chainetempo, 0);

      soury = (hauteur - event_y(ev)) / factconv;
      soury *= (f3d5_.ymax - f3d5_.ymin) / (f3d1_.masq[3] - f3d1_.masq[2]);
      soury += f3d5_.ymin; 

      if ( pas_grille != 0 )
      {      
         soury /= pas_grille;

         if ( ceil(soury)-soury >= soury-floor(soury) )
            soury = floor(soury);
         else
            soury = ceil(soury);
 
         soury *= pas_grille;
      }

      strcpy(chainetempo, "Y=");

      if ( (soury < 0.1) || (soury > 1000) )
         sprintf(car,"%10.3e",soury);
      else
         sprintf(car,"%10.3f",soury);

      strcat(chainetempo, car);
      panel_set(itsoury, PANEL_LABEL_STRING, chainetempo, 0);
   }

/***************************/
/* dispatch des evenements */
/***************************/

   switch( event_id(ev) )
   {

/********************************************************/
/* affichage du menu si on a appuye sur le bouton droit */
/********************************************************/

    case MS_RIGHT :
 
       switch ( (int) menu_show(menu_right, canvas, ev, 0) )
       {
        case 1 :
           nbcolor = 2;
           pw_whiteonblack(pw, 0, nbcolor-1);
           break;

        case 2 :
           nbcolor = 2;
           pw_blackonwhite(pw, 0, nbcolor-1);
           break;

        case 3 :
           nbcolor = nbcolormem;
           pw_reversevideo(pw, 0, nbcolor-1);
           pw_reversevideo(pw, 0, nbcolor-1);
           break;

        case 4 :
           nbcolor = nbcolormem;
           pw_reversevideo(pw, 0, nbcolor-1);
           break;

        case 5 :
           aff_coordsour = !aff_coordsour;

           if ( aff_coordsour )
              window_set(framesour, WIN_SHOW, TRUE, 0);
           else
              window_set(framesour, WIN_SHOW, FALSE, 0);

           break;

       } /* switch( i ) */

       break;

/***************************************************************/
/* passage du controle a la routine par defaut si touche FRONT */
/***************************************************************/
/*
    case KEY_LEFT(5) :

       window_default_event_proc(canvas, ev, arg);
       break;                       
*/
/**************************************************************/
/* passage du controle a la routine par defaut si touche OPEN */
/**************************************************************/

    case KEY_LEFT(7) :

       printf("On passe a L7\n\n");
       window_default_event_proc(canvas, ev, arg);

       window_set(framesour, WIN_SHOW, FALSE, 0);
       aff_coordsour = 0;

       break;                       

/***********************************/
/* On transmet l'evenement a acces */
/***********************************/

    default :

       if ( attente )
          notify_stop();

       break;

   } /* switch( event_id(ev) ) */
         
}

/*===========================================================================*/
/*===========================================================================*/
