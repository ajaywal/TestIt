      $set dir($PROJ_DIRECTIVES/Default1.dir)
      $set dir($PROJ_DIRECTIVES/SQL.dir)
      $set dir($PROJ_DIRECTIVES/CICS.dir)
       IDENTIFICATION DIVISION.
       PROGRAM-ID.                     PIGENUP1.
       AUTHOR.                         POLISY DEV.
      **************************************************************
      *  WEBSERVICE INVOCATION OF COMMON GEN UPLOAD - HOLDING TABLES
      *
      * -----------------------------------------------------------
      * THIS CONTROL PROGRAM READS THE WEBSERVICE DATA AND
      * CALLS THE GENERIC UPLOAD PREFORMAT PROG.
      * IF THIS IS SUCCESSFUL CALLS THE GENERIC UPLOAD PROG.
      * IF AN ERROR COMES BACK WILL ISSUE A CICS ROLLBACK
      **************************************************************
      *         AMENDMENT HISTORY
      ***************************************************************
      *  DATE......  BY..  AMENDMENT................................
      *  ----        --    ---------
      *
R94794*  13/10/2009  APJN  NEW PROGRAM
      *                    R94794 RTU
      *                        - CONVERT TO WEBSERVICE INVOCATION
      *                        - ADD FILESEQUENCE & CLIENTID
MAZD  *
MAZD  *  29/04/2010  MAZD  LOG THE RETURNED PREMIUM
      *
R19247*
R19247*  20/09/2010  MKXP  Fix setting of WSSP-CICS-ENV.
R17406*
R17406*  19/10/2010  MKXP  Fix Client-ID problem.
R02847*  28/05/2012  KJYK  RECOMPILE FOR SOAPHD
R12606*  07/04/2015  KAUS  Project COMET
      *
R22787*  16/08/2017  UHXA  RTU Commercial
R22787*                    - Stop ALIVE from using PIGENUP1
R22787*
      ***************************************************************
      *
      *
       ENVIRONMENT DIVISION.
       DATA DIVISION.
      *
       WORKING-STORAGE SECTION.
       01  WSAA-PROGNAME                    PIC X(08) VALUE 'PIGENUP1'.
       01  D-SGCPFMSG                       PIC X(08) VALUE 'SGCPFMSG'.
       01  D-SGCPDMSG                       PIC X(08) VALUE 'SGCPDMSG'.
       01  D-SGCPVEDI                       PIC X(08) VALUE 'SGCPVEDI'.
       01  D-SGSCVLNK                       PIC X(8)  VALUE 'SGSCVLNK'.
       01  D-WEB-PROGS.
          05  D-PWCICSAI                    PIC X(8)  VALUE 'PWCICSAI'.
          05  D-SIMSGSTS                    PIC X(8)  VALUE 'SIMSGSTS'.
          05  D-SGSETADR                    PIC X(8)  VALUE 'SGSETADR'.
          05  D-SGTOTERR                    PIC X(8)  VALUE 'SGTOTERR'.
          05  D-SGCPAPGU                    PIC X(8)  VALUE 'SGCPAPGU'.
          05  D-SGCPREFF                    PIC X(8)  VALUE 'SGCPREFF'.
R12606    05  D-SGCHKBNK                    PIC X(8)  VALUE 'SGCHKBNK'.

       01  WA-WEB-STUFF.
          05  WA-DFHWS-DATA                PIC X(10) VALUE 'DFHWS-DATA'.
          05  WA-IX                        PIC S9(04) COMP VALUE +0.
          05  WA-LAST-MSG-IX               PIC S9(04) COMP VALUE +0.
          05  WA-MAX                       PIC S9(04) COMP VALUE +50.
          05  WA-ERROR-FLAG                PIC X(01) VALUE SPACE.
          88   FATAL-ERROR                           VALUE 'Y'.
          05  WA-RESP                      PIC S9(8) COMP VALUE +0.
          05  WA-FROM-LENGTH               PIC S9(9) COMP.

MAZD   01  WS-GENERAL.
MAZD       05  WS-DISPLAY                PIC 9(7).99.
MAZD

       01  W-MSG.
           05  W-PROG                    PIC X(8) VALUE SPACES.
           05  FILLER                    PIC X(2) VALUE ' ('.
           05  W-TASK-ID                 PIC 9(7).
           05  FILLER                    PIC X(4) VALUE ') - '.
           05  W-FIELD                   PIC X(18).
           05  W-CONTENTS                PIC X(81).

       01  WEDT-RESULT.
           03  WEDT-CODE                 PIC X(04).
           03  WEDT-TEXT                 PIC X(20).

      *--  REQUEST
           COPY WQRTU.

      *--  RESPONSE
           COPY WRRTU.

      *--  WEB SERVICE MESSAGE LINKAGE
           COPY MSGSTS.

      *--  MESSAGE HEADER DATA
           COPY SOAPHD.

      *--  PWCICSAI LINKAGE
           COPY CICSWEBS.
      *--  DB2 STUFF
           COPY DB2INFO.
      *--  TOTAL
           COPY TOTAL.

      *--  GENERIC UPLOAD CALLING COPYBOOKS
           COPY WGNR.

      *--  GENERIC UPLOAD MESSAGING
           COPY CPFMSG.
           COPY CPDMSG.
      *--  TEDI PARMS
           COPY CPVEDI.
      *
      *--  SET UP FOR SCV LINK
           EXEC SQL INCLUDE L017     END-EXEC.                           <--INCL
      *                                                                  <--INCL
           EXEC SQL INCLUDE SQLCA END-EXEC.                              <---DB2
      *
       LINKAGE SECTION.
           EXEC SQL INCLUDE  WSSP01 END-EXEC.
           COPY WFMSG.
       PROCEDURE DIVISION.

       0000-MAINLINE SECTION.
      *================================================================*
      *  MAINLINE CONTROL PROCESSING
      *================================================================*
       0000-START.

           PERFORM 1000-INITIALIZE.

           IF WGNR-ERROR-FLAG = SPACE
              PERFORM 2000-CALL-PREFORMAT
           END-IF.

           IF WGNR-ERROR-FLAG = SPACE
              PERFORM 3000-CALL-POLISY-UPDATE
           END-IF.

       MAINLINE-RETURN.
           PERFORM 4000-PUT-RESPONSE.
           EXEC CICS RETURN END-EXEC.

       0000-EXIT.
           EXIT.
      /
       1000-INITIALIZE SECTION.
      *================================================================*
      *  INITIALISATION PROCESSING.
      *================================================================*
       1000-START.
      *
      * THIS INITIALISES WEB WORK AREAS AND GETS THE CONTAINERS
      * DFHWS-DATA AND SOAPHD.  THESE CONTAIN ALL THE INFO FOR THE
      * PROCESSING OF THE DATA AND FOR THE RETURN.
      *
           INITIALIZE                       CICSWEBSERVICE-CONTROL
                                            WR-IX
                                            WRRTU
                                            MSGSTATUS
                                            WGNR

      * CREATE THE AREA FOR WMSG-RECORD IN LINKAGE - SO GET STORAGE 1ST
      * SAVE THE POINTER TO THE MSG AREA TO ALLOW SGCPFMSG TO PUT MSG
      * HERE ALSO
           MOVE LENGTH OF WMSG-RECORD TO WA-FROM-LENGTH
           EXEC CICS GETMAIN
              SET     (ADDRESS OF WMSG-RECORD)
              FLENGTH (WA-FROM-LENGTH)
              RESP    (WA-RESP)
           END-EXEC
           CALL D-SGSETADR            USING WMSG-RECORD
                                            COMMAREA-DCCTRL-ADDRESS

           INITIALIZE                       WMSG-RECORD

           MOVE EIBTASKN                 TO W-TASK-ID
           MOVE WSAA-PROGNAME            TO W-PROG
                                            WSSP-PROGNAME
                                            CICSWEBSERVICE-PGM-NAME
           MOVE 'W'                      TO WSSP-FROM-SOURCE

           MOVE W-PROG                   TO W-FIELD
           MOVE 'STARTED'                TO W-CONTENTS
           PERFORM Z050-PLOG
           PERFORM Z070-PLOG-MINS
           .
      *-----------------------------------------------------------------
      *--  GET THE REQUEST MESSAGE CONTENTS
      *-----------------------------------------------------------------

           MOVE WA-DFHWS-DATA            TO CICSWEBSERVICE-NAME
           SET CICSWEBSERVICE-GET-NO-SCRIPT
                                         TO TRUE
           MOVE LENGTH OF WQRTU          TO CICSWEBSERVICE-LENGTH

           CALL D-SGSETADR            USING WQRTU
                                            CICSWEBSERVICE-PTR (1)
           END-CALL

           PERFORM Z020-CALL-PWCICSAI

      *    WA-IX WILL INDEX THE ARRAY IN THE REQUEST
           INITIALIZE                           WA-IX
      *-----------------------------------------------------------------
      *--  GET THE REQUEST HEADER CONTENTS
      *-----------------------------------------------------------------

           MOVE SOAPHDCONTAINER-NAME        TO CICSWEBSERVICE-NAME
           SET CICSWEBSERVICE-GET-NO-SCRIPT TO TRUE
           MOVE LENGTH OF SOAPHDCONTAINER   TO CICSWEBSERVICE-LENGTH

           CALL D-SGSETADR            USING SOAPHDCONTAINER
                                            CICSWEBSERVICE-PTR (1)
           END-CALL

           PERFORM Z020-CALL-PWCICSAI

R19247*================================================================*
R19247*  SET UP WSSP-CICS-ENV TO PRD, QA OR DEV
R19247*================================================================*
R19247
R19247*    EXEC CICS ASSIGN APPLID (WS-APPLID )
R19247*    END-EXEC.
R19247*    EVALUATE TRUE
R19247*    WHEN WS-PRODUCTION-REGION
R19247*        MOVE 'PRD' TO WSSP-CICS-ENV
R19247*    WHEN WS-QA-REGION
R19247*        MOVE 'QA ' TO WSSP-CICS-ENV
R19247*    WHEN OTHER
R19247*        MOVE 'DEV' TO WSSP-CICS-ENV
R19247*    END-EVALUATE
R12606*
R12606     CALL D-SGCHKBNK            USING WSSP
R12606     END-CALL

           INITIALIZE                            CPVEDI-DATA-AREA
           MOVE WQ-SOURCEID                   TO WGNR-CPVEDI-SOURCE-ID
                                                 CPVEDI-SOURCE-ID.
           MOVE WQ-PROCESSING-MODE          TO WGNR-FGNR-PROCESSING-MODE
           MOVE WA-IX                         TO WMSG-IX
R22787
R22787     IF CPVEDI-SOURCE-ID = 'A1'
R22787         INITIALIZE FMSG-AREA
R22787         MOVE 'E'                     TO FMSG-MESSAGE-TYPE
R22787         STRING 'FATAL ERROR.... '
R22787                'ALIVE POLICY WITH SOURCE ID ' CPVEDI-SOURCE-ID
R22787                ' RESTRICTED FROM USING ' WSSP-PROGNAME
R22787                 DELIMITED BY SIZE    INTO FMSG-MESSAGE
R22787         END-STRING
R22787         PERFORM 8200-CALL-SGCPFMSG
R22787         MOVE 'Y'                     TO WGNR-ERROR-FLAG
R22787         PERFORM 99999-FATAL-ERROR
R22787         PERFORM Z030-ERROR
R22787     END-IF.
R22787
      *================================================================*
      *  CALL SGCPVEDI TO RETRIEVE THE 'TEDI' SOURCE ID VARIABLES.
      *  NOTE THAT THIS INCLUDES THE TERM ID WHICH IS USED IN THE
      *  MESSAGE ROUTINES - SO DONT USE THEM BEFORE THIS CALL!
      *================================================================*

           CALL D-SGCPVEDI                 USING WSSP                   01919002
                                                 CPVEDI-DATA-AREA       01919002
           END-CALL

           IF  NOT CPVEDI-STATUZ-OK
               INITIALIZE FMSG-AREA
               MOVE 'E'                     TO FMSG-MESSAGE-TYPE
               STRING 'FATAL ERROR.... '
                      'READING TEDI ' WSSP-PROGNAME ' '
                      'USING SOURCE ID ' CPVEDI-SOURCE-ID
                       DELIMITED BY SIZE    INTO FMSG-MESSAGE
               END-STRING
               PERFORM 8200-CALL-SGCPFMSG
               MOVE 'Y'                     TO WGNR-ERROR-FLAG
      *        CANT SEND A MESSAGE AS WE DONT HAVE THE TERMINAL?
      *        PWWEBHD1 WILL SET IT TO 'WEBT' SO USE THAT ALSO?
               PERFORM 99999-FATAL-ERROR
               PERFORM Z030-ERROR
           ELSE
              MOVE CPVEDI-AUDIT-TERM        TO WSSP-TERM-ID
           END-IF
           .
       1000-EXIT.
           EXIT.

      /
       2000-CALL-PREFORMAT SECTION.
      *================================================================*
      *  CALL PREFORMAT MODULE
      *================================================================*
       2000-START.

           MOVE 'TRANSFER CTRL TO '   TO W-FIELD
           MOVE D-SGCPREFF            TO W-CONTENTS
           PERFORM Z050-PLOG
           CALL  D-SGCPREFF    USING DFHEIBLK
                                     WSSP
                                     WGNR
                                     WQRTU
                                     CPVEDI-DATA-AREA
           END-CALL.


           IF WGNR-ERROR-FLAG = SPACE
      *================================================================*
      *  FORMAT SUCCESSFUL PRE-FORMAT MESSAGE
      *================================================================*

              INITIALIZE FMSG-AREA
              MOVE '*** PRE-FORMATTING HAS COMPLETED SUCCESSFULLY ***'
                                              TO FMSG-MESSAGE
              SET MSG-SUCCESS               TO TRUE
              MOVE SPACES           TO MSG-EXT-STATUS-POLISY-CODE
              MOVE FMSG-MESSAGE     TO MSG-EXT-STATUS-POLISY-DESC
              PERFORM Z080-CALL-SIMSGSTS
              PERFORM 8200-CALL-SGCPFMSG
              EXEC CICS SYNCPOINT END-EXEC
              MOVE WMSG-IX      TO   WA-LAST-MSG-IX
           ELSE
              PERFORM 99999-FATAL-ERROR
              PERFORM 2500-PREP-ERROR-MSG
              EXEC CICS SYNCPOINT ROLLBACK END-EXEC
              PERFORM Z030-ERROR
           END-IF

      *================================================================*
      *  STORE ERROR MESSAGES INTO CONTAINER
      *================================================================*
              PERFORM VARYING WA-IX FROM 1 BY 1 UNTIL
             (WA-IX > WMSG-IX)
              IF (WA-IX > 50)
                 CONTINUE
              ELSE
                 MOVE WMSG-MESSAGE-TYPE (WA-IX)
                                        TO WR-MESSAGE-TYPE (WA-IX)
                 MOVE WMSG-PROGRAM-NAME (WA-IX)
                                        TO WR-PROGRAM-NAME (WA-IX)
                 MOVE WMSG-MESSAGE      (WA-IX)
                                        TO WR-MESSAGE (WA-IX)
              END-IF
      *       PERFORM Z080-CALL-SIMSGSTS
      *       PERFORM 8220-SET-RESPONSE-MSG
              END-PERFORM
              MOVE WMSG-IX                       TO WA-LAST-MSG-IX
      *================================================================*
      *  SET RESPONSE DETAILS
      *================================================================*
              MOVE WQ-POLICY                     TO WR-POLICYNUMBER
              MOVE WGNR-FILESEQUENCE             TO WR-FILESEQUENCE
              MOVE WQ-SOURCEID                   TO WR-SOURCEID
              MOVE WGNR-LAST-TRANS-NO            TO WR-TRANSACTIONNO
              MOVE WSSP-CLNT-KEY                 TO WR-CLIENTID
              MOVE WGNR-GROSS-PREM               TO WR-GROSS-PREMIUM
              .

       2000-EXIT.
           EXIT.
      /
       2500-PREP-ERROR-MSG SECTION.

           PERFORM VARYING WA-IX FROM 1 BY 1 UNTIL
             (WA-IX > WMSG-IX)

              IF (WA-IX > 10)
                 CONTINUE
              ELSE
                 IF WMSG-ERROR-MESSAGE (WA-IX)
                    MOVE WMSG-MESSAGE (WA-IX)
                                       TO MSG-EXT-STATUS-DESC
                    PERFORM Z080-CALL-SIMSGSTS
                 END-IF
              END-IF

           END-PERFORM.

       2500-EXIT.
           EXIT.
      /

       3000-CALL-POLISY-UPDATE SECTION.
      *================================================================*
      *  CALL UPDATE    MODULE
      *================================================================*
           MOVE 'TRANSFER CTRL TO '   TO W-FIELD
           MOVE D-SGCPAPGU            TO W-CONTENTS
           PERFORM Z050-PLOG

           CALL  D-SGCPAPGU    USING DFHEIBLK
                                     WSSP
                                     WGNR
           END-CALL.

           IF WGNR-ERROR-FLAG = SPACE
           AND DB2-FATAL-FLAG           = 'N'
      *================================================================*
      *  FORMAT SUCCESSFUL UPDATE     MESSAGE
      *================================================================*

              INITIALIZE DMSG-AREA
              MOVE '*** GENERIC UPLOAD HAS COMPLETED SUCCESSFULLY ***'
                                       TO DMSG-MESSAGE
              SET MSG-SUCCESS          TO TRUE
              MOVE SPACES              TO MSG-EXT-STATUS-POLISY-CODE
              MOVE DMSG-MESSAGE        TO MSG-EXT-STATUS-POLISY-DESC
              PERFORM Z080-CALL-SIMSGSTS
              PERFORM 8300-CALL-SGCPDMSG
              EXEC CICS SYNCPOINT END-EXEC

R17406        IF WGNR-CLIENTID NOT = SPACES
R17406            STRING WSAA-PROGNAME
R17406                   ' REPLACE CLNT-KEY = ' WSSP-CLNT-KEY
R17406                   ' BY CLIENTID= ' WGNR-CLIENTID
R17406            DELIMITED BY SIZE
R17406            INTO  DMSG-MESSAGE
R17406            MOVE 'W' TO DMSG-MESSAGE-TYPE
R17406            PERFORM 8300-CALL-SGCPDMSG
R17406            MOVE WGNR-CLIENTID TO WSSP-CLNT-KEY
R17406        END-IF

              IF   WGNR-CLIENTID (1:1) = 'C'
              AND  WGNR-CLIENTID (3:2) NOT = SPACES
              AND (WGNR-CLIENTID (2:1) = '1' OR '6')
              AND  WGNR-CLIENTID (5:7) NOT = SPACES
              AND  WSSP-CLNT-KEY (1:1) = 'C'
              AND  WSSP-CLNT-KEY (3:2) NOT = SPACES
              AND (WSSP-CLNT-KEY (2:1) = '1' OR '6')
              AND  WSSP-CLNT-KEY (5:7) NOT = SPACES
              AND WGNR-CLIENTID NOT = WSSP-CLNT-KEY
                  PERFORM 5000-LINK-CLIENTS
              END-IF

           ELSE
              PERFORM 99999-FATAL-ERROR
              PERFORM 2500-PREP-ERROR-MSG
      ******* THE FOLLOWING SYNPOINT ROLLBACK IS NOT REQUIRED
      ******* ANYMORE AS IT HAS BEEN DONE IN THE SUBROUTINE
      ******* EXEC CICS SYNCPOINT ROLLBACK END-EXEC
              PERFORM Z030-ERROR
           END-IF.

       3000-STORE.
      *================================================================*
      *  STORE ERROR MESSAGES INTO CONTAINER
      *================================================================*
           PERFORM VARYING WA-IX FROM WA-LAST-MSG-IX  BY 1 UNTIL
             (WA-IX > WMSG-IX)
              IF (WA-IX > 50)
                 CONTINUE
              ELSE
                 MOVE WMSG-MESSAGE-TYPE (WA-IX)
                                        TO WR-MESSAGE-TYPE (WA-IX)
                 MOVE WMSG-PROGRAM-NAME (WA-IX)
                                        TO WR-PROGRAM-NAME (WA-IX)
                 MOVE WMSG-MESSAGE      (WA-IX)
                                        TO WR-MESSAGE (WA-IX)
              END-IF

           END-PERFORM.

       3000-EXIT.
           EXIT.
      /
R84794 4000-PUT-RESPONSE  SECTION.
      *-------------------------------------------------------------
      *    SAVE THE RESPONSE MESSAGE CONTENTS
      *    AS A DIFFERENT CONTAINER TO PASS TO NEXT PROG
      *-------------------------------------------------------------

           MOVE WSSP-POLY-KEY (2:12)     TO WR-POLICYNUMBER.
           MOVE WSSP-CLNT-KEY            TO WR-CLIENTID.

           MOVE WGNR-FILESEQUENCE        TO WR-FILESEQUENCE.
           MOVE WGNR-CPVEDI-SOURCE-ID    TO WR-SOURCEID.
           MOVE WGNR-LAST-TRANS-NO       TO WR-TRANSACTIONNO.
           MOVE WGNR-GROSS-PREM          TO WR-GROSS-PREMIUM.

           SET CICSWEBSERVICE-PUT-NO-SCRIPT
                                         TO TRUE
           MOVE WA-DFHWS-DATA            TO CICSWEBSERVICE-NAME
           MOVE LENGTH WRRTU             TO CICSWEBSERVICE-LENGTH

           CALL D-SGSETADR            USING WRRTU
                                            CICSWEBSERVICE-PTR (2)
           END-CALL

           CALL D-PWCICSAI            USING DFHEIBLK
                                            WSSP
                                            CICSWEBSERVICE-CONTROL
           END-CALL.
MAZD
MAZD       PERFORM Z070-PLOG-MINS
MAZD       MOVE 'GROSS PREMIUM'          TO W-FIELD
MAZD       MOVE WR-GROSS-PREMIUM         TO WS-DISPLAY
MAZD       MOVE WS-DISPLAY               TO W-CONTENTS
MAZD       PERFORM Z050-PLOG
MAZD       PERFORM Z070-PLOG-MINS
MAZD       .

       4000-EXIT.
           EXIT.
      /
       5000-LINK-CLIENTS SECTION.

      *    SET UP AND PERFORM CALL TO SGSCVLNK

           MOVE WSSP-CLNT-KEY          TO WR-CLIENTID.
      *
           MOVE WSSP-CLNT-KEY (2:1)    TO WSSP-COMPANY.
           MOVE WSSP-CLNT-KEY (3:2)    TO WSSP-DEPARTMENT.
           MOVE WR-SOURCEID            TO WSSP-USER-NAME.

           MOVE 'N'                    TO DB2-FATAL-FLAG.

           MOVE 'TRANSFER CTRL TO '    TO W-FIELD.
           MOVE D-SGSCVLNK             TO W-CONTENTS.
           PERFORM Z050-PLOG.

           MOVE WR-CLIENTID            TO R017-CLNT-KEY-T.
           MOVE WGNR-CLIENTID          TO R017-CLNT-KEY-F.
           MOVE 'A'                    TO R017-BATCH-ACTION.
           MOVE 'D'                    TO R017-ACTION.
           MOVE R017-L017-REC          TO COMMAREA-RREC.

           MOVE 'A'                    TO WSSP-BATCH-ACTION.
           MOVE 'D'                    TO WSSP-ACTION.

           CALL D-SGSCVLNK          USING WSSP                          01919002
                                          R017-L017-REC                 01919002
                                          WEDT-RESULT                   01919002
           END-CALL.

           IF WEDT-RESULT NOT = O-K
               INITIALIZE FMSG-AREA
               MOVE 'W'                TO FMSG-MESSAGE-TYPE
               STRING 'WARNING - IN LINKING CLIENTS ' WSSP-CLNT-KEY
                      ' AND ' WGNR-CLIENTID
                       DELIMITED BY SIZE    INTO FMSG-MESSAGE
               END-STRING
               PERFORM 8200-CALL-SGCPFMSG
               INITIALIZE FMSG-AREA
               MOVE 'W'                TO FMSG-MESSAGE-TYPE
               STRING 'REASON - ' WEDT-RESULT
                       DELIMITED BY SIZE    INTO FMSG-MESSAGE
               END-STRING
               PERFORM 8200-CALL-SGCPFMSG
           END-IF.

       5000-EXIT.
           EXIT.
      /
       8200-CALL-SGCPFMSG SECTION.
      *================================================================*
      *  CALL MESSAGE WRITE/FORMAT SUBROUTINE SGCPFMSG.
      *================================================================*
       8200-START.

           MOVE WSAA-PROGNAME                 TO FMSG-PROGRAM-NAME.
      *   SKIP DUMMY DISPLAY MESSAGES AND ONLY REPORT REAL ONES
      *    IF FMSG-MESSAGE (1:2) NOT = '**'
      *       PERFORM 8220-SET-RESPONSE-MSG
      *    END-IF

           CALL D-SGCPFMSG                 USING WSSP
                                                 FMSG-PARMS-REC
           END-CALL.

       8200-EXIT.
           EXIT.
      /
       8210-CALL-SIMSGSTS-ERR SECTION.
      *================================================================*
      *  CALL HEADER RESPONSE AND ALSO SET THE BODY MESSAGE
      *================================================================*
           SET MSG-REJECTED      TO TRUE
           SET MSG-DATAERROR     TO TRUE
           MOVE FMSG-MESSAGE     TO MSG-EXT-STATUS-DESC
           PERFORM Z080-CALL-SIMSGSTS
           .
       8210-EXIT.
           EXIT.
      /
       8300-CALL-SGCPDMSG SECTION.
      *================================================================*
      *  CALL MESSAGE WRITE/FORMAT SUBROUTINE SGCPDMSG.
      *================================================================*
       8300-START.

           MOVE WSAA-PROGNAME          TO DMSG-PROGRAM-NAME.
           CALL D-SGCPDMSG          USING WSSP
                                          DMSG-PARMS-REC
           END-CALL.

       8300-EXIT.
           EXIT.
      /
       99999-FATAL-ERROR SECTION.
      *================================================================*
      *  PERFORM ERROR HANDLING (ROLLBACK) WHEN AN ERROR IS ENCOUNTERED
      *================================================================*
       99999-START.

           INITIALIZE FMSG-AREA.
           MOVE '*******************************' TO FMSG-MESSAGE.
           PERFORM 8200-CALL-SGCPFMSG.
           MOVE 'E'  TO FMSG-MESSAGE-TYPE
           MOVE '*** FATAL ERROR HAS OCCURED ***' TO FMSG-MESSAGE.
           PERFORM 8210-CALL-SIMSGSTS-ERR.

           PERFORM 8200-CALL-SGCPFMSG.
           MOVE 'E'  TO FMSG-MESSAGE-TYPE
           MOVE '*** DATABASE ROLLED BACK    ***' TO FMSG-MESSAGE.
           PERFORM 8200-CALL-SGCPFMSG.
           MOVE '*** NO UPDATES TOOK PLACE   ***' TO FMSG-MESSAGE.
           PERFORM 8200-CALL-SGCPFMSG.
           MOVE '*******************************' TO FMSG-MESSAGE.
           PERFORM 8200-CALL-SGCPFMSG.

       99999-EXIT.
            EXIT.
      /
      *
      * UTILITY SECTIONS FOR WEBSERVICES
      *
       Z010-TOTAL-ERROR SECTION.
      *-----------------------------------------------------------------
      *--  Call SGTOTERR
      *-----------------------------------------------------------------

           CALL D-SGTOTERR            USING WSSP
                                            SQLCA
                                            DB2-INFO
                                            BY CONTENT
                                            'TOTERR  '
                                            BY REFERENCE
                                            TOTAL-PARAMS
           END-CALL.

       Z010-EXIT.
           EXIT.
      /
       Z020-CALL-PWCICSAI SECTION.
      *-----------------------------------------------------------------
      *--  Call PWCICSAI
      *-----------------------------------------------------------------
           CALL D-PWCICSAI            USING DFHEIBLK
                                            WSSP
                                            CICSWEBSERVICE-CONTROL
           END-CALL.

       Z020-EXIT.
           EXIT.
      /
       Z030-ERROR SECTION.
      *-----------------------------------------------------------------
      *--  CALL SOAPFAULT
      *-----------------------------------------------------------------

           PERFORM Z050-PLOG
           MOVE W-CONTENTS               TO CICSWEBSERVICE-LOG-MESSAGE
           PERFORM Z040-SOAPFAULT.

       Z030-EXIT.
           EXIT.
      /
       Z040-SOAPFAULT SECTION.
      *-----------------------------------------------------------------
      *--  ISSUE SOAPFAULT
      *-----------------------------------------------------------------

           SET CICSWEBSERVICE-FAULT      TO TRUE
           CALL D-PWCICSAI            USING DFHEIBLK
                                            WSSP
                                            CICSWEBSERVICE-CONTROL
           END-CALL.

       Z040-EXIT.
           EXIT.
      /
       Z050-PLOG SECTION.
      *-----------------------------------------------------------------
      *--  WRITE PLOG
      *-----------------------------------------------------------------

           IF  WSSP-HELP-KEY = 'PLOG'
               SET CICSWEBSERVICE-PLOG   TO TRUE
               MOVE W-MSG                TO CICSWEBSERVICE-LOG-MESSAGE
               CALL D-PWCICSAI        USING DFHEIBLK
                                            WSSP
                                            CICSWEBSERVICE-CONTROL
               END-CALL
           END-IF.

       Z050-PLOG-EXIT.
           EXIT.
      /
       Z060-PLOG-EQS SECTION.
      *-----------------------------------------------------------------
           IF  WSSP-HELP-KEY = 'PLOG'
               MOVE '==================' TO W-FIELD
               MOVE '==================' TO W-CONTENTS
               PERFORM Z050-PLOG
           END-IF.

       Z060-EXIT.
           EXIT.
      /
       Z070-PLOG-MINS SECTION.
      *-----------------------------------------------------------------

           IF WSSP-HELP-KEY = 'PLOG'
              MOVE '------------------'  TO W-FIELD
              MOVE '------------------'  TO W-CONTENTS
              PERFORM Z050-PLOG
           END-IF.

       Z070-EXIT.
           EXIT.
      /
       Z080-CALL-SIMSGSTS SECTION.
      *-----------------------------------------------------------------

           CALL D-SIMSGSTS            USING DFHEIBLK
                                            WSSP
                                            MSGSTATUS
           END-CALL

           MOVE 'AFTER SIMSGSTS '    TO W-FIELD
           MOVE MSG-RETURN-CODE      TO W-CONTENTS
           PERFORM Z050-PLOG.

       Z080-EXIT.
           EXIT.

