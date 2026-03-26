      $set dir($PROJ_DIRECTIVES/SQL.dir)
      $set dir($PROJ_DIRECTIVES/Default1.dir)
       IDENTIFICATION DIVISION.
       PROGRAM-ID.                     SGCPUCTP.                         <--PGID
       AUTHOR.                         IEXG
      *************************************************************
      *REMARKS.
      *
      *   THIS SUBROUTINE IS TO UPDATE CTP INSURANCE
      *
      *   This subroutine reads POVCPTP holding table to create
      *   CTP risk.
      *
      *************************************************************
      *                 AMENDMENT  HISTORY
      *************************************************************
      *
R95993* 26/11/09  EG   INITIAL VERSION.
      *
R01006* 16/08/11  UJYP IR 20110413-021-04. Store the GST-REG flag on
      *                RSKWTP as well as on POLHBN. Also populate the
      *                RSKWTP-STAT-DEC field with 'N' in all cases.
      *
R02164* 26/10/11  JRXC INC 158563. pass system date to the Date-Effect
      *                field
      *
R02331* 20/01/12  UJYP IR 20110725-205-04 / Project 1193 - Fleet
      *                Alternative Rating. Call SGAGTRAT to get the
      *                rating code, fleet flag and dlr-in-stock flag.
      *
R08899* 07/01/13  UMYH  PR 1161 - CTP Drives Rewrite
      *
R12180* 23/09/14  MDZR  PR 1252 - CTP RTI
      *
R14091* 09/04/15  SKYA  Commercial Rating Rebuild Project
R14091*                 - Initialize and Recompile for CPRSK copybook
      *
R21585* 27/03/17  SPYC  PR 1335 - NSW CTP Reform
R21585*                 - Select POVRTVHUS to get Usage-Typ.
      *
R26015* 24/05/18  UJYP  Project 1335 NSW Scheme Reform Streams 3 and 4.
      *                 Add TAXI-OPT-IN-CODE.
      *
R24176*  18/07/18  ICYJ   PROJECT 1335 NSW SCHEME REFORM STREAM 3
R24176*                   - ADD NEW RSKWTP FIELDS
R24176*  26/09/18  SPYC   - Call SGAGTRAT with function '3' for 'DIR'
      *
R29046* 07/03/19  UJYP  Project 1335 NSW Scheme Reform - Seasonal
      *                 registration. Add new field RMS-REGO-TYP.
      *
R31807* 12/01/20  JSKL  NVIC
      *
S40934* 09/03/22  IKYT  1541-WEBCTP remediation
S40934*                 Add Rating Code field
S71022* 28/07/22  IJHR  P1557-NSW CTP Demerit Point Interface changes.
E93845* 14/11/22  IJHR   IR 20220802-741-04
E93845*                  - NSW CTP: eGreen/NSW CTP payments remediation 
E93845*                  - RECOMPILE FOR RTARNONL COPYBOOK
      *
D22411* 02/03/23  LPXR  IR20220802-741-04                              *
      *                 INC-9642 - NSW CTP: eGreen/NSW CTP payments    *
      *                 remediation 
P48598* 09/11/23  SPYC  IR 20230801-129-04 – NSW CTP Demerit Group
P48598*
      *************************************************************
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
      *
      /
       DATA DIVISION.
      *
       WORKING-STORAGE SECTION.
       01  WSAA-PROGRAM-WS.
           03  WSAA-SUBR                  PIC X(08) VALUE 'SGCPUCTP'.
           03  D-SGU482UP                 PIC X(08) VALUE 'SGU482UP'.
           03  D-SGRTAONL                 PIC X(08) VALUE 'SGRTAONL'.
R02331     03  D-SGAGTRAT                 PIC X(08) VALUE 'SGAGTRAT'.
R31807     03  D-SGGETDTA                 PIC X(08) VALUE 'SGGETDTA'.

R02164 01  WS-SYSDATE.
R02164     03  WS-SYSDATE-YY              PIC 9(02).
R02164     03  WS-SYSDATE-MM              PIC 9(02).
R02164     03  WS-SYSDATE-DD              PIC 9(02).

R02164 01  WS-DATE-EFFECT.
R02164     03  WS-EFFECT-CC               PIC 9(02).
R02164     03  WS-EFFECT-YY               PIC 9(02).
R02164     03  WS-EFFECT-MM               PIC 9(02).
R02164     03  WS-EFFECT-DD               PIC 9(02).
R02164 01  WS-DATE-EFFECT-N REDEFINES WS-DATE-EFFECT PIC 9(08).

R21585 01  WS-DB2-DATE.
R21585     03  WS-DATE-DD                 PIC 9(02).
R21585     03  WS-DATE-DOT1               PIC X(01) VALUE '.'.
R21585     03  WS-DATE-MM                 PIC 9(02).
R21585     03  WS-DATE-DOT2               PIC X(01) VALUE '.'.
R21585     03  WS-DATE-YYYY               PIC 9(04).

R24176 01  WS-DIRECT-RATE                 PIC X(03) VALUE 'DIR'.
R02331 01  WS-RATING-CODE                 PIC X(03).
R02331 01  WS-FLEET                       PIC X(01).
R02331 01  WS-DLR-IN-STOCK                PIC X(01).

R14091 01  WS-SUB                         PIC 9(02) VALUE 0.
R31807 01  WSAA-INSURANCE-CLASS           PIC X(02).
R31807     88  CLASS-1                    VALUE '01'.
R31807     88  CLASS-3C                   VALUE '02'.

      ****************************************************************** <--INIT
      * COMMON WORKING STORAGE.
      ****************************************************************** <--INIT

           EXEC SQL INCLUDE CPULINKW END-EXEC.

R02331 01  ERRORS.
R02331     03  E229                        PIC X(04) VALUE 'E229'.

R31807     COPY GETDTA.
           COPY U482.
           COPY RTARNONL.
R02331     COPY AGTRAT.
      *================================================================*
           EXEC SQL INCLUDE SQLCA END-EXEC.
           EXEC SQL INCLUDE CPTP  END-EXEC.
           EXEC SQL INCLUDE RSKWBASE END-EXEC.
           EXEC SQL INCLUDE RSKWDAT4 END-EXEC.
R21585     EXEC SQL INCLUDE RTVHUS  END-EXEC.
S40934     EXEC SQL INCLUDE POLHBASE END-EXEC.
S40934     EXEC SQL INCLUDE POLHDATA END-EXEC.
S40934     EXEC SQL INCLUDE POLHRC01 END-EXEC.
      *================================================================*

      ******************************************************************
      * COMMON LINKAGE SECTION & PROCEDURE DIVISION
      ******************************************************************

           EXEC SQL INCLUDE CPULNKLE END-EXEC.

      ******************************************************************
      * COMMON 000-MAINLINE, INITIALISATION & SUBROUTINE CALLS.
      ******************************************************************

           EXEC SQL INCLUDE CPULINKP END-EXEC.


      *
      *
       1500-INITIALISE SECTION.
      **************************************************************
      *   INITIALISE ...
      **************************************************************
       1500-START.

           MOVE CPRSK-CPIN-SOURCE-ID        TO CPTP-SOURCE-ID.
           MOVE CPRSK-CPIN-TRANSACTION-NO   TO CPTP-TRANSACTION-NO.
           MOVE CPRSK-CONNECTPLUS-PRODID    TO CPTP-CONNECTPLUS-PRODID.

       1500-EXIT.
            EXIT.
      /
       2200-FORMAT-RISK-HEADER SECTION.
      **************************************************************
      * FORMAT POLISY RISK HEADER ONLINE SCREEN MAINTANENCE LINKAGE
      **************************************************************
       2200-START.
R02331
R02331     INITIALIZE AGTRAT-WORK-RECORD.
R02331     MOVE SPACES TO WS-RATING-CODE
R02331                    WS-FLEET
R02331                    WS-DLR-IN-STOCK.
R02331
R24176* SAFIRE WILL ONLY USE DIRECT RATING CODE ('DIR') FOR CTP RATING
R24176     MOVE '3'                       TO AGTRAT-FUNCTION.
R02331     MOVE CPRSK-CPIN-EFFECTIVE-DATE TO AGTRAT-EFF-DATE-9.
R24176*    MOVE WS-DIRECT-RATE            TO AGTRAT-IN-RATING-CODE.
S40934     IF  CPTP-RATING-CODE NOT = SPACES
S40934         MOVE CPTP-RATING-CODE      TO AGTRAT-IN-RATING-CODE
S40934       ELSE
S40934         MOVE WS-DIRECT-RATE        TO AGTRAT-IN-RATING-CODE
S40934     END-IF.
R02331
R02331     CALL D-SGAGTRAT USING WSSP
R02331                           AGTRAT-WORK-RECORD
R02331     END-CALL.
R02331
R02331     IF  AGTRAT-STATUZ NOT = '****'
R02331         MOVE E229                   TO WSAA-EDT-CODE
R02331         MOVE WCON-STATUS-5-FATAL    TO WSAA-EDT-STATUS
R02331         PERFORM 9100-SAVE-ERROR
R02331         GO TO 2200-EXIT
R02331     ELSE
R02331         MOVE AGTRAT-RATING-CODE (1)  TO WS-RATING-CODE
R02331         MOVE AGTRAT-FLEET (1)        TO WS-FLEET
R02331         MOVE AGTRAT-DLR-IN-STOCK (1) TO WS-DLR-IN-STOCK
R02331     END-IF.
                                                                        06585002
           INITIALIZE                          R482-U482-REC.           08575002

           MOVE 1                           TO WSAA-PAGE-NO.
           MOVE WSAA-SUBR                   TO R482-UPDATE-SUB.         08576002
           MOVE WSSP-TRAN-ID                TO R482-TRAN-ID.            08577002
           MOVE WSSP-BATCH-KEY              TO R482-BATCH-KEY.          08578002
           MOVE WSSP-POLY-KEY               TO R482-POLY-KEY.           08579002
           MOVE CPRSK-RISK-NUMBER           TO R482-RISK-NUMBER.        08586002
           MOVE CPRSK-CPIN-EFFECTIVE-DATE   TO R482-DATE-EFFECT.        08588002
           IF WSAA-NEW-RISK                                             08590002
               MOVE 0                   TO R482-DATE-TERM
           ELSE                                                         08590002
               MOVE RSKW-DATE-TERM      TO R482-DATE-TERM               08590002
           END-IF.                                                      08590002
           MOVE CPTP-RISK-CLASS             TO R482-RISK-CLASS.         08591002
           MOVE WSAA-PAGE-NO                TO R482-NO-OF-PAGES.        08593002
           MOVE WSAA-PAGE-NO                TO R482-PAGE-NUMBER.        08594002
           MOVE 'TP'                        TO R482-CODE.               08596002
           IF WSAA-NEW-RISK                                             08599002
               MOVE 'N'                     TO R482-MODE                08599002
               MOVE SPACES                  TO R482-DATA-REF-OLD        08599002
               MOVE 'A'                     TO R482-CHAIN-FLAG          08599002
           ELSE                                                         08599002
               MOVE 'O'                     TO R482-MODE                08599002
               MOVE WSAA-DATA-REF-OLD       TO R482-DATA-REF-OLD        08599002
               MOVE 'B'                     TO R482-CHAIN-FLAG          08599002
           END-IF.                                                      08599002
                                                                        08601002
           MOVE CPRSK-VALID-FLAG            TO R482-VALID-FLAG.         08601002
           MOVE WSSP-CNOTE-FLAG             TO R482-CNOTE-FLAG.         08601002
           MOVE WSSP-CNOTE-NUMBER           TO R482-CNOTE-NO.           08601002
           MOVE CPRSK-RISK-CN-FLAG          TO R482-RISK-CN-FLAG.       08601002

      **************************************************************    08640002
      *  TRANSTYPE = 'N',, 'E' (EP), 'J' (RP),                          08642002
      **************************************************************    08644002
           MOVE CPRSK-TRANS-TYPE            TO R482-TRANS-TYPE.         08645002
           MOVE CPRSK-POLY-TRAN-NO          TO R482-TRANS-NO.           08649002
                                                                        08649002
      **************************************************************    08640002
      *  SCREEN FIELDS                                                  08642002
      **************************************************************    08644002
           MOVE CPTP-CERT-NO                TO R482-CERT-NO-TP.         08007400
           MOVE CPTP-CTRL-DGT               TO R482-CTRL-DGT-TP.        08007400
           MOVE 'M'                         TO R482-PREFIX-TP.          08007400
           MOVE WSSP-COMPANY                TO R482-COMPANY-TP.
           MOVE CPXVEH-REGO-NUMBER          TO R482-REGO-NO-TP.
           MOVE CPTP-OWNER                  TO R482-OWNER-TP.
           MOVE CPXVEH-GARAGING-ADDRESS     TO R482-ADDRESS-TP.
           MOVE CPXVEH-POSTCODE             TO R482-POSTCODE-TP.
           MOVE CPXVEH-STATE                TO R482-RISK-STAT-TP.
R02331*****MOVE CPTP-FLEET                  TO R482-FLEET-TP.
S40934*    MOVE WS-FLEET                    TO R482-FLEET-TP.
S40934     IF  CPTP-RATING-CODE NOT = SPACES
S40934         MOVE CPTP-FLEET              TO R482-FLEET-TP
S40934       ELSE
S40934         MOVE WS-FLEET                TO R482-FLEET-TP
S40934     END-IF.
           MOVE CPXVEH-MANUFACTURE-YEAR     TO R482-YR-MODEL-TP.
           MOVE CPXVEH-MAKE                 TO R482-VEH-MANUF-TP.
           MOVE CPXVEH-MODEL                TO R482-VEH-MODEL-TP.
           MOVE CPTP-REGO-STAT              TO R482-REGO-STAT-TP.
           MOVE CPTP-RTA-ID                 TO R482-RTA-ID-TP.
           MOVE CPXVEH-VIN                  TO R482-VIN-NO-TP.
           MOVE CPXVEH-CHASSIS-NO           TO R482-CHASSIS-TP.
           MOVE CPXVEH-ENGINE-NO            TO R482-ENG-NO-TP.
           MOVE CPXVEH-SHAPE                TO R482-SHAPE-TP.
           MOVE CPXVEH-SHAPE                TO R482-SHAPE-TP.
           MOVE CPTP-RATE-IND               TO R482-RATE-IND-TP.
R21585*    MOVE CPTP-USAGE-TYP              TO R482-USAGE-TYP-TP.
R21585     PERFORM 2300-GET-USAGE-TYP.
           MOVE CPTP-INS-CODE               TO R482-INS-CODE-TP.
R08899*    MOVE CPXVEH-TARE                 TO R482-TARE-TP.
           MOVE CPXVEH-ENG-CAP              TO R482-ENG-CAP-TP.
           MOVE CPXVEH-SEAT-CAP             TO R482-SEAT-CAP-TP.
           MOVE CPTP-PREM-INCR              TO R482-PREM-INCR-TP-9.
           MOVE CPTP-PREM-DECR              TO R482-PREM-DECR-TP-9.
                                                                        08704002
           MOVE CPTP-DOB                    TO WSAA-DATE-DB2.           08704002
           PERFORM CONVERT-DB2-TO-DMY.
           MOVE WSAA-DATE-DMY               TO R482-DOB-TP.             08708002

           MOVE CPTP-CAMPAIGN-NO            TO R482-CAMPAIGN-NO.
           MOVE CPTP-ORIG-REG               TO R482-ORIG-REG-TP.
           MOVE CPXVEH-GVM                  TO R482-GVM-TP.

           MOVE CPTP-YOUNGEST-DOB           TO WSAA-DATE-DB2.           08704002
           PERFORM CONVERT-DB2-TO-DMY.
           MOVE WSAA-DATE-DMY               TO R482-YOUNGEST-DOB-TP.    08708002

           MOVE CPXVEH-GLASS-CODE           TO R482-GLASS-NVIC.
           MOVE CPTP-MOVE-VIOLAT-IND        TO R482-MOVE-VIOLAT-IND.
           MOVE CPTP-AT-FAULT-CLM-IND       TO R482-AT-FAULT-CLM-IND.
P48598*    IF   R482-AT-FAULT-CLM-IND = 'N'
P48598*         MOVE '0'                    TO R482-AT-FAULT-CLM-IND 
P48598*    ELSE IF R482-AT-FAULT-CLM-IND = 'Y'
P48598*            MOVE '1'                 TO R482-AT-FAULT-CLM-IND   
P48598*         END-IF
P48598*    END-IF.           
           MOVE CPTP-IRS-IND                TO R482-IRS-IND.
           MOVE CPXVEH-SUBURB               TO R482-GARAGED-SUBURB.
           MOVE CPTP-ORIG-OWNER-IND         TO R482-ORIG-OWNER-IND.
R31807     MOVE CPTP-INS-CODE(2:2)          TO WSAA-INSURANCE-CLASS.
R31807     IF  R482-GLASS-NVIC  NOT = SPACE
R31807     AND (CLASS-1 OR CLASS-3C)
R31807         PERFORM 2400-GET-RATE-CHART
R31807     END-IF.
R08899*    MOVE CPXVEH-GLASS-POWER          TO R482-GLASS-POWER.
R08899*    MOVE CPTP-RATE-CHART             TO R482-RATE-CHART.
R08899*    MOVE CPXVEH-GLASS-WEIGHT         TO R482-GLASS-WEIGHT.
R02331*****MOVE CPTP-DLR-IN-STOCK           TO R482-DLR-IN-STOCK.
R02331     MOVE WS-DLR-IN-STOCK             TO R482-DLR-IN-STOCK.
           MOVE CPTP-REG-USAGE              TO R482-REG-USAGE.
R08899*    MOVE CPTP-RTA-USE                TO R482-RTA-USE.
           MOVE CPTP-VIN-FLAG               TO R482-VIN-FLAG.
           MOVE CPTP-RTA-CUST-ID            TO R482-RTA-CUST-ID.
           MOVE CPTP-COURTESY-NAME          TO R482-COURTESY-NAME.

           MOVE CPTP-REG-END-DATE           TO R482-REG-END-DATE.
           MOVE CPTP-REG-DURATION           TO R482-REG-DURATION.
S40934*    Duration defaults to 12 on POLH01 so update it if different
S40934     IF  CPTP-REG-DURATION < 12
S40934         PERFORM 8600-UPDATE-POLH01
S40934     END-IF.
R01006     MOVE CPRSK-CPIN-ABN-REG-GST      TO R482-ITC-FLAG.
R01006     MOVE 'N'                         TO R482-STAT-DEC.
R02331     MOVE WS-RATING-CODE              TO R482-RATING-CODE.
R12180     MOVE CPTP-LICENCE-NO             TO R482-LICENCE-NO.
R12180     MOVE CPTP-PHOTO-CARD-NO          TO R482-PHOTO-CARD-NO.
R12180     IF CPTP-RMS-OVERRIDE-IND = 'Y'
R12180        MOVE WSSP-USER                TO R482-RMS-OVERRIDE-USER.
R26015     MOVE CPTP-TAXI-OPT-IN-CODE       TO R482-TAXI-OPT-IN-CODE.
R24176     MOVE CPTP-MILEAGE                TO R482-MILEAGE
R24176     MOVE CPTP-YOUNGEST-GENDER        TO R482-YOUNGEST-GENDER
R24176     MOVE CPTP-YR-LICENCE             TO R482-YR-LICENCE
R24176     MOVE CPTP-AT-FAULT-IND           TO R482-AT-FAULT-IND
R24176     MOVE CPTP-LIC-CANC-SUSP          TO R482-LIC-CANC-SUSP
R24176     MOVE CPTP-OTHER-INSURANCE        TO R482-OTHER-INSURANCE.
R24176     MOVE CPTP-MOTOR-INS-DUE          TO R482-MOTOR-INS-DUE.
R24176     MOVE CPTP-RMS-CUST-TYP           TO R482-RMS-CUST-TYP.
R24176     MOVE CPTP-INSURER-CODE           TO R482-INSCD.
R24176     MOVE 'N'                         TO R482-ASSOC-BUSINESS.
R29046     MOVE CPTP-RMS-REGO-TYP           TO R482-RMS-REGO-TYP.
S71022     MOVE CPTP-DEMERIT-CONSENT        TO R482-DEMERIT-CONSENT.
S71022     MOVE CPTP-REGISTERED-OWNER       TO R482-REGISTERED-OWNER.   
S71022     MOVE CPTP-LICENCE-SURNAME        TO R482-LICENCE-SURNAME.

       2200-EXIT.
            EXIT.
      /
R21585 2300-GET-USAGE-TYP SECTION.
R21585**************************************************************
R21585*   SELECT POVRTVHUS TO GET USAGE TYPE
R21585**************************************************************
R21585 2300-START.
R21585
R21585      MOVE CPTP-REG-USAGE             TO RTVHUS-VH-REG-USE-CODE.
R21585      MOVE CPRSK-CPIN-EFFECTIVE-DATE(1:4)
R21585                                      TO WS-DATE-YYYY.
R21585      MOVE CPRSK-CPIN-EFFECTIVE-DATE(5:2)
R21585                                      TO WS-DATE-MM.
R21585      MOVE CPRSK-CPIN-EFFECTIVE-DATE(7:2)
R21585                                      TO WS-DATE-DD.
R21585      MOVE WS-DB2-DATE                TO RTVHUS-EFF-DATE.
R21585
R21585      EXEC SQL
R21585          SELECT  VHCL_USE_CODE
R21585          INTO   :RTVHUS-VH-USE-CODE
R21585          FROM    POVRTVHUS
R21585          WHERE   VHCL_REG_USE_CODE  = :RTVHUS-VH-REG-USE-CODE
R21585            AND   EFF_DATE          <= :RTVHUS-EFF-DATE
R21585            AND   EXP_DATE           > :RTVHUS-EFF-DATE
R21585          WITH UR
R21585      END-EXEC.
R21585
R21585      IF SQLCODE = 0
R21585         MOVE RTVHUS-VH-USE-CODE      TO R482-USAGE-TYP-TP
R21585      ELSE
R21585         MOVE 'LINE NO 2300'          TO DB2-TEXT
R21585         MOVE 'SELECT'                TO DB2-OPERATION
R21585         MOVE 'RTVHUS'                TO DB2-TABLE
R21585         STRING RTVHUS-VH-REG-USE-CODE
R21585                RTVHUS-EFF-DATE
R21585                DELIMITED BY SIZE   INTO DB2-KEY
R21585         PERFORM DB2-ERROR
R21585      END-IF.
R21585
R21585 2300-EXIT.
R21585      EXIT.
R21585/
R31807 2400-GET-RATE-CHART  SECTION.
R31807     MOVE SPACES               TO GETDTA-RECORD.
R31807
R31807     INITIALIZE GETDTA-RECORD.
R31807     MOVE WSSP-COMPANY         TO GETDTA-COMPANY.
R31807     SET  GETDTA-OPTION-RATECHART   TO TRUE.
R31807     MOVE R482-POLY-KEY        TO GETDTA-POLY-KEY.
R31807     MOVE R482-GLASS-NVIC      TO GETDTA-NVIC.
R31807     MOVE WSSP-DATE-INCEPT     TO GETDTA-DATE-INCEPT.
R31807     MOVE 'MTR'                TO GETDTA-VHCL-CLASS-TYPE.
R31807     CALL D-SGGETDTA USING WSSP
R31807                           GETDTA-RECORD.
R31807
R31807     IF  GETDTA-STATUZ  = '****'
R31807         MOVE GETDTA-RATE-CHART TO R482-RATE-CHART
R31807      END-IF.
R31807 2400-EXIT.
R31807      EXIT.
       2500-LOAD-RISK-HEADER SECTION.
      **************************************************************
      *   CALL POLISY RISK HEADER ONLINE SCREEN MAINTANENCE LINKAGE.
      **************************************************************
       2500-START.

           CALL D-SGU482UP               USING WSSP
                                               R482-U482-REC.

           PERFORM 7010-CREATE-RTAONL-REC.

       2500-EXIT.
            EXIT.
      /
       2600-SETUP-BTRN-SUM-INS SECTION.
      **************************************************************
      *   SETTING UP SUM INSURED THAT WILL BE USED BY SGCPBTRN ...
      **************************************************************
       2600-START.

R14091     PERFORM VARYING WS-SUB FROM 1 BY 1 UNTIL WS-SUB > 15
R14091        MOVE ZERO                     TO CPRSK-SUM-INS (WS-SUB)
R14091     END-PERFORM.

       2600-EXIT.
            EXIT.
      /
       3200-FORMAT-RISK-FOLLOWER SECTION.
      **************************************************************
      * FORMAT POLISY RISK FOLLOWER ONLINE SCREEN MAINTANENCE LINKAGE
      **************************************************************
       3200-START.
                                                                        07916002
       3200-EXIT.
            EXIT.
      /
       3500-LOAD-RISK-FOLLOWER SECTION.
      **************************************************************
      *   CALL POLISY RISK FOLLOWE ONLINE SCREEN MAINTANENCE LINKAGE.
      **************************************************************
       3500-START.
                                                                        07918104
       3500-EXIT.
            EXIT.
      /
       7000-CLEAN-UP SECTION.
      ******************************************************************
      *  COMPLETE ALL OUTSTANDING PROCESSES BEFORE TERMINATING PROGRAM
      ******************************************************************
       7000-START.

       7000-EXIT.
            EXIT.
      /
       7010-CREATE-RTAONL-REC SECTION.
      ******************************************************************
      *  COMPLETE ALL OUTSTANDING PROCESSES BEFORE TERMINATING PROGRAM
      ******************************************************************
       7010-START.

           IF CPRSK-EDT-ERROR-CNT > 0
           OR DB2-FATAL-FLAG      = 'Y'
               GO TO 7010-EXIT
           END-IF

R02164     ACCEPT WS-SYSDATE FROM DATE.
R02164     MOVE  20            TO WS-EFFECT-CC
R02164     MOVE WS-SYSDATE-YY  TO WS-EFFECT-YY
R02164     MOVE WS-SYSDATE-MM  TO WS-EFFECT-MM
R02164     MOVE WS-SYSDATE-DD  TO WS-EFFECT-DD

           INITIALIZE RTARNW-RENW-ONLINE-REC.
           MOVE WSSP-TRAN-ID                TO RTARNW-TRAN-NO.          08649002
           MOVE WSSP-BATCH-KEY              TO RTARNW-BATCH-KEY.        08649002
           MOVE WSSP-POLY-KEY               TO RTARNW-POLY-KEY.         08649002
R02164*    MOVE WSSP-DATE-EFFECT            TO RTARNW-EFFCT-DATE.       08649002
R02164     MOVE WS-DATE-EFFECT-N            TO RTARNW-EFFCT-DATE.       08649002
           MOVE WSSP-DATE-INCEPT            TO RTARNW-DATE-INCEPN.      08649002
           MOVE WSSP-DATE-EXPIRES           TO RTARNW-DATE-EXPIRES.     08649002
           MOVE 'POU011'                    TO RTARNW-RECEIPT-NO.  
D22411     MOVE CPTP-EGREEN-SENT            TO RTARNW-EGREEN-SENT.
D22411     MOVE CPTP-RMS-TRANS-ID           TO RTARNW-RMS-TRANS-ID.  
                              
                                                                        08649002

           CALL D-SGRTAONL               USING WSSP
                                               RTARNW-RENW-ONLINE-REC.

      ******************************************************************
      * There is status return from program SGRTAONL. We cannot check
      * The result of SGRTAONL.
      ******************************************************************

                                                                        08649002
       7010-EXIT.
            EXIT.
      /
       8000-GET-RISK-HEADER SECTION.
      *****************************************************************
      *  GET THE GENERIC UPLOAD RISK HEADER RECORD
      *****************************************************************
       8000-START.

           EXEC SQL                                                     00922002
            SELECT                                                      00923002
                 FILE_SEQUENCE
                ,SOURCE_ID
                ,TRANSACTION_NO
                ,TIMESTAMP_UPDATED
                ,TRANSACTION_TYPE
                ,RISK_CLASS
                ,CONNECTPLUS_PRODID
                ,POLISY_RISK_NO
                ,COVER_NO
                ,OWNER
                ,CERT_NO
                ,CTRL_DGT
                ,FLEET
                ,REGO_STAT
                ,RTA_ID
                ,RATE_IND
                ,USAGE_TYP
                ,INS_CODE
                ,PREM_INCR
                ,PREM_DECR
                ,DOB
                ,CAMPAIGN_NO
                ,ORIG_REG
                ,YOUNGEST_DOB
                ,MOVE_VIOLATION_IND
                ,AT_FAULT_CLM_IND
                ,IRS_IND
                ,ORIG_OWNER_IND
                ,RATE_CHART
                ,DLR_IN_STOCK
                ,REG_USAGE
                ,RTA_USE
                ,VIN_FLAG
                ,RTA_CUST_ID
                ,COURTESY_NAME
                ,REG_END_DATE
                ,REG_DURATION
R12180          ,LICENCE_NO
R12180          ,PHOTO_CARD_NO
R12180          ,RMS_OVERRIDE_IND
R26015          ,TAXI_OPT_IN_CODE
R24176          ,MILEAGE
R24176          ,YR_LICENCE
R24176          ,YOUNGEST_GENDER
R24176          ,AT_FAULT_IND
R24176          ,LIC_CANC_SUSP
R24176          ,OTHER_INSURANCE
R24176          ,MOTOR_INS_DUE
R24176          ,RMS_CUST_TYP
R24176          ,INSURER_CODE
R29046          ,RMS_REGO_TYP
S40934          ,RATING_CODE
S71022          ,DEMERIT_CONSENT
S71022          ,REGISTERED_OWNER
S71022          ,LICENCE_SURNAME
D22411          ,EGREEN_SENT
D22411          ,RMS_TRANS_ID
            INTO                                                        08045002
                 :CPTP-FILE-SEQUENCE
                ,:CPTP-SOURCE-ID
                ,:CPTP-TRANSACTION-NO
                ,:CPTP-TIMESTAMP-UPDATED
                ,:CPTP-TRANSACTION-TYPE
                ,:CPTP-RISK-CLASS
                ,:CPTP-CONNECTPLUS-PRODID
                ,:CPTP-POLISY-RISK-NO
                ,:CPTP-COVER-NO
                ,:CPTP-OWNER
                ,:CPTP-CERT-NO
                ,:CPTP-CTRL-DGT
                ,:CPTP-FLEET
                ,:CPTP-REGO-STAT
                ,:CPTP-RTA-ID
                ,:CPTP-RATE-IND
                ,:CPTP-USAGE-TYP
                ,:CPTP-INS-CODE
                ,:CPTP-PREM-INCR
                ,:CPTP-PREM-DECR
                ,:CPTP-DOB
                ,:CPTP-CAMPAIGN-NO
                ,:CPTP-ORIG-REG
                ,:CPTP-YOUNGEST-DOB
                ,:CPTP-MOVE-VIOLAT-IND
                ,:CPTP-AT-FAULT-CLM-IND
                ,:CPTP-IRS-IND
                ,:CPTP-ORIG-OWNER-IND
                ,:CPTP-RATE-CHART
                ,:CPTP-DLR-IN-STOCK
                ,:CPTP-REG-USAGE
                ,:CPTP-RTA-USE
                ,:CPTP-VIN-FLAG
                ,:CPTP-RTA-CUST-ID
                ,:CPTP-COURTESY-NAME
                ,:CPTP-REG-END-DATE
                ,:CPTP-REG-DURATION
R12180          ,:CPTP-LICENCE-NO
R12180          ,:CPTP-PHOTO-CARD-NO
R12180          ,:CPTP-RMS-OVERRIDE-IND
R26015          ,:CPTP-TAXI-OPT-IN-CODE
R24176          ,:CPTP-MILEAGE
R24176          ,:CPTP-YR-LICENCE
R24176          ,:CPTP-YOUNGEST-GENDER
R24176          ,:CPTP-AT-FAULT-IND
R24176          ,:CPTP-LIC-CANC-SUSP
R24176          ,:CPTP-OTHER-INSURANCE
R24176          ,:CPTP-MOTOR-INS-DUE
R24176          ,:CPTP-RMS-CUST-TYP
R24176          ,:CPTP-INSURER-CODE
R29046          ,:CPTP-RMS-REGO-TYP
S40934          ,:CPTP-RATING-CODE
S71022          ,:CPTP-DEMERIT-CONSENT
S71022          ,:CPTP-REGISTERED-OWNER
S71022          ,:CPTP-LICENCE-SURNAME
D22411          ,:CPTP-EGREEN-SENT
D22411          ,:CPTP-RMS-TRANS-ID                           
            FROM   POVCPTP                                              01035002
              WHERE  TRANSACTION_NO     = :CPTP-TRANSACTION-NO          01036002
                AND  SOURCE_ID          = :CPTP-SOURCE-ID
                AND  CONNECTPLUS_PRODID = :CPTP-CONNECTPLUS-PRODID      01037002
           END-EXEC.                                                    08103002
                                                                        08104002
           IF SQLCODE = 0                                               08105002
               CONTINUE                                                 08106002
           ELSE                                                         08107002
               MOVE '8000- SECTION '        TO DB2-TEXT
               MOVE 'SELECT'                TO DB2-OPERATION
               MOVE 'CPTP'                  TO DB2-TABLE
               STRING CPTP-SOURCE-ID
                      CPTP-TRANSACTION-NO
                      CPTP-CONNECTPLUS-PRODID
                      DELIMITED BY SIZE   INTO DB2-KEY
               PERFORM DB2-ERROR
           END-IF.                                                      08118002
                                                                          002100
       8000-EXIT.
            EXIT.
      /
       8100-GET-RISK-FOLLOWER SECTION.
      ******************************************************************
      *  GET THE GENERIC UPLOAD RISK FOLLOWER RECORD
      ******************************************************************
       8100-START.

           SET WSAA-HOLDING-CURSOR-NOT-APPLIC  TO TRUE.

       8100-EXIT.
            EXIT.
      /
       8110-CLOSE-RISK-FOLLOWER SECTION.
      ******************************************************************
      *  CLOSE THE GENERIC UPLOAD RISK FOLLOWER CURSOR
      ******************************************************************
       8110-START.

       8110-EXIT.
            EXIT.
      /
       8400-GET-POLISY-HEADER SECTION.
      ******************************************************************
      *  GET THE POLISY RISK HEADER RECORD
      ******************************************************************
       8400-START.

           EXEC SQL
               SELECT
                   TIME_CREATED
                  ,DATE_TERM
               INTO
                  :RSKW-TIME-CREATED
                 ,:RSKW-DATE-TERM
               FROM   POVRSKWTP
               WHERE  RISK_CMPNY    = :RSKW-RISK-CMPNY
               AND  RISK_BRCH       = :RSKW-RISK-BRCH
               AND  RISK_POLCY      = :RSKW-RISK-POLCY
               AND  RISK_TYP        = :RSKW-RISK-TYP
               AND  RISK_RISK_NO    = :RSKW-RISK-RISK-NO
               AND  VALID_FLAG      = :RSKW-VALID-FLAG
               AND  RISK_REMAINDER1 = :RSKW-RISK-REMAINDER1
               AND  RISK_CNOTE_TYP  = :RSKW-RISK-CNOTE-TYP
               AND  RISK_REMAINDER2 = :RSKW-RISK-REMAINDER2
               AND  DATE_EFFCT  =
                   (SELECT MAX(DATE_EFFCT)
                    FROM POVRSKWTP
                    WHERE  RISK_CMPNY  = :RSKW-RISK-CMPNY
                    AND  RISK_BRCH     = :RSKW-RISK-BRCH
                    AND  RISK_POLCY    = :RSKW-RISK-POLCY
                    AND  RISK_TYP      = :RSKW-RISK-TYP
                    AND  RISK_RISK_NO  = :RSKW-RISK-RISK-NO
                    AND  VALID_FLAG      = :RSKW-VALID-FLAG
                    AND  RISK_REMAINDER1 = :RSKW-RISK-REMAINDER1
                    AND  RISK_CNOTE_TYP  = :RSKW-RISK-CNOTE-TYP
                    AND  RISK_REMAINDER2 = :RSKW-RISK-REMAINDER2
                    AND (DATE_EFFCT    < :RSKW-DATE-EFFCT
                    OR   DATE_EFFCT    = :RSKW-DATE-EFFCT))
           END-EXEC.

           IF SQLCODE = 0
               MOVE 'TP'                    TO RSKW--RECD-CODE
               MOVE RSKW-TIME-AND-CODE      TO WSAA-DATA-REF-OLD
           ELSE
               MOVE 'LINE NO 8400'          TO DB2-TEXT
               MOVE 'SELECT'                TO DB2-OPERATION
               MOVE 'RSKWTP'                TO DB2-TABLE
               STRING RSKW-RISK-CMPNY
                      RSKW-RISK-BRCH
                      RSKW-RISK-POLCY
                      RSKW-RISK-TYP
                      RSKW-RISK-RISK-NO
                      DELIMITED BY SIZE   INTO DB2-KEY
               PERFORM DB2-ERROR
           END-IF.


       8400-EXIT.
           EXIT.
      /
       8500-GET-POLISY-FOLLOWER SECTION.
      ******************************************************************
      *  GET THE POLISY RISK FOLLOWER RECORD
      ******************************************************************
       8500-START.

       8500-EXIT.
           EXIT.
      /
S40934 8600-UPDATE-POLH01 SECTION.
S40934******************************************************************
S40934*  UPDATE THE POLISY HEADER WITH POLICY DURATION FORM CPTP
S40934******************************************************************
S40934 8600-START.
S40934*
S40934     MOVE WSSP-POLY-KEY            TO POLH01-POLY-KEY
S40934                                      POLH-DATA-KEY. 
S40934     MOVE CPTP-REG-DURATION        TO POLH01-DURATN--9. 
S40934*
S40934     EXEC SQL
S40934        UPDATE POVPOLH01
S40934        SET    DURATN              = :POLH01-DURATN
S40934          WHERE POLY_CMPNY         = :POLH01-POLY-CMPNY
S40934            AND POLY_BRCH          = :POLH01-POLY-BRCH
S40934            AND POLY_POLCY         = :POLH01-POLY-POLCY
S40934            AND POLY_TYP           = :POLH01-POLY-TYP
S40934            AND POLY_CNOTE_NO      = :POLH01-POLY-CNOTE-NO
S40934            AND POLY_REMAINDER     = :POLH01-POLY-REMAINDER
S40934            AND VALID_FLAG         = '1'
S40934     END-EXEC.
S40934*
S40934     IF SQLCODE = 0
S40934         DISPLAY 'SGCPUCTP: DURATION ' POLH01-DURATN
S40934     ELSE
S40934         MOVE 'LINE NO 8600'       TO DB2-TEXT
S40934         MOVE 'UPDATE'             TO DB2-OPERATION
S40934         MOVE 'POLH01'             TO DB2-TABLE
S40934         STRING POLH01-POLY-CMPNY
S40934                POLH01-POLY-BRCH
S40934                POLH01-POLY-POLCY
S40934                POLH01-POLY-TYP
S40934                POLH01-POLY-CNOTE-NO
S40934                POLH01-POLY-REMAINDER
S40934                DELIMITED BY SIZE   INTO DB2-KEY
S40934         PERFORM DB2-ERROR
S40934     END-IF.
S40934*
S40934 8600-EXIT.
S40934     EXIT.