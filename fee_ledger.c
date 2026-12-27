#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#include <errno.h>

#define MAX_STUDENTS 200
#define NAME_LEN 40
#define EPSILON 0.01f

typedef struct FeeAccount {
    int rollNo;
    char studentName[NAME_LEN];
    float totalFee;
    float amountPaid;
    float dueAmount;
    int isCleared; /* 1 = cleared, 0 = pending */
} FeeAccount;

/* Clears leftover characters up to newline if needed. */
static void clearInputBuffer(void) {
    int ch;
    while ((ch = getchar()) != '\n' && ch != EOF) {
        /* discard */
    }
}

/* Reads a trimmed line safely into buf. */
static void readLine(char *buf, size_t size) {
    if (fgets(buf, (int)size, stdin) == NULL) {
        buf[0] = '\0';
        return;
    }
    buf[strcspn(buf, "\r\n")] = '\0';
}

/* Reads an integer safely outside any if-condition scanf. */
static int readInt(const char *prompt, int *outVal) {
    char line[64];
    char *endPtr;
    long parsed;

    printf("%s", prompt);
    readLine(line, sizeof(line));
    if (line[0] == '\0') {
        return 0;
    }

    errno = 0;
    parsed = strtol(line, &endPtr, 10);
    if (errno != 0 || endPtr == line || *endPtr != '\0') {
        return 0;
    }

    *outVal = (int)parsed;
    return 1;
}

/* Reads a float safely outside any if-condition scanf. */
static int readFloat(const char *prompt, float *outVal) {
    char line[64];
    char *endPtr;
    float parsed;

    printf("%s", prompt);
    readLine(line, sizeof(line));
    if (line[0] == '\0') {
        return 0;
    }

    errno = 0;
    parsed = strtof(line, &endPtr);
    if (errno != 0 || endPtr == line || *endPtr != '\0' || !isfinite(parsed)) {
        return 0;
    }

    *outVal = parsed;
    return 1;
}

/* Recomputes dueAmount and isCleared with floating-point tolerance. */
static void syncAccountStatus(FeeAccount *acc) {
    float rawDue = acc->totalFee - acc->amountPaid;
    if (rawDue <= EPSILON || fabsf(rawDue) <= EPSILON) {
        acc->dueAmount = 0.0f;
        acc->amountPaid = acc->totalFee;
        acc->isCleared = 1;
    } else {
        acc->dueAmount = rawDue;
        acc->isCleared = 0;
    }
}

/* Returns index of rollNo in ledger, or -1 if not found. */
static int findAccountIndex(const FeeAccount ledger[], int count, int rollNo) {
    for (int i = 0; i < count; i++) {
        if (ledger[i].rollNo == rollNo) {
            return i;
        }
    }
    return -1;
}

/*
 * Initializes a fee account with totalFee and an optional initial deposit.
 * Pass hasInitialDeposit = 0 to default the deposit to 0.0f.
 * Returns 1 on success, 0 on validation/capacity failure.
 */
int initFeeAccount(FeeAccount ledger[], int *count, int maxStudents,
                   int rollNo, const char *name, float totalFee,
                   int hasInitialDeposit, float initialDeposit) {
    if (*count >= maxStudents) {
        printf("Error: Ledger capacity (%d) reached.\n", maxStudents);
        return 0;
    }
    if (rollNo <= 0) {
        printf("Error: Roll number must be a positive integer.\n");
        return 0;
    }
    if (findAccountIndex(ledger, *count, rollNo) != -1) {
        printf("Error: Duplicate roll number %d already exists.\n", rollNo);
        return 0;
    }
    if (totalFee < 0.0f) {
        printf("Error: Total fee cannot be negative.\n");
        return 0;
    }

    float deposit = hasInitialDeposit ? initialDeposit : 0.0f;
    if (deposit < 0.0f) {
        printf("Error: Initial deposit cannot be negative.\n");
        return 0;
    }
    if (deposit - totalFee > EPSILON) {
        printf("Error: Initial deposit (%.2f) exceeds total fee (%.2f).\n",
               deposit, totalFee);
        return 0;
    }

    FeeAccount acc;
    acc.rollNo = rollNo;
    snprintf(acc.studentName, NAME_LEN, "%s",
             (name && name[0] != '\0') ? name : "Unknown");
    acc.totalFee = totalFee;
    acc.amountPaid = deposit;
    syncAccountStatus(&acc);

    ledger[*count] = acc;
    (*count)++;
    return 1;
}

/* Records an additional payment by rollNo; rejects negative or overpaying amounts. */
int recordPayment(FeeAccount ledger[], int count, int rollNo, float payment) {
    int idx = findAccountIndex(ledger, count, rollNo);
    if (idx == -1) {
        printf("Error: Account for roll number %d not found.\n", rollNo);
        return 0;
    }
    if (payment < 0.0f) {
        printf("Error: Payment amount cannot be negative.\n");
        return 0;
    }
    if (ledger[idx].isCleared) {
        printf("Info: Roll %d already has cleared dues.\n", rollNo);
        return 0;
    }
    if (payment - ledger[idx].dueAmount > EPSILON) {
        printf("Error: Payment (%.2f) exceeds remaining due (%.2f). Rejected.\n",
               payment, ledger[idx].dueAmount);
        return 0;
    }

    ledger[idx].amountPaid += payment;
    syncAccountStatus(&ledger[idx]);
    return 1;
}

/* Helper: computes late fee without mutating totalFee or ledger balances. */
float calculateLatePenalty(const FeeAccount *acc, int overdueDays, float dailyRate) {
    if (acc == NULL || acc->isCleared || overdueDays <= 0 || dailyRate < 0.0f) {
        return 0.0f;
    }
    return acc->dueAmount * dailyRate * (float)overdueDays;
}

/* Comparator for qsort: descending order by dueAmount, then rollNo ascending. */
static int cmpPendingDesc(const void *a, const void *b) {
    const FeeAccount *fa = (const FeeAccount *)a;
    const FeeAccount *fb = (const FeeAccount *)b;
    if (fb->dueAmount > fa->dueAmount + EPSILON) return 1;
    if (fa->dueAmount > fb->dueAmount + EPSILON) return -1;
    if (fa->rollNo > fb->rollNo) return 1;
    if (fa->rollNo < fb->rollNo) return -1;
    return 0;
}

/* Report A: pending balances sorted highest dueAmount first. */
void printPendingReport(const FeeAccount ledger[], int count,
                        int overdueDays, float dailyRate) {
    FeeAccount *pending = (FeeAccount *)malloc((size_t)(count > 0 ? count : 1) * sizeof(FeeAccount));
    if (pending == NULL) {
        printf("Error: Memory allocation failed for report.\n");
        return;
    }

    int pCount = 0;
    for (int i = 0; i < count; i++) {
        if (!ledger[i].isCleared) {
            pending[pCount++] = ledger[i];
        }
    }

    qsort(pending, (size_t)pCount, sizeof(FeeAccount), cmpPendingDesc);

    printf("\n--- PENDING FEE REPORT (Highest Due First) ---\n");
    if (pCount == 0) {
        printf("No pending balances.\n");
        free(pending);
        return;
    }

    printf("%-8s %-24s %10s %10s %10s %10s\n",
           "RollNo", "Student Name", "Total", "Paid", "Due", "Penalty");
    for (int i = 0; i < pCount; i++) {
        float penalty = calculateLatePenalty(&pending[i], overdueDays, dailyRate);
        printf("%-8d %-24s %10.2f %10.2f %10.2f %10.2f\n",
               pending[i].rollNo,
               pending[i].studentName,
               pending[i].totalFee,
               pending[i].amountPaid,
               pending[i].dueAmount,
               penalty);
    }

    free(pending);
}

/* Report B: students with cleared dues. */
void printClearedReport(const FeeAccount ledger[], int count) {
    int cCount = 0;
    printf("\n--- CLEARED FEE REPORT ---\n");
    printf("%-8s %-24s %10s %10s\n", "RollNo", "Student Name", "Total", "Paid");

    for (int i = 0; i < count; i++) {
        if (ledger[i].isCleared) {
            printf("%-8d %-24s %10.2f %10.2f\n",
                   ledger[i].rollNo,
                   ledger[i].studentName,
                   ledger[i].totalFee,
                   ledger[i].amountPaid);
            cCount++;
        }
    }

    if (cCount == 0) {
        printf("No cleared accounts yet.\n");
    }
}

static void printMenu(void) {
    printf("\n=== Tuition & Hostel Fee Ledger ===\n");
    printf("1. Add / Initialize Fee Account\n");
    printf("2. Record Payment by Roll No\n");
    printf("3. Check Late Penalty for Roll No\n");
    printf("4. Pending Balances Report (Sorted)\n");
    printf("5. Cleared Dues Report\n");
    printf("6. Exit\n");
}

int main(void) {
    FeeAccount ledger[MAX_STUDENTS];
    int count = 0;
    int choice = 0;

    while (1) {
        printMenu();
        int ok = readInt("Choice: ", &choice);
        if (!ok) {
            printf("Invalid input. Enter a number 1-6.\n");
            continue;
        }

        if (choice == 1) {
            int rollNo = 0;
            int hasDeposit = 0;
            char name[NAME_LEN];
            float totalFee = 0.0f;
            float deposit = 0.0f;

            if (!readInt("Roll No: ", &rollNo)) {
                printf("Invalid roll number.\n");
                continue;
            }
            printf("Student Name: ");
            readLine(name, sizeof(name));

            if (!readFloat("Total Fee: ", &totalFee)) {
                printf("Invalid total fee.\n");
                continue;
            }
            if (!readInt("Has initial deposit? (1 = Yes, 0 = No): ", &hasDeposit)) {
                printf("Invalid option.\n");
                continue;
            }
            if (hasDeposit == 1 && !readFloat("Initial Deposit: ", &deposit)) {
                printf("Invalid deposit amount.\n");
                continue;
            }

            if (initFeeAccount(ledger, &count, MAX_STUDENTS, rollNo, name,
                               totalFee, hasDeposit == 1, deposit)) {
                printf("Account initialized for roll %d.\n", rollNo);
            }
        } else if (choice == 2) {
            int rollNo = 0;
            float payment = 0.0f;

            if (!readInt("Roll No: ", &rollNo) || !readFloat("Payment Amount: ", &payment)) {
                printf("Invalid input.\n");
                continue;
            }
            if (recordPayment(ledger, count, rollNo, payment)) {
                printf("Payment recorded for roll %d.\n", rollNo);
            }
        } else if (choice == 3) {
            int rollNo = 0;
            int days = 0;
            float rate = 0.0f;

            if (!readInt("Roll No: ", &rollNo) ||
                !readInt("Overdue Days: ", &days) ||
                !readFloat("Daily Rate (e.g., 0.005 for 0.5%%): ", &rate)) {
                printf("Invalid input.\n");
                continue;
            }

            int idx = findAccountIndex(ledger, count, rollNo);
            if (idx == -1) {
                printf("Account not found.\n");
            } else {
                float penalty = calculateLatePenalty(&ledger[idx], days, rate);
                printf("Estimated late penalty for roll %d: %.2f\n", rollNo, penalty);
            }
        } else if (choice == 4) {
            int days = 0;
            float rate = 0.0f;

            if (!readInt("Overdue Days (0 to skip): ", &days)) {
                printf("Invalid input.\n");
                continue;
            }
            if (days > 0 && !readFloat("Daily Rate (e.g., 0.005): ", &rate)) {
                printf("Invalid rate.\n");
                continue;
            }
            printPendingReport(ledger, count, days, rate);
        } else if (choice == 5) {
            printClearedReport(ledger, count);
        } else if (choice == 6) {
            break;
        } else {
            printf("Invalid choice.\n");
        }
    }

    (void)clearInputBuffer;
    return 0;
}
