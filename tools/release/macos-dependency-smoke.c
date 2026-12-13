#include <stdio.h>
#include <gmp.h>

int main(void) {
    mpz_t value;
    mpz_init_set_ui(value, 42);
    gmp_printf("%Zd\n", value);
    mpz_clear(value);
    return 0;
}
