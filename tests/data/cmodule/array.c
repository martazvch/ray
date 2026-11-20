#include <stdio.h>

void printArr(int *arr, int count) {
    for (size_t i = 0; i < count; ++i) {
        printf("%d ", arr[i]);
    }
    printf("\n");
    fflush(stdout);
}

typedef struct {
    float x;
    int y;
} Foo;

void printArrStruct(Foo *arr, int count) {
    for (size_t i = 0; i < count; ++i) {
        printf("Foo{ x: %f, y: %d }\n", arr[i].x, arr[i].y);
    }
    fflush(stdout);
}
