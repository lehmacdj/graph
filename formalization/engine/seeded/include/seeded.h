#include <stdint.h>

void seed_random_sources(uint64_t seed);
// Has the stores that are opened from now on run on the main queue.
void run_stores_on_main_queue(void);
// From now on, copies graphs below the directory into `to`: 0, 1, 2 and so on, each with
// a file such as 0.lost that lists what a power failure would take.
void watch_files(const char *directory, const char *to, uint64_t seed);
// Call it after a graph's directory was copied: what a power failure would take from the
// one, it would take from the other. So a killed program's files stay as they were.
void copied_files(const char *from, const char *to);
// Makes no more copies, but goes on to watch. Returns how many there are.
int stop_killing(void);
// A program goes on with a copy: this is one of the things that a power failure would
// still take. Is it handed to the drive already?
void go_on_after_kill(const char *graph, int is_name, int is_given, const char *path);
// Writes down what a power failure would take from a graph now.
void list_losses(const char *graph, const char *to);
void stop_watching_files(void);
