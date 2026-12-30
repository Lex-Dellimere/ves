// Counts a wrong result and how far it is from the right one.
#include "run/judge_result.h"
#include "run/report.h"

static uint64_t measure_distance(int width, uint64_t got, uint64_t right) {
    if (width == 0) {
        return got != right;
    }

    int64_t far = (int64_t)(got - right);

    if (width == 64) {
        return got > right ? got - right : right - got;
    }

    return far < 0 ? -(uint64_t)far : (uint64_t)far;
}

static void raise_farthest(Tally *tally, uint64_t far) {
    uint64_t was = tally->farthest;

    while (far > was && !atomic_compare_exchange_weak(&tally->farthest, &was, far)) {
    }
}

static void keep_hard_case(const Job *job, const uint64_t *inputs, uint64_t right) {
    pthread_mutex_lock(&job->shared->lock);
    write_hard_case(job->run->output.hard, job->run->chosen, inputs, right);
    pthread_mutex_unlock(&job->shared->lock);
}

static void show_wrong_case(const Job *job, const uint64_t *inputs, uint64_t got, uint64_t right) {
    pthread_mutex_lock(&job->shared->lock);
    print_wrong_case(job->run->chosen, inputs, got, right);
    pthread_mutex_unlock(&job->shared->lock);
}

void judge_result(const Job *job, Worker *worker, const uint64_t *inputs, uint64_t got) {
    const Entry *chosen = job->run->chosen;
    Tally *tally = &job->shared->tally;
    uint64_t right = 0;
    uint64_t before = worker->by_mpfr;

    if (chosen->judge(worker, inputs, &right) == OUTSIDE) {
        return;
    }

    if (job->run->output.hard && worker->by_mpfr != before) {
        keep_hard_case(job, inputs, right);
    }

    if (right == got) {
        return;
    }

    raise_farthest(tally, measure_distance(chosen->width, got, right));

    if (tally->wrong++ < (uint64_t)job->run->output.shown) {
        show_wrong_case(job, inputs, got, right);
    }
}
