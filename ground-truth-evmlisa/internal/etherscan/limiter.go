package etherscan

import (
	"context"
	"fmt"
	"time"

	"golang.org/x/time/rate"
)

// ErrDailyQuotaExceeded is returned when the daily request cap is reached.
var ErrDailyQuotaExceeded = fmt.Errorf("daily API request quota exceeded")

// Limiter enforces both a per-second rate and a daily cap.
type Limiter struct {
	bucket    *rate.Limiter
	dailyUsed int
	dailyCap  int
}

// NewLimiter creates a limiter with the given requests-per-second and daily cap.
func NewLimiter(rps int, dailyCap int) *Limiter {
	return &Limiter{
		bucket:   rate.NewLimiter(rate.Every(time.Second/time.Duration(rps)), rps),
		dailyCap: dailyCap,
	}
}

// Wait blocks until a request is allowed or the context is cancelled.
// Returns ErrDailyQuotaExceeded if the daily cap has been reached.
func (l *Limiter) Wait(ctx context.Context) error {
	if l.dailyUsed >= l.dailyCap {
		return ErrDailyQuotaExceeded
	}
	l.dailyUsed++
	return l.bucket.Wait(ctx)
}

// DailyUsed returns the number of requests made today.
func (l *Limiter) DailyUsed() int {
	return l.dailyUsed
}
