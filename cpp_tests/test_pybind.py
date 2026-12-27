"""Uses the module of test_pybind.cpp: python3 test_pybind.py <its directory>"""
import os
import pickle
import signal
import sys
import threading
import time

import numpy as np

sys.path.insert(0, sys.argv[1])
import bart_pybind_test as bart  # noqa: E402

rng = np.random.default_rng(1)
x = rng.uniform(size=(400, 5))
y = 10 * np.sin(np.pi * x[:, 0] * x[:, 1]) + 5 * x[:, 2] + rng.normal(size=400)
model = bart.BartModel(x, y, num_chains=2, num_threads=2)
p = model.predict(x, num_threads=2)
assert np.sqrt(np.mean((p - y) ** 2)) < 1.1
assert np.array_equal(p, model.predict(np.asfortranarray(x)))  # whatever the order of the array in memory
assert np.array_equal(p, pickle.loads(pickle.dumps(model)).predict(x))
assert model.sigsqs.shape == (1000,) and 0.5 < model.sigsqs.mean() < 2
for wrong, error in [(dict(num_trees=0), ValueError), (dict(progress=lambda share: False), bart.Interrupted)]:
    try:
        bart.BartModel(x, y, **wrong)
        raise AssertionError(f"{wrong} was accepted")
    except error:
        pass

# Ctrl+C stops a fit and a prediction soon, as KeyboardInterrupt
for name, call in [("fit", lambda: bart.BartModel(x, y, num_samples=10**7, num_threads=2)),
                   ("predict", lambda: model.predict(rng.uniform(size=(3 * 10**6, 5))))]:
    threading.Timer(0.5, os.kill, (os.getpid(), signal.SIGINT)).start()
    start = time.monotonic()
    try:
        call()
        raise AssertionError(f"{name} was not stopped")
    except KeyboardInterrupt:
        print(f"{name} stopped {time.monotonic() - start - 0.5:.2f} s after Ctrl+C")
assert np.array_equal(p, model.predict(x))
print("pybind11 works")
