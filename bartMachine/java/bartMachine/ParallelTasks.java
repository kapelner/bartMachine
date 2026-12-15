package bartMachine;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.Callable;
import java.util.concurrent.CancellationException;
import java.util.concurrent.CompletionService;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.ExecutorCompletionService;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Future;

/**
 * Runs a batch of independent tasks (Gibbs chains, prediction chunks, permutation builds, CV folds)
 * on an executor and reports any failure on the calling thread so that it reaches R instead of
 * being printed to Java's stderr and lost.
 * <p>
 * Failure policy: the first task to fail (in order of completion) is reported as a {@link TaskFailedException}
 * carrying its 1-based task number and the original exception as its cause. All other tasks still running
 * are then cancelled (their threads are interrupted; Gibbs chains check their interrupt flag once per Gibbs
 * iteration, see {@link bartMachine_e_gibbs_base#DoOneGibbsSample}) because their results are useless once
 * one of them has failed. Failures of other tasks that happened before the cancellation are attached as
 * suppressed exceptions. This method returns or throws only after every task has stopped, so no task
 * is still touching shared state afterwards.
 * <p>
 * If the calling thread is interrupted while waiting, all tasks are cancelled, the interrupt flag is
 * restored and a {@link CancellationException} is thrown.
 * <p>
 * Results of successful runs are returned in submission order so callers that combine them do so in
 * exactly the same order as before (bit-identical sums).
 */
final class ParallelTasks {

	private ParallelTasks(){}

	/** Thrown on the calling thread when one of the tasks of a {@link ParallelTasks#invokeAll} batch failed */
	public static final class TaskFailedException extends RuntimeException {
		private static final long serialVersionUID = 1L;
		private final String task_noun;
		private final int task_number;
		private final int num_tasks;

		TaskFailedException(String task_noun, int task_number, int num_tasks, Throwable cause) {
			super(task_noun + " " + task_number + " of " + num_tasks + " failed: " + cause, cause);
			this.task_noun = task_noun;
			this.task_number = task_number;
			this.num_tasks = num_tasks;
		}

		/** @return what the tasks were, e.g. "Gibbs chain" */
		public String getTaskNoun() {
			return task_noun;
		}

		/** @return the 1-based number of the task that failed */
		public int getTaskNumber() {
			return task_number;
		}

		/** @return the number of tasks in the batch */
		public int getNumTasks() {
			return num_tasks;
		}
	}

	/**
	 * Run all tasks on the executor, wait for them and return their results in submission order.
	 * The executor is closed (and thereby awaited) before this method returns or throws.
	 *
	 * @param executor	A fresh executor used for this batch only
	 * @param tasks		The tasks to run
	 * @param task_noun	What a task is, used in the error message, e.g. "Gibbs chain"
	 * @return			The results of the tasks in submission order
	 * @throws TaskFailedException		if a task threw (any exception or error)
	 * @throws CancellationException	if the calling thread was interrupted while waiting
	 */
	static <T> List<T> invokeAll(ExecutorService executor, List<? extends Callable<T>> tasks, String task_noun) {
		final int num_tasks = tasks.size();
		final ArrayList<Future<T>> futures = new ArrayList<>(num_tasks);
		Throwable first_failure = null;
		int first_failure_index = -1;
		InterruptedException interruption = null;
		try (executor) {
			CompletionService<T> completion_service = new ExecutorCompletionService<>(executor);
			for (Callable<T> task : tasks){
				futures.add(completion_service.submit(task));
			}
			for (int remaining = num_tasks; remaining > 0; remaining--){
				Future<T> done;
				try {
					done = completion_service.take();
				} catch (InterruptedException e) {
					interruption = e;
					break;
				}
				try {
					done.get();
				} catch (ExecutionException e) {
					first_failure = e.getCause() == null ? e : e.getCause();
					first_failure_index = futures.indexOf(done);
					break;
				} catch (InterruptedException e) { //cannot happen as the future is done, but be safe
					interruption = e;
					break;
				}
			}
			if (first_failure != null || interruption != null){
				for (Future<T> future : futures){
					future.cancel(true);
				}
			}
		} //closing the executor waits until all tasks have stopped

		if (interruption != null){
			Thread.currentThread().interrupt();
			CancellationException ce = new CancellationException("bartMachine was interrupted while waiting for its " + task_noun + "s");
			ce.initCause(interruption);
			throw ce;
		}
		if (first_failure != null){
			TaskFailedException failure = new TaskFailedException(task_noun, first_failure_index + 1, num_tasks, first_failure);
			for (int i = 0; i < num_tasks; i++){
				Future<T> future = futures.get(i);
				if (i != first_failure_index && future.state() == Future.State.FAILED){
					failure.addSuppressed(new TaskFailedException(task_noun, i + 1, num_tasks, future.exceptionNow()));
				}
			}
			throw failure;
		}
		ArrayList<T> results = new ArrayList<>(num_tasks);
		for (Future<T> future : futures){
			results.add(future.resultNow());
		}
		return results;
	}
}
