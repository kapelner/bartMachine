package bartmachine

import "fmt"

// A Matrix is stored column by column: element (i, j) is Data[i+j*Rows].
type Matrix[T any] struct {
	Rows, Cols int
	Data       []T
}

func newMatrix[T any](rows, cols int) *Matrix[T] {
	return &Matrix[T]{Rows: rows, Cols: cols, Data: make([]T, rows*cols)}
}

// Dims returns the numbers of rows and columns.
func (m *Matrix[T]) Dims() (rows, cols int) { return m.Rows, m.Cols }

// At returns element (i, j). It panics if there is none.
func (m *Matrix[T]) At(i, j int) T {
	if i < 0 || i >= m.Rows {
		panic(fmt.Sprintf("bartmachine: there are %d rows and no row %d", m.Rows, i))
	}
	return m.Col(j)[i]
}

// Col returns column j, which is a part of Data, not a copy. It panics if there is none.
func (m *Matrix[T]) Col(j int) []T {
	if j < 0 || j >= m.Cols {
		panic(fmt.Sprintf("bartmachine: there are %d columns and no column %d", m.Cols, j))
	}
	return m.Data[j*m.Rows : (j+1)*m.Rows : (j+1)*m.Rows]
}

// Row returns a copy of row i. It panics if there is none.
func (m *Matrix[T]) Row(i int) []T {
	row := make([]T, m.Cols)
	for j := range row {
		row[j] = m.At(i, j)
	}
	return row
}
