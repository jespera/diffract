package p

import x.Alpha
import x.Beta
import x.Gamma

private fun first() {
    println("first")
}

private fun Backend.removeAccount() {
    dataSource.connection.use { conn ->
        migrations("") { commonSql("remove_account") }
            .single()
            .statements(conn, Beta.make())
        conn.commit()
    }
}

private fun last() {
    println("last")
}
