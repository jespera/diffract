package p

import x.Beta

class NewTest {
    private fun Connection.migrate() =
        migrations("") { commonSql("remove_account") }
            .single()
            .statements(this, Beta.make())
}
